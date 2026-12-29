-- | Only this optional driver measures complete fonts. Ranking in the pure
-- compiler is deterministic; a race may change the chosen linked candidate.
module Timing (race, audit, median, Status(..), classify, shortlist) where

import Control.Monad (foldM, forM, forM_, void)
import qualified Data.ByteString as B
import Data.Function (on)
import Data.List (minimumBy, nubBy, sort, sortOn, transpose)
import qualified Data.Map.Strict as M
import Data.Ord (comparing)
import Text.Printf (printf)
import OTLab.Pipeline
import qualified HarfBuzz as HB

median :: [Double] -> Double
median [] = 0
median xs = let ys = sort xs
                n = length xs
             in (ys !! ((n-1) `div` 2) + ys !! (n `div` 2))/2

data Status = Leader | Near | Slower | Open deriving (Show,Eq)

classify :: Int -> Double -> Double -> Double -> Double -> (Status,Double)
classify rounds best level difference mad =
  let eta = if rounds <= 4 then 0.004 else 0.0015
      h = max (eta * best) (2.5 * 1.4826 * mad / sqrt (fromIntegral (max 1 rounds)))
      eps = best * 0.01
      status | rounds < 3 = Open
             | difference - h > eps = Slower
             | abs difference + h <= eps && abs (level-best) <= eps = Near
             | otherwise = Open
   in (status,h)

-- Keep the top two models, then diversify by physical lookup sequence.
shortlist :: [Candidate] -> [Candidate]
shortlist candidates =
  let uniqueFonts = nubBy ((==) `on` fontBytes)
      byForm = nubBy ((==) `on` (map encoding . lookups . lookupIR))
      pool = uniqueFonts candidates
   in take 6 (uniqueFonts (take 2 pool ++ byForm pool ++ pool))

withEngines :: [Candidate] -> ([HB.Engine] -> IO a) -> IO a
withEngines [] k = k []
withEngines (c:cs) k = HB.withFont (fontBytes c) $ \engine -> withEngines cs (k . (engine:))

-- The records are newest first. All currently live entries have exactly
-- the same rounds and use the very same corpus in the same order.
type Records = M.Map Int [[Double]]
type Decision = (Int,Double,Double,Double,Status)

assess :: Corpus -> Records -> [Int] -> [Decision]
assess ws logbook live = map evaluate live
  where
    weights = map (fromIntegral . fst) ws
    weighted xs = sum (zipWith (*) weights xs) / sum weights
    series i = transpose (logbook M.! i)
    level i = weighted (map median (series i))
    leader = minimumBy (comparing level) live
    best = level leader
    evaluate i
      | i == leader = (i,best,0,0,Leader)
      | otherwise =
          let pairs = zipWith (zipWith (-)) (series i) (series leader)
              deviation ds = let m = median ds in median (map (abs . subtract m) ds)
              d = weighted (map median pairs)
              mad = weighted (map deviation pairs)
              (result,h) = classify (length (logbook M.! i)) best (level i) d mad
           in (i,level i,d,h,result)

sampleRound :: [HB.Engine] -> [String] -> [Int] -> Records -> Int -> IO Records
sampleRound engines ts active history r = do
  let rotate n xs = let (l,k) = splitAt (n `mod` length xs) xs in k ++ l
      sequence' = rotate ((r-1) `div` 2) active
      order = if odd r then sequence' else reverse sequence'
  row <- forM order $ \i -> (i,) . (:[]) <$> mapM (HB.timeBatch (engines !! i)) ts
  pure (M.unionWith (++) (M.fromList row) history)

warm :: [Candidate] -> [HB.Engine] -> [String] -> IO ()
warm fonts engines ts = forM_ (zip fonts engines) $ \(c,engine) -> forM_ ts $ \t -> do
  HB.check engine (lookupIR c) t
  void (HB.timeBatch engine t)

-- A second, unpruned measurement for small searches. No pilot times are reused.
audit :: Corpus -> [Candidate] -> IO [String]
audit ws pool = withEngines fonts $ \engines -> do
  let ts = map snd ws
      ids = [0..length fonts-1]
      render (i,us,d,h,status) =
        printf "#%02d  %9.3f us  delta %+8.3f  h %.3f  %-6s   %s"
          i us d h (show status) (summary (fonts !! i))
  warm fonts engines ts
  records <- foldM (sampleRound engines ts ids) M.empty [1..13]
  let decisions = sortOn (\(_,us,_,_,_) -> us) (assess ws records ids)
  pure (["13 fresh rounds on " ++ show (length fonts) ++ " distinct complete fonts"]
        ++ map render decisions)
  where fonts = nubBy ((==) `on` fontBytes) pool

race :: Corpus -> [Candidate] -> IO (Candidate,[String])
race ws choices = case shortlist choices of
  [] -> fail "cannot measure an empty candidate pool"
  [winner] -> pure (winner,["Only one distinct font. No timing needed."])
  fonts -> withEngines fonts $ \engines -> do
    let ts = map snd ws
        ids = [0..length fonts-1]
        header = ["#" ++ show i ++ "  " ++ summary c | (i,c) <- zip ids fonts]
        describe r (i,us,d,h,verdict) =
          printf "%2d  #%d  %9.3f us  delta %+8.3f  h %.3f  %s" r i us d h (show verdict)
        go :: Int -> [Int] -> Records -> [String] -> IO (Candidate,[String])
        go r active history report = do
          updated <- sampleRound engines ts active history r
          if r `notElem` [3,5,8,11]
            then go (r+1) active updated report
            else do
              let decisions = assess ws updated active
                  alive = [i | (i,_,_,_,s) <- decisions, s /= Slower]
                  tied = [(B.length (fontBytes (fonts !! i)),us,i) |
                          (i,us,_,_,s) <- decisions, s `elem` [Leader,Near]]
                  report' = report ++ map (describe r) decisions
                  (_,_,winner) = minimum tied
              if r >= 11 || length tied == length alive
                then pure (fonts !! winner,report' ++ ["Selected #" ++ show winner])
                else go (r+1) alive updated report'
    warm fonts engines ts
    go 1 ids M.empty header
