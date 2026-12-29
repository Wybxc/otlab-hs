-- | Calibration uses adjacent IR prefixes. The two fonts share a glyph
-- directory and have the same previous operations. The longer prefix has
-- exactly one extra top-level lookup, including any contextual helpers.
module Calibration (record, refit, results) where

import Control.Monad (forM, unless, void)
import Data.Function (on)
import Data.List (inits, nub, nubBy, sort, transpose)
import qualified Data.Map.Strict as M
import System.Info (arch,os)
import Text.Printf (printf)
import Text.Read (readMaybe)
import OTLab (Program)
import OTLab.Profile
import OTLab.Pipeline
import Programs
import qualified HarfBuzz as HB
import Timing (median)

-- Raw paired times in microseconds, before length normalization.
data Sample = Pair Bool String String String [Double] [(Double,Double)] deriving (Show,Read)
type Dataset = (String,[Sample])

-- The final group is kept out of fitting, including all alternative covers.
programs :: [(Bool,String,Program,String)]
programs =
  [(False,name e,example e,sample e) | e <- examples, name e `notElem` ["preview","rule90","huge7"]] ++
  [(False,"pair3",rightSum 3,"01021202"),(False,"mod5",checks [5],"1736504")
  ,(False,"twoPass",cascade [2,3],"10010110")] ++
  [(True,name e,example e,sample e) | e <- examples, name e `elem` ["preview","rule90","huge7"]] ++
  [(True,"pair4",rightSum 4,"30213210"),(True,"otherCascade",cascade [2,2,3,2],"01001100")
  ,(True,"mod35",checks [3,5],"10032067")]

inputs :: String -> IR -> [String]
inputs sampleText ir =
  let keys = M.keys (cmap ir)
      (a,_) = M.findMin (cmap ir)
      (b,_) = M.findMax (cmap ir)
   in nub [take 16 (cycle sampleText),take 64 (cycle keys),replicate 64 a,
           b:replicate 63 a,replicate 63 a ++ [b],take 192 (cycle sampleText)]

measure :: Bool -> String -> String -> IR -> ([Lookup],[Lookup]) -> IO [Sample]
measure held key t ir (before,after) = do
  let plus = ir {lookups=after}
      minus = ir {lookups=before}
      extra = last after
  (a,b) <- either fail pure ((,) <$> font "OLProbe" plus <*> font "OLProbe" minus)
  HB.withFont a $ \positive -> HB.withFont b $ \negative ->
    forM (inputs t ir) $ \text -> do
      -- The first check also warms the shape plans.
      HB.check positive plus text
      HB.check negative minus text
      snap <- either fail pure (snapshots plus text)
      let counters = [w | (_,Just w) <- snap]
      unless (length counters == length after) (fail "missing measurement")
      let run e = HB.timeBatch e text
      void (run positive)
      void (run negative)
      times <- forM [1..7::Int] $ \r -> if odd r
        then (,) <$> run positive <*> run negative
        else flip (,) <$> run negative <*> run positive
      pure (Pair held key (encoding extra) text (features extra (last counters)) times)

record :: IO Dataset
record = do
  engine <- HB.version
  let identity = "HarfBuzz " ++ engine ++ " / " ++ arch ++ "-" ++ os
  batches <- forM programs $ \(held,key,src,t) -> do
    options <- either fail pure (search 3 defaults src)
    let distinct = take 3 (nubBy ((==) `on` fontBytes) (ranked options))
    measured <- forM distinct $ \c -> do
      let ir = lookupIR c
          subsets = inits (lookups ir)
      concat <$> mapM (measure held key t ir) (zip subsets (drop 1 subsets))
    let rows = concat measured
    putStrLn (key ++ "   " ++ show (length rows) ++ if held then "  holdout" else "  training")
    pure rows
  pure (identity,concat batches)

-- Weight every text equally in nanoseconds per original input character.
data Row = Row [Double] Double

point :: Sample -> Row
point (Pair _ _ _ t fs ts) =
  let n = fromIntegral (length t)
   in Row (map (/n) fs) (1000 * median [u-v | (u,v) <- ts] / n)

dot :: [Double] -> [Double] -> Double
dot a b = sum (zipWith (*) a b)

-- Nonnegative coordinate descent on a tiny RMS-scaled Gram matrix.
-- Penalize departure from the prior, including columns not observed here.
fit :: [Row] -> [Double]
fit [] = prior
fit training =
  let xs = [fs | Row fs _ <- training]
      ys = [y | Row _ y <- training]
      n = fromIntegral (length xs)
      cols = transpose xs
      scales = [if a < 1e-9 then 1 else a | x <- cols, let a = sqrt (dot x x/n)]
      scaled = zipWith (\x s -> map (/s) x) cols scales
      gram = [[dot x y/n | y <- scaled] | x <- scaled]
      rhs = [dot x ys/n | x <- scaled]
      initial = zipWith (*) prior scales
      lambda = 0.01
      relax ws j = case splitAt j ws of
        (_,[]) -> ws
        (left,w:right) ->
          let col = gram !! j
              residual = rhs !! j - dot col ws + lambda*(initial !! j - w)
              new = max 0 (w + residual / (col !! j + lambda))
           in new `seq` (left ++ new:right)
      pass ws = foldl relax ws [0..length initial-1]
   in zipWith (/) (iterate pass initial !! 120) scales

refit :: String -> Either String Dataset
refit raw = case lines raw of
  [] -> Left "empty probe file"
  first:rows -> do
    identity <- maybe (Left "invalid probe identity") Right (readMaybe first)
    samples <- maybe (Left "invalid probe record") Right (mapM readMaybe rows)
    let valid (Pair _ _ _ text xs ts) = not (null text) && length xs == length featureNames && not (null ts)
    unless (all valid samples && not (null samples)) (Left "missing timing data")
    pure (identity,samples)

results :: FilePath -> Dataset -> IO ()
results prefix (identity,samples) = do
  let groups = M.fromListWith (++) [(family,[point sample']) | sample'@(Pair False _ family _ _ _) <- samples]
      prices = fit <$> groups
      errors = sort [abs (dot xs ws-y) | s@(Pair True _ family _ _ _) <- samples,
                       let Row xs y = point s, Just ws <- [M.lookup family prices]]
      held = length [() | Pair True _ _ _ _ _ <- samples]
      quality = case errors of
        [] -> "No held-out families."
        _ -> printf "Held-out absolute error, ns/char: median %.3f, p90 %.3f"
               (median errors) (errors !! floor (0.9 * fromIntegral (length errors-1) :: Double))
      report = unlines
        [identity,show (length samples-held) ++ " training pairs, "
           ++ show (length errors) ++ "/" ++ show held ++ " held-out pairs with a model"
        ,quality,unwords featureNames,unlines [k ++ " " ++ show (length v) | (k,v) <- M.toList groups]]
  model <- either fail pure (profile identity prices)
  writeFile (prefix ++ ".profile") (show model ++ "\n")
  writeFile (prefix ++ ".pairs") (unlines (show identity : map show samples))
  writeFile (prefix ++ ".txt") report
  putStr report
