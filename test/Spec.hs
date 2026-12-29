{-# LANGUAGE CPP, DataKinds #-}
module Main where

import Control.Monad (forM_, replicateM, unless)
import qualified Data.ByteString as B
import Data.List (isInfixOf, sort, sortOn)
import qualified Data.Map.Strict as M
import qualified Data.Set as S
import System.IO (BufferMode(..), hSetBuffering, stdout)
import OTLab
import OTLab.Pipeline
import qualified OTLab.Stages as G
import Programs
import ProgramsExtra (allPrograms)
#ifdef WITH_HARFBUZZ
import qualified HarfBuzz as HB
import qualified Timing
#endif

type Vector = (String,String,[(String,Int,Int,Int)],[Int])

ensure :: String -> Bool -> IO ()
ensure msg passed = unless passed (fail msg)

ok :: Either String a -> IO a
ok = either fail pure

expectLeft :: String -> Either String a -> IO ()
expectLeft msg (Left problem) = ensure ("wrong rejection: " ++ problem) (msg `isInfixOf` problem)
expectLeft msg (Right _) = fail ("missing rejection: " ++ msg)

checkEngine :: Candidate -> [String] -> IO ()
#ifdef WITH_HARFBUZZ
checkEngine c ts = HB.withFont (fontBytes c) $ \engine ->
  mapM_ (HB.check engine (lookupIR c)) ts
#else
checkEngine _ _ = pure ()
#endif

golden :: IO ()
golden = do
  cases <- map read . lines <$> readFile "test/Golden.txt" :: IO [Vector]
  let programs = map fst allPrograms
      present = S.fromList [key | (key,_,_,_) <- cases]
  ensure "unmatched program or vector" (sort programs == S.toAscList present && not (null cases))
  forM_ allPrograms $ \(key,src) -> do
    job <- ok (compile defaults {familyName="OL " ++ key} src)
    let c = selected job
        ir = lookupIR c
        rows = [(t,v,origins) | (k,t,v,origins) <- cases, k == key]
    ensure (key ++ " SFNT checksum") (sfntChecksum (fontBytes c) == 0xb1b0afba)
    ir' <- ok (readIR (renderIR ir))
    ensure (key ++ " standalone relink") (font ("OL " ++ key) ir' == Right (fontBytes c))
    ensure (key ++ " price differs after materialization")
      (priceIR workUnits (workload job) ir' == Right (score (path c)))
    forM_ rows $ \(t,expected,origins) -> do
      cells <- ok (verify src c t)
      let actual = [(symbol obj,dx obj,dy obj,advance obj) | (_,obj) <- cells]
      ensure (key ++ " on " ++ show t ++ " produced " ++ show actual)
        (actual == expected && (null origins || origins == map fst cells))
    checkEngine c [t | (t,_,_) <- rows]
  putStrLn (show (length programs) ++ " programs, " ++ show (length cases)
    ++ " reference vectors, all IR round trips and relinks passed.")

maps :: IO ()
maps = do
  let mapDigit f = program $ do
        xs <- inputDigits
        ys <- mapE (tableE f) xs
        draw <$> mapHost drawDigit ys
      cert = certifyOn [0..9] (`mod` 7)
      digits = mapDigit cert
      small = mapDigit (certifyOn [0..8] (`mod` 7))
      whole = program $ do
        d <- inputDigits >>= decimal
        r <- mapHost (`mod` 7) d
        a <- mapHost (ink . show) r
        pure (results [a])
      digitOptions = defaults {corpus=[(1,"0000")],budget=unlimited {maxLookups=Just 0}}
  s <- selected <$> ok (compile digitOptions digits)
  output <- ok (verify digits s "987")
  ensure "digit table" (concatMap (symbol . snd) output == "210" && null (lookups (lookupIR s)))
  -- 9 is deliberately absent from the costing corpus.
  expectLeft "no row for 9" (compile digitOptions small)
  expectLeft "unbounded Decimal" (compile defaults whole)
  ensure "reference still computes arbitrary Naturals"
    (fmap (concatMap (symbol . snd)) (observe whole "987") == Right "0")
  let finiteFlags = certify (\x -> residue x == 0) :: Certificate (Residue 7) Bool
  ensure "type-indexed residues" (length (casesOf finiteFlags) == 7)
  let p = checks [6,3]
  branches <- ok $ G.withGraph p $ \g -> do
    expected <- G.reference g "0021"
    mapM (\(G.Alternative label specialized) -> do
      after <- G.reference specialized "0021"
      plan' <- G.plan (tableLimits defaults) G.Serial specialized
      executed <- G.interpret plan' "0021"
      unless (expected == after && after == executed) (Left ("rewrite " ++ label))
      pure label) (G.alternatives g)
  ensure "missing shared residue candidate" (branches == ["separate","lcm"])
  putStrLn "Finite map coverage, unbounded input rejection and shared residues passed."

-- This independent DFS never merges suffixes. Only use it for a tiny DAG.
allPaths :: DAG -> Vertex -> [[Edge]]
allPaths graph v
  | v == sink graph = [[]]
  | otherwise = [e:es | e <- M.findWithDefault [] v (outgoingEdges graph), es <- allPaths graph (to e)]

optimizer :: IO ()
optimizer = do
  let p = cascade [3,2,2,2,2]
  best <- selected <$> ok (compile defaults p)
  let g = dag best
      paths = allPaths g entry
      price es = (sum (map weight es),sum (map (length . code . fragment) es),
                  sum (map rulesUsed es),map to es)
      ordered = sortOn price paths
      solutions = solve defaults (schedulePlan best) g
  ensure "five-stage exhaustive search" (length paths == 16 && countPaths g == 16)
  ensure "ranked DP and DFS differ" (map steps solutions == ordered)
  ensure "unexpected cheapest partition" (map fst (bindings (path best)) == [[0,1],[2,3,4],[5]])
  let onePass = defaults {objective=FewestPasses}
  fused <- selected <$> ok (compile onePass preview)
  normal <- selected <$> ok (compile defaults preview)
  let size = B.length . fontBytes
      bytes = size normal
      constrained = onePass {budget=unlimited {maxBytes=Just bytes}}
  fallback <- ok (compile constrained preview)
  ensure "preview must permit three stages in one lookup"
     (passes (path fused) == 1 && map fst (bindings (path fused)) == [[0,1,2],[3]])
  ensure "link budget fallback"
    (size fused > bytes && size (selected fallback) <= bytes && passes (path (selected fallback)) == 2
      && any (isInfixOf "exceeds budget") (notes fallback))
  expectLeft "structural budgets" (compile defaults {budget=unlimited {maxLookups=Just 0}} preview)
  limited <- ok (compile defaults {objective=SmallestFont,pathLimit=1} preview)
  ensure "unreported byte search limit" (any (isInfixOf "path limit") (notes limited))
  let streams = concatMap (`replicateM` "01") [1..12]
  forM_ streams $ \t -> ok (verify preview fused t)
  checkEngine fused streams
  putStrLn ("DP matched all 16 paths. The byte budget rejected " ++ show (size fused)
    ++ " bytes and selected " ++ show (size (selected fallback)) ++ " bytes.")
  putStrLn ("Three stages fused into one lookup, " ++ show (length streams) ++ " binary inputs passed.")

main :: IO ()
main = do
  hSetBuffering stdout LineBuffering
#ifdef WITH_HARFBUZZ
  HB.version >>= putStrLn . ("Checking real shaping with HarfBuzz " ++)
  let decide rounds delta mad = fst (Timing.classify rounds 100 (100+delta) delta mad)
  ensure "paired remeasurement"
    (decide 3 0.3 0 == Timing.Near && decide 3 2 0 == Timing.Slower
      && decide 3 1.2 0.6 == Timing.Open && decide 2 8 0 == Timing.Open)
#endif
  maps
  optimizer
  golden
