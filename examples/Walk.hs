-- Run with: runghc -isrc examples/Walk.hs
-- Walk one schedule by hand. The normal 'compile' function tries multiple
-- alternatives, enforces linked size and can retry a rejected path.
module Main where

import Control.Monad (unless)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import OTLab
import OTLab.Pipeline
import qualified OTLab.Stages as G
import qualified OTLab.Symbolic as E

whole :: Program
whole = program $ do
  ds <- inputDigits
  n <- decimal ds
  r <- mapE (\x -> x `E.mod` 7) n
  lastInk <- mapHost (ink . show) r
  pure (results [lastInk])

walk :: String -> Either String (String,B.ByteString)
walk t = G.withGraph whole $ \graph -> do
  expected <- G.reference graph t
  case G.alternatives graph of
    [] -> Left "no graph alternative"
    G.Alternative label optimized:_ -> do
      p <- G.plan (tableLimits defaults) G.Serial optimized
      let workload' = defaultCorpus (M.keys (G.inputMap p))
      graphOfCovers <- coverGraph defaults workload' p
      case solve defaults p graphOfCovers of
        [] -> Left "no feasible lookup cover"
        best:_ -> do
          let ir = materialize p (map fragment (steps best))
          planResult <- G.interpret p t
          final <- visible ir <$> runIR ir t
          unless (expected == planResult && final == expected) (Left "different semantics")
          file <- font (familyName defaults) ir
          pure (unlines (["Graph"] ++ G.graphLines graph ++ [label] ++ G.graphLines optimized
                   ++ ["Primitives"] ++ map (G.brief . G.primitive) (G.stages p)
                   ++ ["Bindings " ++ show (bindings best), "Lookups " ++ show (map encoding (lookups ir))
                      ,t ++ " -> " ++ concatMap (symbol . snd) final]),file)

main :: IO ()
main = do
  (info,ttf) <- either fail pure (walk "987")
  job <- either fail pure (compile defaults whole)
  unless (ttf == fontBytes (selected job)) (fail "the automatic choice differed")
  putStr info
  putStrLn ("Same " ++ show (B.length ttf) ++ " bytes as compile defaults.")
