-- Exercise the search space independently from the tiny brute-force test.
module Main where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import OTLab
import OTLab.Pipeline
import Programs (cascade)

partitions :: Int -> Int -> Integer
partitions limit n = counts !! n
  where counts = 1 : [sum (take limit (reverse (take i counts))) | i <- [1..]]

main :: IO ()
main = do
  let n = 40
      p = cascade (replicate n 2)
      t = take 513 (cycle "10110010111000")
  c <- either fail (pure . selected) (compile defaults p)
  let graph = dag c
      edges = outgoingEdges graph
      count = countPaths graph
  unless (count == partitions (maxFusion defaults) n) (fail "unexpected path count")
  _ <- either fail pure (verify p c t)
  putStrLn (show (M.size edges) ++ " nonterminal vertices, " ++ show (sum (map length (M.elems edges)))
         ++ " edges, " ++ show count ++ " structural paths.")
  putStrLn (summary c)
