-- Run from the package root: runghc -isrc examples/Maps.hs
-- All four digit programs below generate byte-identical fonts.
module Main where

import Control.Monad (forM, unless)
import Data.List (isInfixOf)
import OTLab
import qualified OTLab.Symbolic as E

digitRem :: Int -> Int
digitRem x = x `mod` 7

byHost, byLift, byTable, byTerm, whole, opaqueWhole :: Program
byHost = program $ do
  ds <- inputDigits
  rs <- mapHost digitRem ds
  draw <$> mapHost drawDigit rs

byLift = program $ do
  ds <- inputDigits
  rs <- mapE (liftHost (\x -> x `mod` 7)) ds
  draw <$> mapHost drawDigit rs

digitTable :: Certificate Int Int
digitTable = certifyOn [0..9] digitRem

byTable = program $ do
  ds <- inputDigits
  rs <- mapE (tableE digitTable) ds
  draw <$> mapHost drawDigit rs

byTerm = program $ do
  ds <- inputDigits
  rs <- mapE (\x -> x `E.mod` 7) ds
  draw <$> mapHost drawDigit rs

whole = program $ do
  n <- inputDigits >>= decimal
  r <- mapE (\x -> x `E.mod` 7) n
  result <- mapHost (ink . show) r
  pure (results [result])

opaqueWhole = program $ do
  n <- inputDigits >>= decimal
  r <- mapHost (\x -> x `mod` 7) n
  result <- mapHost (ink . show) r
  pure (results [result])

main :: IO ()
main = do
  print (casesOf digitTable)
  let input = "987"
  fonts <- forM [byHost, byLift, byTable, byTerm, whole] $ \p -> do
    job <- either fail pure (compile defaults p)
    let c = selected job
    out <- either fail pure (verify p c input)
    putStrLn (unlines (graphText c) ++ input ++ " -> " ++ concatMap (symbol . snd) out)
    pure (fontBytes c)
  case fonts of
    [a,b,c,d,_] | all (==a) [b,c,d] -> putStrLn "Same font for all four digit maps."
    _ -> fail "digit maps compiled differently"
  case compile defaults opaqueWhole of
    Left msg -> do
      unless ("unbounded Decimal" `isInfixOf` msg) (fail msg)
      putStrLn "Expected rejection: an opaque function consumes an unbounded Decimal."
    Right _ -> fail "unexpected specialization of an opaque lambda"
