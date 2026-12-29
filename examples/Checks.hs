-- Run from the package root: runghc -isrc examples/Checks.hs
import Control.Monad (forM)
import OTLab
import qualified OTLab.Symbolic as E

-- The divisor list is known now. The input string is not.
checks :: [Natural] -> Program
checks divisors = program $ do
  ds <- inputDigits
  n <- decimal ds
  body <- mapHost drawDigit ds
  answers <- forM divisors $ \k -> do
    r <- mapE (\x -> x `E.mod` k) n
    mapHost (\v -> if v == 0 then tick else cross) r
  pure (beside body answers)

main :: IO ()
main = case compile defaults {familyName = "Divisibility"} (checks [6,3]) of
  Left problem -> fail problem
  Right result -> do
    putStrLn (explain result)
    writeFont "Divisibility.ttf" result
