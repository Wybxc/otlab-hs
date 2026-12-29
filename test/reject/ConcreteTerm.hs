module ConcreteTerm where
import OTLab

hostOnly :: Int -> Int
hostOnly x = x `mod` 7

bad :: Program
bad = program $ do
  xs <- inputDigits
  ys <- mapE hostOnly xs
  draw <$> mapHost drawDigit ys
