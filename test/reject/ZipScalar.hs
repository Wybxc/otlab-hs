module ZipScalar where
import OTLab

illShaped :: Program
illShaped = program $ do
  xs <- inputDigits
  n <- foldE max 0 xs
  draw <$> zipE (\x m -> if x == m then tick else cross) xs n
