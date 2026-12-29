module CrossGraph where
import OTLab

escaped :: Program
escaped = program $ do
  outer <- inputDigits
  let other = program $ draw <$> mapHost drawDigit outer
  other `seq` (draw <$> mapHost drawDigit outer)
