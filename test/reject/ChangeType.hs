module ChangeType where
import Data.Coerce (coerce)
import OTLab

change :: Seq s Int -> Seq s Bool
change = coerce
