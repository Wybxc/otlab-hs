-- | Use qualified: mapE (\x -> x `E.mod` 7) xs.
-- No fictitious Integral instance, comparisons and Enum operations remain honest.
module OTLab.Symbolic (mod, atLeastE, liftHost, tableE) where
import Prelude hiding (mod)
import Data.Typeable (Typeable)
import OTLab.Language

mod :: (Typeable k, Integral a, Value a) => Term s k a -> a -> Term s k a
mod = modE
