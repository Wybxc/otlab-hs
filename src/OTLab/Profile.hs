-- | Optional, deterministic local prices. The measuring executable owns all
-- system dependencies. A model can be reused by the pure compiler offline.
module OTLab.Profile
  ( Profile, environment, coefficients, profile, readProfile, calibrated
  , features, featureNames, prior
  ) where

import Control.Monad (unless)
import qualified Data.Map.Strict as M
import Text.Read (readMaybe)
import OTLab.Cost (Model)
import OTLab.Lookup
import OTLab.Machine (Work(..))

-- The order is versioned. Coefficients have units of nanoseconds.
data Profile = Profile Int String (M.Map String [Double]) deriving (Show,Read)

environment :: Profile -> String
environment (Profile _ identity _) = identity

coefficients :: Profile -> M.Map String [Double]
coefficients (Profile _ _ prices) = prices

featureNames :: [String]
featureNames = words "fixed cursors covered hits rejects goodReads badReads boundaries switches helpers writes inserted removed travel hitLogRules"

features :: Lookup -> Work -> [Double]
features op w = map fromIntegral
  [1,cursors w,covered w,hits w,rejects w,passedReads w,failedReads w,
   boundaries w,switches w,helpers w,writes w,added w,removed w,travel w]
  ++ [fromIntegral (hits w) * logBase 2 (fromIntegral (max 1 (ruleCount op)))]

-- Used only as shrinkage or when a whole encoding was never measured.
prior :: [Double]
prior = [32,2,2,4,2,2,2,0,2,4,2,6,6,2,0]

profile :: String -> M.Map String [Double] -> Either String Profile
profile identity prices = do
  let valid row = length row == length featureNames && all (\x -> x >= 0 && x < 1e9) row
  unless (not (M.null prices) && all valid prices) (Left "invalid calibration coefficients")
  pure (Profile 1 identity prices)

readProfile :: String -> Either String Profile
readProfile s = case readMaybe s of
  Just (Profile 1 identity prices) -> profile identity prices
  _ -> Left "unknown calibration format"

-- Integer picoseconds retain sub-nanosecond resolution when adding edges.
calibrated :: Profile -> Model
calibrated p op w =
  let row = M.findWithDefault prior (encoding op) (coefficients p)
   in round (1000 * sum (zipWith (*) row (features op w)))
