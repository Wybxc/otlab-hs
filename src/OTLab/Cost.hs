-- | Scores are relative work units. A model is replaceable, deterministic
-- and local to a lookup so the path solver may add scores.
module OTLab.Cost where

import Data.List (mapAccumL)
import OTLab.Lookup
import OTLab.Machine
import OTLab.Table

type Model = Lookup -> Work -> Integer
type Corpus = [(Int,String)]
data Objective = LeastWork | FewestPasses | SmallestFont deriving (Eq,Show)
data Budget = Budget
  { maxLookups :: Maybe Int, maxRules :: Maybe Int, maxRadius :: Maybe Int
  , maxGlyphs :: Maybe Int, maxBytes :: Maybe Int } deriving (Eq,Show)
data Options = Options
  { familyName :: String, objective :: Objective, budget :: Budget
  , corpus :: Corpus, costModel :: Model, maxFusion :: Int
  , tableLimits :: Limits, pathLimit :: Int }

unlimited :: Budget
unlimited = Budget Nothing Nothing Nothing Nothing Nothing

defaults :: Options
defaults = Options "OTLab" LeastWork unlimited [] workUnits 8 (Limits 256 65536) 512

-- Deliberately count operations, not nanoseconds. Prices can be supplied
-- by a local calibration. Only complete, linked fonts may be timed.
workUnits :: Model
workUnits _ w = fromIntegral $
    16 + cursors w + covered w + 2 * hits w + rejects w
    + passedReads w + failedReads w + 2 * helpers w + writes w
    + 3 * (added w + removed w) + travel w + switches w

within :: Maybe Int -> Int -> Bool
within cap n = maybe True (n<=) cap

defaultCorpus :: String -> Corpus
defaultCorpus [] = []
defaultCorpus alphabet@(a:_) =
  let b = last alphabet
      stream = cycle (alphabet ++ reverse alphabet)
   in [(1,take 16 stream),(1,take 64 stream),(1,b:replicate 63 a),
       (1,replicate 63 a++[b]),(1,replicate 64 a)]

-- Retain integer weighted sums for ranking. The whole workload has one
-- denominator, so no rounding is required anywhere in the search.
measureEdge :: Model -> [Lookup] -> [(Int, Buffer)] -> (Integer,[(Int,Buffer)])
measureEdge model ls inputs = mapAccumL run 0 inputs
  where
    run cost (weight,initial) =
      let one before op = let (after,counts) = execute op before in (after,model op counts)
          (final,costs) = mapAccumL one initial ls
       in (cost + toInteger weight * sum costs,(weight,final))

-- Independent replay of the selected program. This uses the linked IR,
-- including its installed metrics, and does not consult the cover DAG.
priceIR :: Model -> Corpus -> IR -> Either String Integer
priceIR model ws ir = sum <$> traverse price ws
  where
    price (w,t) = do
      frames <- snapshots ir t
      let work = [counts | (_,Just counts) <- frames]
      pure (toInteger w * sum (zipWith model (lookups ir) work))
