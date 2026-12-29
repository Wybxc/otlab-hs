-- | Build the representation-aware DAG for a *single* finite schedule.
-- No choice of optimization policy lives in the font writer.
module OTLab.Cover where

import Control.Monad (foldM,unless)
import qualified Data.Map.Strict as M
import qualified Data.Map.Lazy as Lazy
import qualified Data.Set as S
import Data.List (findIndex,inits,mapAccumL)
import Data.Maybe (isJust)
import OTLab.Cost
import OTLab.Types (Check)
import OTLab.Lookup
import OTLab.Lower
import OTLab.Machine
import qualified OTLab.Primitive as P

data Vertex = V { cut :: !Int, representation :: !Int } deriving (Eq,Ord,Show)
data Edge = Edge
  { from :: Vertex, to :: Vertex, fragment :: Fragment
  , weight :: !Integer, rulesUsed :: !Int, glyphsUsed :: Group, spanUsed :: !Int }
  deriving (Eq,Show)
data DAG = DAG
  { outgoingEdges :: M.Map Vertex [Edge], sink :: Vertex, omitted :: [String] } deriving Show
data Arrival = Arrival Rep [(Int,Buffer)] deriving Eq

entry :: Vertex
entry = V 0 0

-- A node is shared only if its logical boundary and physical encoding agree.
-- Different physical buffers on the workload also need separate prices.
-- Only the probes, not the semantics of a transition, depend on this corpus.
coverGraph :: Options -> Corpus -> P.Plan -> Check DAG
coverGraph opts samples p = do
  initial <- mapM (\(w,t) -> (w,) <$> inputBuffer (canonical <$> P.inputMap p) t) samples
  let built = (M.singleton 0 [Arrival plain initial],M.empty,[])
  (_,graph,failures) <- foldM visitCut built [0..n-1]
  pure (DAG graph terminal (reverse failures))
  where
    ops = map P.primitive (P.stages p)
    n = length ops
    terminal = V n 0
    visitCut state@(vertices,_,_) i = do
      let possible = take (maxFusion opts) (drop i ops)
          allowed [_] = True
          allowed more = all (isJust . P.machine) more
          candidates = [(prefix,prepare (tableLimits opts) prefix)
                        | prefix <- drop 1 (inits possible),allowed prefix]
          visit acc (variant,Arrival rep inputs) =
            foldM (add (V i variant) rep inputs) acc candidates
      foldM visit state (zip [0..] (M.findWithDefault [] i vertices))
    add here rep inputs state (prefix,prepared) = case prepared >>= ($ rep) of
      Left err | length prefix == 1 -> Left err
               | otherwise -> pure (vertices,g,("S" ++ show (cut here) ++ "+" ++ show (length prefix) ++ ": " ++ err):errors)
      Right f -> do
        let j = cut here + length prefix
            ls = code f
            (w,after) = measureEdge (costModel opts) ls inputs
            after' = case prefix of
              [P.Advance{}] -> [(freq,[c {adv=width (glyphMetric p (tag c))} | c <- buf]) | (freq,buf) <- after]
              _ -> after
            arrivals = M.findWithDefault [] j vertices
            point = Arrival (exitRep f) after'
            (there,vertices')
              | j == n = (terminal,vertices)
              | Just k <- findIndex (==point) arrivals = (V j k,vertices)
              | otherwise = (V j (length arrivals),M.insert j (arrivals ++ [point]) vertices)
            e = Edge here there f w (sum (map ruleCount ls)) (S.unions (map references ls))
                     (maximum (0:map radius ls))
        unless (w>=0) (Left "cost model returned a negative score")
        pure (vertices',M.insertWith (flip (++)) here [e] g,errors)
      where
        (vertices,g,errors) = state


data Path = Path
  { score :: !Integer, passes :: !Int, ruleTotal :: !Int
  , used :: Group, widest :: !Int, steps :: [Edge] }
  deriving (Eq,Show)

prepend :: Edge -> Path -> Path
prepend e p = Path (score p + weight e)
  (passes p + length (code (fragment e))) (ruleTotal p + rulesUsed e)
  (S.union (glyphsUsed e) (used p)) (max (widest p) (spanUsed e)) (e:steps p)

feasible :: Budget -> Path -> Bool
feasible b p = within (maxLookups b) (passes p) && within (maxRules b) (ruleTotal p)
            && within (maxGlyphs b) (S.size (used p)) && within (maxRadius b) (widest p)

rank :: Objective -> Path -> (Integer, Integer, Int, [Vertex])
rank target p =
  let w = score p
      n = fromIntegral (passes p)
      (first,second) = if target == FewestPasses then (n,w) else (w,n)
   in (first,second,ruleTotal p,map to (steps p))

-- Lazy k-best suffix DP. Each vertex owns a memoized stream, each outgoing
-- edge adds a fixed prefix to a sorted stream. Resource sets are never
-- truncated to counts before union. Rejected links can request the next path.
solve :: Options -> P.Plan -> DAG -> [Path]
solve opts p dag = Lazy.findWithDefault [] entry streams
  where
    base = S.fromList (notdef:map canonical (M.elems (P.inputMap p)))
    final = Path 0 0 0 base 0 []
    streams = Lazy.insert (sink dag) [final] (Lazy.map paths (outgoingEdges dag))
    paths es = combine [filter (feasible (budget opts)) (map (prepend e) (streams Lazy.! to e)) | e <- es]
    combine [] = []
    combine [xs] = xs
    combine xs = combine (pairs xs)
    pairs (x:y:rest) = merge x y : pairs rest
    pairs xs = xs
    merge [] ys = ys
    merge xs [] = xs
    merge xs@(x:xx) ys@(y:yy)
      | rank (objective opts) x <= rank (objective opts) y = x:merge xx ys
      | otherwise = y:merge xs yy

countPaths :: DAG -> Integer
countPaths dag = counts Lazy.! entry
  where
    counts = Lazy.insert (sink dag) 1 (Lazy.map (sum . map ((counts Lazy.!) . to)) (outgoingEdges dag))

-- Bindings are derived, not stored inside the executable IR.
bindings :: Path -> [([Int],[Int])]
bindings = snd . mapAccumL collect 0 . steps
  where
    collect k e = let end = k + length (code (fragment e))
                   in (end,([cut (from e)..cut (to e)-1],[k..end-1]))
