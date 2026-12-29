-- | Closure over all symbols, never just the strings chosen for costing.
-- The same constructor specializes plan machines and composed lookup covers.
module OTLab.Table where

import Control.Monad (foldM, when)
import qualified Data.IntMap.Strict as I
import qualified Data.Map.Strict as M
import qualified Data.Sequence as Q
import OTLab.Types (Check,Direction)
import OTLab.Primitive

data Limits = Limits { maxStates :: Int, maxCells :: Int } deriving (Show,Eq)

type Raw b = I.IntMap (M.Map (Label,Maybe Label) (Int,b))

enumerate :: Ord q => Limits -> [Label] -> Preview -> q
          -> (q -> Label -> Maybe Label -> Check (q,b)) -> Check (Raw b)
enumerate lim symbols view start step = go (M.singleton start 0) (Q.singleton start) I.empty
  where
    nextSymbols = representatives view symbols
    args = [(x,y) | x <- symbols, y <- Nothing : map Just nextSymbols]
    width = length symbols * (1 + length nextSymbols)
    guardSize n = do
      when (n > maxStates lim) (Left ("state limit " ++ show (maxStates lim)))
      when (n * width > maxCells lim) (Left ("transition limit " ++ show (maxCells lim)))
    go _ Q.Empty table = Right table
    go known (q Q.:<| todo) table = do
      guardSize (M.size known)
      (seen,rest,row) <- foldM (visit q) (known,todo,M.empty) args
      go seen rest (I.insert (I.size table) row table)
    visit q (seen,todo,row) key@(x,y) = do
      (next,out) <- step q x y
      case M.lookup next seen of
        Just i -> pure (seen,todo,M.insert key (i,out) row)
        Nothing -> do
          let i = M.size seen
          guardSize (i+1)
          pure (M.insert next i seen, todo Q.|> next, M.insert key (i,out) row)

-- Partition refinement for a Mealy machine. Stable first-seen numbering
-- makes the initial state's class 0, including after minimization.
minimize :: Ord b => Raw b -> Raw b
minimize table = refine (0 <$ table)
  where
    refine classes =
      let signatures = fmap (fmap (\(q,y) -> (classes I.! q,y))) table
          classify seen sig = case M.lookup sig seen of
            Just i -> (seen,i)
            Nothing -> let i = M.size seen in (M.insert sig i seen,i)
          next = snd (I.mapAccum classify M.empty signatures)
       in if classes == next
          then I.mapKeys (next I.!) signatures
          else refine next

-- Local deterministic naming, with no reference to TTF glyph ids.
nameOutputs :: Ord b => Int -> Raw b -> (Rows, I.IntMap b)
nameOutputs start table = (encoded, I.fromList [(i,y) | (y,i) <- M.toList names])
  where
    (names,encoded) = I.mapAccum (M.mapAccum intern) M.empty table
    intern seen (s,y) = case M.lookup y seen of
      Just i -> (seen,(s,i))
      Nothing -> let i = start + M.size seen in (M.insert y i seen,(s,i))

make :: (Ord q,Ord b) => Limits -> Int -> Direction -> Preview -> [Label] -> q
     -> (q -> Label -> Maybe Label -> Check (q,b)) -> Check (Machine,I.IntMap b)
make lim base dir view inputs start step = do
  raw <- enumerate lim inputs view start step
  let (trans,outputs) = nameOutputs base (minimize raw)
  pure (Machine dir view inputs trans,outputs)
