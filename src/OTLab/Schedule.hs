{-# LANGUAGE GADTs, DataKinds, TypeOperators, ScopedTypeVariables #-}
-- | Pure scheduling, liveness and typed leaf evaluation. No label allocation.
module OTLab.Schedule where

import Control.Monad (foldM)
import qualified Data.IntMap.Strict as I
import qualified Data.IntSet as S
import Data.List (partition)
import Data.Typeable (Typeable, cast, typeOf, eqT, (:~:)(Refl))
import OTLab.Graph
import OTLab.Language
import OTLab.Types

data Policy = Serial | Together | Latest deriving (Eq, Show)
data Batch s = Batch
  { stateful :: [Node s], points :: [Node s], retained :: S.IntSet }

nid :: Node s -> Id
nid (Node ref _) = nodeId ref

pointwise :: Node s -> Bool
pointwise (Node _ op) = case op of
  Map{} -> True
  Tabulate{} -> True
  Zip{} -> True
  Filter{} -> True
  Mod{} -> True
  AtLeast{} -> True
  _ -> False

flow :: Node s -> Maybe Direction
flow (Node _ op) = case op of
  Scan dir _ _ _ -> Just dir
  Fold{} -> Just Forward
  Summary{} -> Just Forward
  Spread{} -> Just Backward
  _ -> Nothing

-- A batch consists of one independent group followed by the transitive
-- closure of all ready pointwise definitions. The first batch is static.
schedule :: Policy -> TypedGraph s -> Check [Batch s]
schedule policy g = do
  (i,_) <- inputInfo g
  go (S.singleton i) [] (I.elems (I.delete i (nodesOf g)))
  where
    needed = S.fromList (roots (sceneOf g))
    ready done = all (`S.member` done) . parents
    close done xs = case partition (\n -> pointwise n && ready done n) xs of
      ([],_) -> (done,[],xs)
      (ys,zs) -> let (allDone,rest,todo) = close (with done ys) zs
                  in (allDone,ys++rest,todo)
    with done xs = done `S.union` S.fromList (map nid xs)
    go done group missing =
      let (done',instant,todo) = close (with done group) missing
          keep = S.intersection done' (needed `S.union` S.fromList (concatMap parents todo))
          now = Batch group instant keep
          enabled = filter (ready done') todo
       in case (todo,enabled) of
         ([],_) -> Right [now]
         (_,[]) -> Left "scheduling stalled"
         (_,first:_) ->
           let chosen = case (policy,flow first) of
                 (Latest,_) -> [last enabled]
                 (Together,Just d) -> filter ((==Just d) . flow) enabled
                 _ -> [first]
               more = filter ((`notElem` map nid chosen) . nid) todo
            in (now:) <$> go done' chosen more

-- A heterogeneous row exists only during finite table construction. The
-- existential cannot escape into the plan. Missing is a filtered-out slot.
data Box where
  Missing :: Box
  Box :: Value a => a -> Box
instance Eq Box where
  a == b = compare a b == EQ
instance Ord Box where
  compare Missing Missing = EQ
  compare Missing _ = LT
  compare _ Missing = GT
  compare (Box (a :: a)) (Box (b :: b)) = case eqT @a @b of
    Just Refl -> compare a b
    Nothing -> compare (typeOf a) (typeOf b)

type Row = I.IntMap Box

unbox :: Typeable a => Box -> Check a
unbox Missing = Left "absent item in an unguarded operation"
unbox (Box x) = maybe (Left ("internal type mismatch at " ++ show (typeOf x))) Right (cast x)

getBox :: Row -> Expr s k a -> Check Box
getBox row ref = maybe (Left ("dead column %" ++ show (nodeId ref))) Right (I.lookup (nodeId ref) row)

getValue :: Typeable a => Row -> Expr s k a -> Check a
getValue row x = getBox row x >>= unbox

mapBox :: (Value a, Value b) => Row -> Expr s k a -> (a -> Check b) -> Check Box
mapBox row x f = do
  v <- getBox row x
  if v == Missing then Right Missing else Box <$> (unbox v >>= f)

project :: Batch s -> Row -> Check Row
project batch row = I.restrictKeys <$> foldM point row (points batch) <*> pure (retained batch)
  where
    point acc (Node x op) = do
      v <- case op of
        Map f a -> mapBox acc a (Right . f)
        Tabulate cert a -> mapBox acc a (applyTable cert)
        Zip f a b -> Box <$> (f <$> getValue acc a <*> getValue acc b)
        Filter f a -> do
          t <- getValue acc a
          pure (if f t then Box t else Missing)
        Mod k a -> mapBox acc a (Right . (`mod` k))
        AtLeast k a -> mapBox acc a (Right . (>=k))
        _ -> Left "expected a pointwise operation"
      pure (I.insert (nodeId x) v acc)

initial :: Node s -> Check Box
initial (Node _ op) = case op of
  Scan _ _ q _ -> Right (Box q)
  Fold _ q _ -> Right (Box q)
  Summary _ q _ _ _ -> Right (Box q)
  Spread{} -> Right Missing
  Decimal{} -> Left "unbounded Decimal escapes: use symbolic modulo/atLeast, not a host lambda on the integer"
  _ -> Left ("not a finite scan: " ++ opName op)

-- Only the last prefix of a Fold is a final scalar. Spread reads that
-- prefix at the first reverse step and carries it over the entire domain.
transition :: Row -> Node s -> Box -> Check (Box,Box)
transition row (Node _ op) state = case op of
  Scan _ f _ x -> do
    current <- getBox row x
    if current == Missing then pure (state,Missing) else do
      (q,y) <- f <$> unbox state <*> unbox current
      pure (Box q,Box y)
  Fold f _ x -> do
    current <- getBox row x
    q <- if current == Missing then pure state else Box <$> (f <$> unbox state <*> unbox current)
    pure (q,q)
  Summary _ _ f end x -> do
    current <- getBox row x
    old <- unbox state
    q <- if current == Missing then pure old else do
      d <- unbox current
      if d < 0 || d > 9 then Left "Decimal expects digits in 0..9" else pure ()
      pure (f old d)
    pure (Box q,Box (end q))
  Spread x -> do
    v <- if state == Missing then getBox row x else pure state
    pure (v,v)
  _ -> Left "invalid scan batch"

runBatch :: Batch s -> [Box] -> Row -> Check ([Box], Row)
runBatch batch states row = do
  let ns = stateful batch
  outs <- sequence (zipWith (transition row) ns states)
  result <- project batch (I.union (I.fromList (zip (map nid ns) (map snd outs))) row)
  pure (map fst outs,result)
