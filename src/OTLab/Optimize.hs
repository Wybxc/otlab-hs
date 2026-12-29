{-# LANGUAGE DataKinds, GADTs, TypeOperators, ScopedTypeVariables #-}
-- Typed graph rewrites. Candidates retain source ids, including both uses
-- of a shared Decimal. No Haskell function is compared or decompiled here.
module OTLab.Optimize (Alternative(..), alternatives) where

import Data.Char (digitToInt)
import Data.Typeable (Typeable, eqT, (:~:)(Refl))
import qualified Data.IntMap.Strict as I
import Data.List (nubBy)
import Numeric.Natural (Natural)
import OTLab.Graph
import OTLab.Language
import OTLab.Types

data Alternative s = Alternative String (TypedGraph s)

-- Cast the witnesses, not the data. Both equality proofs are required.
typed :: forall a k s. (Typeable k, Typeable a) =>
         I.IntMap (Node s) -> Expr s k a -> Maybe (Op s k a)
typed nodes ref = do
  Node (_ :: Expr s j b) op <- I.lookup (nodeId ref) nodes
  Refl <- eqT @j @k
  Refl <- eqT @b @a
  pure op

data Threshold = Leading | Comparing !Int !Ordering | Short | Reached
  deriving (Eq, Ord, Show)

-- Ignore leading zeroes. Until the threshold's length is reached, keep
-- only the length and the ordering against that many high digits.
threshold :: Natural -> (Threshold, Threshold -> Digit -> Threshold)
threshold k = (if k == 0 then Reached else Leading, step)
  where
    digits = map digitToInt (show k)
    step Leading 0 = Leading
    step Leading d = step (Comparing 0 EQ) d
    step (Comparing i order) d =
      let relation = order <> compare d (digits !! i)
       in if i+1 < length digits then Comparing (i+1) relation
          else if relation == LT then Short else Reached
    step Short _ = Reached
    step Reached _ = Reached

residueFor :: Stream k => Natural -> Expr s k Digit -> Op s 'Scalar Natural
residueFor k = Summary ("mod " ++ show k) 0 step id
  where step n d = (10*n + fromIntegral d) `mod` k

-- Replacing Decimal *in place* with a quotient requires that every direct
-- use asks for a modulus. Independent specialization works for mixed demands.
shared :: TypedGraph s -> I.IntMap Natural
shared (TypedGraph ns scene) = I.fromList
  [ (i,foldl lcm 1 ks)
  | (i,Node _ Decimal{}) <- I.toList ns, i `notElem` roots scene
  , let uses = filter (elem i . parents) (I.elems ns)
        ks = [fromIntegral k | Node _ (Mod k _) <- uses]
  , length ks == length uses, length ks > 1 ]

specialize :: forall s. I.IntMap Natural -> TypedGraph s -> TypedGraph s
specialize joint (TypedGraph ns sc) = liveGraph (TypedGraph (I.map rewriteNode ns) sc)
  where
    rewriteNode :: Node s -> Node s
    rewriteNode old@(Node (ref :: Expr s sh a) op) = case op of
      Decimal xs | Just k <- I.lookup (nodeId ref) joint -> Node ref (residueFor k xs)
      Mod k x | Just Refl <- eqT @sh @'Scalar
              , Just Refl <- eqT @a @Natural
              , I.notMember (nodeId x) joint
              , Just (Decimal xs) <- typed ns x -> Node ref (residueFor k xs)
      AtLeast k x | Just (Decimal xs) <- typed ns x ->
        let (z,f) = threshold k
         in Node ref (Summary (">= " ++ show k) z f (== Reached) xs)
      Reduce f xs -> Node ref (Fold (\v x -> v <> f x) mempty xs)
      _ -> old

-- Offer both an independent long delay and reusing the earlier delay.
-- When two uses become equal keep their ids but make the latter a pure alias.
delays :: forall s. Bool -> TypedGraph s -> TypedGraph s
delays reuse (TypedGraph ns sc) = liveGraph (TypedGraph (I.foldlWithKey' add I.empty ns) sc)
  where
    add :: I.IntMap (Node s) -> Int -> Node s -> I.IntMap (Node s)
    add seen i original@(Node (ref :: Expr s k a) op) = I.insert i result seen
      where
        result = case op of
          Shift k fill x ->
            let flatten distance base = case typed seen base of
                  Just (Shift j f parent) | f == fill && j <= maxBound - distance ->
                    flatten (distance+j) parent
                  _ -> (distance,base)
                (total,src) = flatten k x
                prior = [(j,z) | p <- I.keys seen, let z = Ref p Items :: Seq s a
                                , Just (Shift j f parent) <- [typed seen z]
                                , f == fill, nodeId parent == nodeId src]
             in case [z | (j,z) <- prior, j == total] of
                z:_ -> Node ref (Map id z)
                [] -> case [(j,z) | (j,z) <- prior, reuse && j < total] of
                  [] -> Node ref (Shift total fill src)
                  xs -> let (j,z) = foldl1 (\a b -> if fst a > fst b then a else b) xs
                         in Node ref (Shift (total-j) fill z)
          _ -> original

alternatives :: TypedGraph s -> [Alternative s]
alternatives graph = concatMap shifts bases
  where
    joint = shared graph
    bases = ("separate",specialize I.empty graph) :
      [("lcm",specialize joint graph) | not (I.null joint)]
    isShift :: Node s -> Bool
    isShift (Node _ Shift{}) = True
    isShift _ = False
    shifts (name,g)
      | length (filter isShift (I.elems (nodesOf g))) < 2 = [Alternative name g]
      | otherwise = nubBy same
          [Alternative name g, Alternative (name++"/flat") (delays False g),
           Alternative (name++"/reuse") (delays True (delays False g))]
    -- Only compare the unchanged nodes' delay wiring within this one pass.
    same (Alternative _ a) (Alternative _ b) = signature a == signature b
    signature = map (\(i,n@(Node _ op)) -> (i,opName op,parents n)) . I.toList . nodesOf
