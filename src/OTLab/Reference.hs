{-# LANGUAGE GADTs, ScopedTypeVariables #-}
-- Whole-sequence semantics. This module cannot see glyphs, plans or lookups.
module OTLab.Reference (observe, reference, resolve, Result) where

import Control.Monad (foldM, unless, when)
import Data.Dynamic (Dynamic, toDyn, fromDynamic)
import qualified Data.IntMap.Strict as I
import Data.List (find, mapAccumL)
import qualified Data.List as List
import Data.Typeable (Typeable)
import OTLab.Graph
import OTLab.Language
import OTLab.Types

type Result = [(Int, Ink)]
type ColumnOf a = [(Int,a)]
type Env = I.IntMap Dynamic

column :: Typeable a => Env -> Expr s k a -> Check (ColumnOf a)
column env x = maybe (Left ("missing typed column %" ++ show (nodeId x))) Right
  (I.lookup (nodeId x) env >>= fromDynamic)

observe :: Program -> String -> Check Result
observe (Program g) t = checkedGraph g >>= \ok -> reference ok t

reference :: TypedGraph s -> String -> Check Result
reference g text = do
  (_,alphabet) <- inputInfo g
  unless (not (null text) && all (`elem` alphabet) text) (Left "empty or out-of-domain input")
  let Scene body tails = sceneOf g
  env <- foldM evaluate I.empty (I.elems (nodesOf g))
  mainPart <- case body of
    NoBody -> pure []
    Single x -> column env x
    Visible x -> column env x
    Fragments x -> column env x
    Several x -> do
      chunks <- column env x
      when (any (null . snd) chunks) (Left "each body position needs at least one Ink")
      pure [(i,j) | (i,chunk) <- chunks, j <- chunk]
  extra <- concat <$> traverse (column env) tails
  pure (resolve (mainPart ++ extra))
  where
    n = length text
    scalar :: a -> ColumnOf a
    scalar a = [(n-1,a)]
    evaluate env (Node ref op) = do
      vals <- run env op
      pure (I.insert (nodeId ref) (toDyn vals) env)
    run :: Value a => Env -> Op s k a -> Check (ColumnOf a)
    run env op = case op of
      Input{} -> pure (zip [0..] text)
      Map f x -> map (fmap f) <$> column env x
      Tabulate cert x -> column env x >>= traverse (traverse (applyTable cert))
      Zip f x y -> do
        xs <- column env x
        ys <- column env y
        unless (map fst xs == map fst ys) (Left "Zip domains differ")
        pure [(i,f a b) | ((i,a),(_,b)) <- zip xs ys]
      Filter pred' x -> filter (pred' . snd) <$> column env x
      Fold f z x -> scalar . List.foldl' f z . map snd <$> column env x
      Summary _ z f finish x -> scalar . finish . List.foldl' f z . map snd <$> column env x
      Reduce f x -> scalar . balanced . map (f . snd) <$> column env x
      Spread x -> do
        xs <- column env x
        pure [(i,v) | (_,v) <- xs, i <- [0..n-1]]
      Scan dir f q x -> do
        vals <- column env x
        let orient :: [t] -> [t]
            orient = if dir == Forward then id else reverse
            next state (i,v) = let (state',b) = f state v in (state',(i,b))
        pure (orient (snd (mapAccumL next q (orient vals))))
      Shift k fill x -> do
        xs <- column env x
        pure (zip [0..] (take n (replicate k fill ++ map snd xs)))
      Local f x -> do
        xs <- column env x
        let neighbors = map (Just . snd) xs
        pure [(i,f l v r) | (l,(i,v),r) <- zip3 (Nothing:neighbors) xs (drop 1 neighbors ++ [Nothing])]
      Decimal x -> do
        ds <- map snd <$> column env x
        unless (all (\d -> 0 <= d && d < 10) ds) (Left "Decimal expects digits in 0..9")
        pure (scalar (List.foldl' (\a d -> a*10+fromIntegral d) 0 ds))
      Mod k x -> map (fmap (`mod` k)) <$> column env x
      AtLeast k x -> map (fmap (>=k)) <$> column env x
      Replace _ ps x -> rewriteText (rankPatterns ps) <$> column env x

balanced :: Monoid a => [a] -> a
balanced [] = mempty
balanced [x] = x
balanced xs = balanced (pairs xs)
  where
    pairs (a:b:rest) = (a <> b) : pairs rest
    pairs rest = rest

rewriteText :: [Pattern] -> ColumnOf Char -> Result
rewriteText _ [] = []
rewriteText ps xs@((i,c):more) = case find matches ps of
  Nothing -> (i,glyph c) : rewriteText ps more
  Just (Pattern cols) -> [(j,glyph d) | ((j,t),Column _ f) <- zip xs cols, d <- f t]
                       ++ rewriteText ps (drop (length cols) xs)
  where
    matches (Pattern cs) = let prefix = zip xs cs
      in length prefix == length cs && and [a `elem` allowed | ((_,a),Column allowed _) <- prefix]

-- Resolve the scene's consecutive anchors in absolute coordinates first.
resolve :: Result -> Result
resolve = snd . mapAccumL step (0,Nothing)
  where
    step (pen,previous) (origin,v) =
      let (x,y) = case (previous,incoming v) of
            (Just (a,b),Just (u,w)) -> (a-u,b-w)
            _ -> (pen + dx v,dy v)
          next = fmap (\(u,w) -> (x+u,y+w)) (outgoing v)
          placed = v {dx=x-pen,dy=y,incoming=Nothing,outgoing=Nothing}
       in ((pen+advance v,next),(origin,placed))
