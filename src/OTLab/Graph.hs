{-# LANGUAGE GADTs, ScopedTypeVariables #-}
-- Graph-wide queries do not inspect, compare or hash host-language functions.
module OTLab.Graph where

import Control.Monad (unless, when)
import Data.Char (isAscii, isPrint)
import qualified Data.IntMap.Strict as I
import qualified Data.IntSet as S
import Data.List (intercalate, nub, sortOn)
import Data.Ord (Down(..))
import Data.Proxy (Proxy(..))
import Data.Typeable (typeRep)
import OTLab.Language
import OTLab.Types


deps :: Op s k a -> [Id]
deps op = case op of
  Input{} -> []
  Map _ x -> [nodeId x]
  Tabulate _ x -> [nodeId x]
  Zip _ x y -> [nodeId x,nodeId y]
  Filter _ x -> [nodeId x]
  Scan _ _ _ x -> [nodeId x]
  Fold _ _ x -> [nodeId x]
  Summary _ _ _ _ x -> [nodeId x]
  Reduce _ x -> [nodeId x]
  Local _ x -> [nodeId x]
  Shift _ _ x -> [nodeId x]
  Spread x -> [nodeId x]
  Decimal x -> [nodeId x]
  Mod _ x -> [nodeId x]
  AtLeast _ x -> [nodeId x]
  Replace _ _ x -> [nodeId x]

parents :: Node s -> [Id]
parents (Node _ op) = deps op

roots :: Scene s -> [Id]
roots (Scene b ts) = body ++ map nodeId ts
  where
    body = case b of
      NoBody -> []
      Single e -> [nodeId e]
      Several e -> [nodeId e]
      Visible e -> [nodeId e]
      Fragments e -> [nodeId e]

nodesOf :: TypedGraph s -> I.IntMap (Node s)
nodesOf (TypedGraph ns _) = ns

sceneOf :: TypedGraph s -> Scene s
sceneOf (TypedGraph _ sc) = sc

inputs :: TypedGraph s -> [(Id,String)]
inputs g = [(i,a) | (i,Node _ (Input a)) <- I.toList (nodesOf g)]

inputInfo :: TypedGraph s -> Check (Id,String)
inputInfo g = case inputs g of
  [(i,a)] -> do
    unless (not (null a) && a == nub a && all (\c -> isAscii c && isPrint c) a)
      (Left "source requires distinct printable ASCII characters")
    pure (i,a)
  _ -> Left "A scene requires one shared input. Bind the input once, then reuse its reference."

-- IDs are topological: a reference cannot be obtained until its node exists.
liveGraph :: TypedGraph s -> TypedGraph s
liveGraph (TypedGraph ns sc) = TypedGraph (I.restrictKeys ns live) sc
  where
    live = I.foldrWithKey step (S.fromList (roots sc)) ns
    step i n wanted | S.member i wanted = S.union wanted (S.fromList (parents n))
                    | otherwise = wanted

checkedGraph :: TypedGraph s -> Check (TypedGraph s)
checkedGraph raw = do
  let g = liveGraph raw
  (_,alphabet) <- inputInfo g
  mapM_ (checkNode alphabet) (I.toList (nodesOf g))
  pure g
  where
    checkNode :: String -> (Id, Node s) -> Check ()
    checkNode alphabet (i,Node _ op) = do
      when (any (>= i) (deps op)) (Left "non-topological graph reference")
      case op of
        Shift k _ _ | k < 1 -> Left "shift distance must be positive"
        Mod k _ | k <= 0 -> Left "modulus must be positive"
        Replace own pats x -> do
          unless (nodeId x `elem` map fst (inputs raw))
            (Left "pattern replacement currently requires the original input")
          when (null pats) (Left "empty pattern set")
          mapM_ (checkPattern alphabet own) pats
        _ -> pure ()
    checkPattern alphabet own (Pattern cs) = do
      when (null cs) (Left "empty pattern")
      let valid (Column chars _) = not (null chars) && chars == nub chars && all (`elem` alphabet) chars
      unless (all valid cs) (Left "invalid pattern column")
      let emits (Column chars f) = all (not . null . f) chars
      unless (all emits (if own == First then take 1 cs else cs))
        (Left "empty output fragment is not supported")

rankPatterns :: [Pattern] -> [Pattern]
rankPatterns = sortOn (\(Pattern cs) -> Down (length cs))

opName :: Op s k a -> String
opName op = case op of
  Input a -> "Input " ++ show a
  Map{} -> "MapHost"
  Tabulate (Certificate rows) _ -> "Table " ++ show (length rows)
  Zip{} -> "Zip"
  Filter{} -> "Filter"
  Scan dir _ _ _ -> "Scan " ++ show dir
  Fold{} -> "Fold"
  Summary name _ _ _ _ -> "Fold " ++ name
  Reduce{} -> "Reduce"
  Local{} -> "Local"
  Shift k _ _ -> "Shift " ++ show k
  Spread{} -> "Broadcast"
  Decimal{} -> "Decimal"
  Mod k _ -> "Mod " ++ show k
  AtLeast k _ -> "AtLeast " ++ show k
  Replace own _ _ -> "Replace " ++ show own

graphLines :: TypedGraph s -> [String]
graphLines (TypedGraph ns sc) = map render (I.elems ns) ++ ["outputs " ++ ids (roots sc)]
  where
    ids = intercalate ", " . map (('%':) . show)
    render (Node (x :: Expr s k a) op) =
      ids [nodeId x] ++ " = " ++ opName op ++ "(" ++ ids (deps op) ++ ")  :: "
        ++ show (shapeOf x) ++ " " ++ show (typeRep (Proxy @a))
