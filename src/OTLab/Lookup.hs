-- | A closed executable IR. Constructors encode legal actions and cursor
-- disciplines. The backend has no node ids, Haskell closures or plan stages.
module OTLab.Lookup where

import Control.Monad (unless)
import Data.Char (isAscii, isPrint)
import Data.List (intercalate, nub)
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import qualified Data.Set as S
import Data.Set (Set)
import Text.Read (readMaybe)
import OTLab.Types (Point)

-- A stable symbolic name, independent of packing order in the final font.
data Glyph = G !Int !Int deriving (Eq,Ord,Read,Show)
data Metric = Metric { outline :: Maybe String, width :: Int } deriving (Eq,Ord,Read,Show)
type Group = Set Glyph
type Mapping = Map Glyph Glyph
type Pins = Map Glyph Point

-- Context groups are stored nearest first on each side. Only the center
-- is consumed by Chain and Reverse. One total mapping is its first coverage.
data Rule = Rule { behind :: [Group], change :: Mapping, ahead :: [Group] }
  deriving (Eq,Ord,Read,Show)
data Parent = Base | Mark deriving (Eq,Ord,Read,Show)
data Lookup
  = Single Mapping
  | Chain [Rule]
  | Reverse [Rule]
  | Capture [[Mapping]]          -- one action per position, consume whole span
  | Expand (Map Glyph [Glyph])
  | Ligate [([Glyph],Glyph)]
  | Adjust (Map Glyph Point)
  | Connect Pins Pins
  | MarkAttach Parent Pins Pins
  deriving (Eq,Ord,Read,Show)

data IR = IR
  { cmap :: Map Char Glyph
  , metrics :: Map Glyph Metric
  , lookups :: [Lookup]
  } deriving (Eq,Read,Show)

notdef :: Glyph
notdef = G 0 0

glyphIds :: IR -> Map Glyph Int
glyphIds ir = M.fromAscList (zip (M.keys (metrics ir)) [0..])

encoding :: Lookup -> String
encoding lookup' = case lookup' of
  Single{} -> "GSUB1"
  Expand{} -> "GSUB2"
  Ligate{} -> "GSUB4"
  Capture{} -> "GSUB5"
  Chain{} -> "GSUB6"
  Reverse{} -> "GSUB8"
  Adjust{} -> "GPOS1"
  Connect{} -> "GPOS3"
  MarkAttach Base _ _ -> "GPOS4"
  MarkAttach Mark _ _ -> "GPOS6"

feature :: Lookup -> String
feature Adjust{} = "kern"
feature Connect{} = "kern"
feature (MarkAttach Base _ _) = "mark"
feature (MarkAttach Mark _ _) = "mkmk"
feature _ = "calt"

substitution :: Lookup -> Bool
substitution = (=="calt") . feature

ruleCount :: Lookup -> Int
ruleCount op = case op of
  Single{} -> 1
  Chain rs -> length rs
  Reverse rs -> length rs
  Capture rs -> length rs
  Ligate rs -> length rs
  Expand m -> M.size m
  Adjust m -> M.size m
  _ -> 1

radius :: Lookup -> Int
radius op = case op of
  Chain rs -> maximum (0 : map spanOf rs)
  Reverse rs -> maximum (0 : map spanOf rs)
  Capture rs -> maximum (1 : map length rs) - 1
  Ligate rs -> maximum (1 : map (length . fst) rs) - 1
  Single{} -> 0
  Expand{} -> 0
  Adjust{} -> 0
  _ -> 1
  where spanOf r = max (length (behind r)) (length (ahead r))

references :: Lookup -> Group
references op = case op of
  Single m -> srcDst m
  Chain rs -> S.unions (map guardRefs rs)
  Reverse rs -> S.unions (map guardRefs rs)
  Capture pats -> S.unions (map srcDst (concat pats))
  Expand m -> M.keysSet m <> S.fromList (concat (M.elems m))
  Ligate pairs -> S.fromList [g | (word,y) <- pairs, g <- y:word]
  Adjust m -> M.keysSet m
  MarkAttach _ a b -> M.keysSet a <> M.keysSet b
  Connect a b -> M.keysSet a <> M.keysSet b
  where
    srcDst m = M.keysSet m <> S.fromList (M.elems m)
    guardRefs (Rule l m r) = S.unions (srcDst m:l++r)

-- A text document executable without the graph or planner. Keep one
-- complete lookup per line. The syntax is local to this prototype.
renderIR :: IR -> String
renderIR ir = "IR {cmap = " ++ show (cmap ir)
  ++ "\n   ,metrics = fromList\n      [" ++ rows (M.toAscList (metrics ir))
  ++ "]\n   ,lookups =\n      [" ++ rows (lookups ir) ++ "]\n   }\n"
  where rows xs = intercalate "\n      ," (map show xs)

readIR :: String -> Either String IR
readIR text = do
  ir <- maybe (Left "malformed lookup document") Right (readMaybe text)
  validate ir
  pure ir

validate :: IR -> Either String ()
validate ir = do
  let ms = metrics ir
      ls = lookups ir
      valid p reason = unless p (Left reason)
      refs = S.unions (S.fromList (M.elems (cmap ir)):map references ls)
      rank l = case feature l of "calt" -> 0::Int; "kern" -> 1; "mark" -> 2; _ -> 3
      phase = map rank ls
      goodMetric (Metric v w) = w >= 0 && w <= 65535 && maybe (w == 0) (not . null) v
  valid (not (M.null ms) && fst (M.findMin ms) == notdef && M.size ms <= 65535) "invalid glyph directory"
  valid (not (M.null (cmap ir)) && refs `S.isSubsetOf` M.keysSet ms) "unbound glyph"
  valid (all (\c -> isAscii c && isPrint c) (M.keys (cmap ir))) "expected a printable ASCII alphabet"
  valid (S.notMember notdef refs && M.lookup notdef ms == Just (Metric Nothing 0)) "reserved .notdef used"
  valid (all goodMetric ms) "missing outline or invalid width"
  valid (and (zipWith (<=) phase (drop 1 phase))) "out-of-order features"
  mapM_ check ls
  let bases = S.unions [M.keysSet ps | MarkAttach Base ps _ <- ls]
      children = [M.keysSet cs | MarkAttach _ _ cs <- ls]
      marks = S.unions children
      parents = S.unions [M.keysSet ps | MarkAttach Mark ps _ <- ls]
      positioning = filter (not . substitution) ls
      anchors = [() | Connect{} <- positioning]
  valid (S.disjoint bases marks && parents `S.isSubsetOf` marks && all (==marks) children)
    "inconsistent base and mark classes"
  valid (all (\g -> width (ms M.! g) == 0) marks) "marks require zero advance"
  valid (null anchors || length positioning == 1) "cursive positioning must be isolated"
  where
    check op = unless (good op) (Left ("malformed " ++ encoding op))
    good (Single m) = not (M.null m)
    good (Chain rs) = not (null rs) && all validRow rs
    good (Reverse rs) = not (null rs) && all validRow rs
    good (Capture ps) = not (null ps) && all (\p -> not (null p) && all (not . M.null) p) ps
    good (Expand m) = not (M.null m) && all ((>=2) . length) m
    good (Ligate ps) = not (null ps) && all ((>=2) . length . fst) ps &&
                       length (nub (map fst ps)) == length ps
    good (Adjust m) = pins m
    good (MarkAttach _ parents children) = pins parents && pins children
    good (Connect exits entries) = pins exits && pins entries && all ((==0) . fst) entries
    validRow (Rule l m r) = not (M.null m) && all (not . S.null) (l++r)
    pins m = not (M.null m) && all (\(x,y) -> fits x && fits y) m
    fits n = n >= -32768 && n <= 32767
