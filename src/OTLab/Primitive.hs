-- | Backend-independent, finite plan. No graph callbacks and no OpenType tags.
-- Labels are local to a plan. A later cover is free to split one into variants.
module OTLab.Primitive where

import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as I
import Data.List (find, mapAccumL)
import Data.Maybe (listToMaybe)
import qualified Data.Map.Strict as M
import Data.Map.Strict (Map)
import OTLab.Types (Check, Direction(..), Id, Ink(..), Point)

type Label = Int
type Tape = [(Int,Label)]          -- input origin and logical label
type Step = (Int,Label)           -- successor state and output
type Rows = IntMap (Map (Label,Maybe Label) Step)

-- A boundary test distinguishes presence from absence without duplicating
-- every row for every possible following label. The first letter represents
-- the entire non-empty class in the transition table.
data Preview = None | ReadAt !Int | HasNext deriving (Eq,Show)

representatives :: Preview -> [Label] -> [Label]
representatives None = const []
representatives HasNext = take 1
representatives (ReadAt _) = id

-- Preview is on the unread side. State 0 is initial. Local kernels may retain
-- the old left value as a finite state.
data Machine = Machine
  { direction :: Direction, look :: Preview, alphabet :: [Label], rows :: Rows }
  deriving (Eq,Show)

distance :: Machine -> Int
distance m = case look m of None -> 0; ReadAt k -> k; HasNext -> 1

stepAt :: Machine -> Int -> Label -> Maybe Label -> Step
stepAt m q a b = (rows m I.! q) M.! (a,key)
  where key = case look m of
          None -> Nothing
          HasNext -> b >> listToMaybe (alphabet m)
          ReadAt _ -> b

data Edit
  = Contract [([Label],Label)]
  | Capture [[IntMap Label]]
  | Unpack (IntMap [Label])
  deriving (Eq,Show)

data Attachment
  = Marks (IntMap Point) (IntMap Point)  -- bases' exits, marks' common exit per glyph
          (IntMap Point)                 -- child entries
  | Cursive (IntMap Point) (IntMap Point)
  deriving (Eq,Show)

data Primitive
  = Local Machine
  | Scan Machine
  | Rewrite Edit
  | Advance (IntMap Int)
  | Offset (IntMap Point)
  | Attach Attachment
  deriving (Eq,Show)

data Stage = Stage
  { made :: [Id], live :: [Id], purpose :: String, primitive :: Primitive }
  deriving (Eq,Show)

data Plan = Plan
  { inputMap :: Map Char Label
  , atInput :: [Id]
  , stages :: [Stage]
  , artwork :: IntMap (Maybe Ink)
  } deriving (Eq,Show)

machine :: Primitive -> Maybe Machine
machine (Scan t) = Just t
machine (Local t) = Just t
machine _ = Nothing

brief :: Primitive -> String
brief prim = case prim of
  Scan m -> "Scan " ++ detail m
  Local m -> "Local " ++ detail m
  Rewrite (Contract rs) -> "Rewrite/contract " ++ show (length rs)
  Rewrite (Capture rs) -> "Rewrite/capture " ++ show (length rs)
  Rewrite (Unpack rs) -> "Rewrite/expand " ++ show (I.size rs)
  Advance{} -> "Advance"
  Offset{} -> "Offset"
  Attach Marks{} -> "Attach/marks"
  Attach Cursive{} -> "Attach/connect"
  where
    detail m = show (direction m) ++ " states=" ++ show (I.size (rows m))
            ++ " inputs=" ++ show (length (alphabet m)) ++ " preview=" ++ show (look m)

-- Snapshot semantics, independent of in-place lookup traversal.
runMachine :: Machine -> Tape -> Tape
runMachine m xs = orient (snd (mapAccumL step 0 (zip stream preview)))
  where
    orient = if direction m == Forward then id else reverse
    stream = orient xs
    preview = drop (distance m) (map (Just . snd) stream) ++ repeat Nothing
    step state ((origin,g),next) = let (q,h) = stepAt m state g next in (q,(origin,h))

runEdit :: Edit -> Tape -> Tape
runEdit _ [] = []
runEdit op xs@(cell@(i,g):rest) = case op of
  Contract entries -> case find (\(w,_) -> map snd (take (length w) xs) == w) entries of
    Nothing -> fallback
    Just (w,target) -> (i,target) : runEdit op (drop (length w) xs)
  Capture entries -> case find applies entries of
    Nothing -> fallback
    Just maps -> [(j,col I.! a) | (col,(j,a)) <- zip maps xs] ++ runEdit op (drop (length maps) xs)
  Unpack table -> [(i,a) | a <- I.findWithDefault [g] g table] ++ runEdit op rest
  where
    fallback = cell : runEdit op rest
    applies maps = let pairs = zip maps xs in length pairs == length maps &&
                         all (\(col,(_,a)) -> I.member a col) pairs

tapes :: Plan -> String -> Check [Tape]
tapes p text
  | null text = Left "empty input"
  | otherwise = do
      gs <- mapM (\c -> maybe (Left ("unknown character " ++ show c)) Right
                         (M.lookup c (inputMap p))) text
      pure (scanl next (zip [0..] gs) (map primitive (stages p)))
  where
    next xs (Rewrite op) = runEdit op xs
    next xs op = maybe xs (`runMachine` xs) (machine op)

-- The visible projection is independent of the lookup IR. Marks and
-- connections in this stage describe a chain of consecutive anchors.
interpret :: Plan -> String -> Check [(Int, Ink)]
interpret p text = do
  tape <- last <$> tapes p text
  cells <- traverse (\(i,g) -> maybe (Left "missing final plan label") (Right . (i,g,))
                              (I.lookup g (artwork p))) tape
  let widths = I.unions [w | Stage _ _ _ (Advance w) <- stages p]
      offsets = I.unions [ps | Stage _ _ _ (Offset ps) <- stages p]
      pins = [a | Stage _ _ _ (Attach a) <- stages p]
      resolve (pen,previous) (i,g,v) =
        let (x,y) = I.findWithDefault (0,0) g offsets
            width = I.findWithDefault 0 g widths
            (entry,exit) = case pins of
              [] -> (Nothing,Nothing)
              Marks bases marks children : _ -> (I.lookup g children,I.lookup g (I.union bases marks))
              Cursive exits entries : _ -> (I.lookup g entries,I.lookup g exits)
            (u,t) = case (previous,entry) of
              (Just (a,b),Just (c,d)) -> (a-c-pen,b-d)
              _ -> (x,y)
            following = fmap (\(a,b) -> (pen+u+a,t+b)) exit
            art obj = (i,obj {dx=u,dy=t,advance=width,incoming=Nothing,outgoing=Nothing})
         in ((pen+width,following),fmap art v)
  pure [r | Just r <- snd (mapAccumL resolve (0,Nothing) cells)]
