{-# LANGUAGE DataKinds, GADTs, RankNTypes, RoleAnnotations, ScopedTypeVariables #-}
{-# LANGUAGE DerivingStrategies, GeneralizedNewtypeDeriving, TypeApplications #-}
{-# LANGUAGE TypeOperators, UndecidableInstances, FlexibleContexts #-}
-- | Deep embedding. Only 'emit' allocates a node. Binding a reference creates
-- no dependency on unrelated nodes allocated by earlier actions.
module OTLab.Language where

import Control.Monad.State.Strict (State, get, put, runState)
import Data.IntMap.Strict (IntMap)
import qualified Data.IntMap.Strict as I
import Data.Kind (Type)
import qualified Data.Map.Strict as M
import Data.Proxy (Proxy(..))
import Data.Typeable (Typeable)
import GHC.TypeNats (KnownNat, Nat, natVal, type (<=))
import Numeric.Natural (Natural)
import OTLab.Types

type Value a = (Ord a, Show a, Typeable a)

data Shape = Items | Selected | Scalar | Segments deriving (Eq, Ord, Show)
class Typeable k => Aligned (k :: Shape)
instance Aligned 'Items
instance Aligned 'Scalar
class Typeable k => Stream (k :: Shape)
instance Stream 'Items
instance Stream 'Selected

-- Each column consumes one input, and owns its output. Literal rules assign
-- the whole replacement to the first input, captures preserve each origin.
data Column = Column String (Char -> String)
data Pattern = Pattern [Column]
data Ownership = First | PerColumn deriving (Eq, Show)

-- Nominal roles block Data.Coerce from retyping an id or changing its arena.
type role Expr nominal nominal nominal
data Expr (s :: Type) (k :: Shape) a = Ref { nodeId :: !Id, shapeOf :: !Shape }
type Seq s a = Expr s 'Items a
type Val s a = Expr s 'Scalar a
type Subseq s a = Expr s 'Selected a
type Pieces s = Expr s 'Segments Ink

-- Functions on leaves are run by the graph interpreter or table builder only.
data Op s k a where
  Input     :: String -> Op s 'Items Char
  Map       :: Value a => (a -> b) -> Expr s k a -> Op s k b
  Tabulate  :: Value a => Certificate a b -> Expr s k a -> Op s k b
  Zip       :: (Aligned k, Value a, Value b) =>
               (a -> b -> c) -> Expr s k a -> Expr s k b -> Op s k c
  Filter    :: Value a => (a -> Bool) -> Seq s a -> Op s 'Selected a
  Scan      :: (Stream k, Value q, Value a) =>
               Direction -> (q -> a -> (q,b)) -> q -> Expr s k a -> Op s k b
  Fold      :: (Stream k, Value a) =>
               (q -> a -> q) -> q -> Expr s k a -> Op s 'Scalar q
  Summary   :: (Stream k, Value q) =>
               String -> q -> (q -> Digit -> q) -> (q -> b) -> Expr s k Digit -> Op s 'Scalar b
  Reduce    :: (Stream k, Value a, Monoid m) =>
               (a -> m) -> Expr s k a -> Op s 'Scalar m
  Local     :: (Stream k, Value a) =>
               (Maybe a -> a -> Maybe a -> b) -> Expr s k a -> Op s k b
  Shift     :: Int -> a -> Seq s a -> Op s 'Items a
  Spread    :: Val s a -> Op s 'Items a
  Decimal   :: Stream k => Expr s k Digit -> Op s 'Scalar Natural
  Mod       :: (Integral a, Value a) => a -> Expr s k a -> Op s k a
  AtLeast   :: Natural -> Val s Natural -> Op s 'Scalar Bool
  Replace   :: Ownership -> [Pattern] -> Seq s Char -> Op s 'Segments Ink

data Node s where
  Node :: (Typeable k, Value a) => Expr s k a -> Op s k a -> Node s

data Body s = NoBody | Single (Seq s Ink) | Several (Seq s [Ink])
            | Visible (Subseq s Ink) | Fragments (Pieces s)
data Scene s = Scene (Body s) [Val s Ink]
data TypedGraph s = TypedGraph (IntMap (Node s)) (Scene s)
data Program = forall s. Program (TypedGraph s)

type role Build nominal nominal
newtype Build s a = Build (State (IntMap (Node s)) a)
  deriving newtype (Functor, Applicative, Monad)

program :: (forall s. Build s (Scene s)) -> Program
program build = case build of
  Build action -> let (scene, nodes) = runState action I.empty
                   in Program (TypedGraph nodes scene)

opShape :: Op s k a -> Shape
opShape op = case op of
  Input{} -> Items
  Map _ x -> shapeOf x
  Tabulate _ x -> shapeOf x
  Zip _ x _ -> shapeOf x
  Filter{} -> Selected
  Scan _ _ _ x -> shapeOf x
  Fold{} -> Scalar
  Summary{} -> Scalar
  Reduce{} -> Scalar
  Local _ x -> shapeOf x
  Shift{} -> Items
  Spread{} -> Items
  Decimal{} -> Scalar
  Mod _ x -> shapeOf x
  AtLeast{} -> Scalar
  Replace{} -> Segments

emit :: (Typeable k, Value a) => Op s k a -> Build s (Expr s k a)
emit op = Build $ do
  nodes <- get
  let i = I.size nodes
      ref = Ref i (opShape op)
  put $! I.insert i (Node ref op) nodes
  pure ref

source :: String -> Build s (Seq s Char)
source = emit . Input

inputDigits, inputBits :: Build s (Seq s Digit)
inputDigits = source "0123456789" >>= mapHost (\c -> fromEnum c - fromEnum '0')
inputBits = source "01" >>= mapHost (\c -> if c == '1' then 1 else 0)

mapHost :: (Typeable k, Value a, Value b) => (a -> b) -> Expr s k a -> Build s (Expr s k b)
mapHost f x = emit (Map f x)

-- Symbolic lambdas construct graph nodes. The hidden constructor prevents
-- inspection of a term's future value by user code.
newtype Term s k a = Term (Build s (Expr s k a))

mapE :: (Term s k a -> Term s k b) -> Expr s k a -> Build s (Expr s k b)
mapE f x = case f (Term (pure x)) of Term build -> build

modE :: (Typeable k, Integral a, Value a) => Term s k a -> a -> Term s k a
modE (Term build) k = Term (build >>= (\x -> modulo x k))

atLeastE :: Term s 'Scalar Natural -> Natural -> Term s 'Scalar Bool
atLeastE (Term build) k = Term (build >>= (\x -> atLeast x k))

liftHost :: (Typeable k, Value a, Value b) => (a -> b) -> Term s k a -> Term s k b
liftHost f (Term build) = Term (build >>= mapHost f)

-- An optional finite graph of a function. Only its rows enter the program.
-- Applying a certificate requires coverage of all abstract inputs presented
-- by the table builder, not just the strings used to price alternatives.
newtype Certificate a b = Certificate (M.Map a b) deriving (Eq,Show)

certifyOn :: Ord a => [a] -> (a -> b) -> Certificate a b
certifyOn xs f = Certificate (M.fromList [(x,f x) | x <- xs])

certify :: Finite a => (a -> b) -> Certificate a b
certify = certifyOn universe

casesOf :: Certificate a b -> [(a,b)]
casesOf (Certificate table) = M.toAscList table

applyTable :: (Ord a, Show a) => Certificate a b -> a -> Check b
applyTable (Certificate table) x = maybe
  (Left ("finite map has no row for " ++ show x)) Right (M.lookup x table)

tableE :: (Typeable k, Value a, Value b) =>
          Certificate a b -> Term s k a -> Term s k b
tableE cert (Term build) = Term (build >>= emit . Tabulate cert)

zipE :: (Aligned k, Value a, Value b, Value c) =>
        (a -> b -> c) -> Expr s k a -> Expr s k b -> Build s (Expr s k c)
zipE f x y = emit (Zip f x y)

select :: Value a => Val s Bool -> a -> a -> Build s (Val s a)
select test yes no = mapHost (\b -> if b then yes else no) test

scanE :: (Value a, Value b, Value q, Stream k) =>
         Direction -> (q -> a -> (q,b)) -> q -> Expr s k a -> Build s (Expr s k b)
scanE dir f s x = emit (Scan dir f s x)

scanL, scanR :: (Value a, Value b, Value q, Stream k) =>
                (q -> a -> (q,b)) -> q -> Expr s k a -> Build s (Expr s k b)
scanL = scanE Forward
scanR = scanE Backward

foldE :: (Stream k, Value a, Value q) =>
         (q -> a -> q) -> q -> Expr s k a -> Build s (Val s q)
foldE f s x = emit (Fold f s x)

reduceE :: (Stream k, Value a, Value m, Monoid m) =>
           (a -> m) -> Expr s k a -> Build s (Val s m)
reduceE f x = emit (Reduce f x)

shift :: Value a => Int -> a -> Seq s a -> Build s (Seq s a)
shift k fill x = emit (Shift k fill x)

local :: (Stream k, Value a, Value b) =>
         (Maybe a -> a -> Maybe a -> b) -> Expr s k a -> Build s (Expr s k b)
local f x = emit (Local f x)

filterE :: Value a => (a -> Bool) -> Seq s a -> Build s (Subseq s a)
filterE f x = emit (Filter f x)

broadcast :: Value a => Val s a -> Build s (Seq s a)
broadcast = emit . Spread

decimal :: Stream k => Expr s k Digit -> Build s (Val s Natural)
decimal = emit . Decimal

modulo :: (Typeable k, Integral a, Value a) => Expr s k a -> a -> Build s (Expr s k a)
modulo x k = emit (Mod k x)

atLeast :: Val s Natural -> Natural -> Build s (Val s Bool)
atLeast x k = emit (AtLeast k x)

-- Optionally track a modulus in the result type. The optimizer still sees Mod.
type role Residue nominal
newtype Residue (n :: Nat) = Residue { residue :: Natural } deriving (Eq,Ord,Show)

class Ord a => Finite a where
  universe :: [a]
instance Finite Bool where
  universe = [False,True]
instance (Finite a, Finite b) => Finite (a,b) where
  universe = [(a,b) | a <- universe, b <- universe]
instance Finite a => Finite (Maybe a) where
  universe = Nothing : map Just universe
instance (KnownNat n, 1 <= n) => Finite (Residue n) where
  universe = map Residue [0 .. natVal (Proxy @n) - 1]

moduloN :: forall n s. (KnownNat n, 1 <= n) => Val s Natural -> Build s (Val s (Residue n))
moduloN x = modulo x (natVal (Proxy @n)) >>= mapHost Residue

beside :: Seq s Ink -> [Val s Ink] -> Scene s
beside xs = Scene (Single xs)

besideMany :: Seq s [Ink] -> [Val s Ink] -> Scene s
besideMany xs = Scene (Several xs)

draw :: Seq s Ink -> Scene s
draw xs = beside xs []

drawSelected :: Subseq s Ink -> Scene s
drawSelected xs = Scene (Visible xs) []

results :: [Val s Ink] -> Scene s
results = Scene NoBody

replace :: [Pattern] -> Seq s Char -> Build s (Pieces s)
replace pats x = emit (Replace PerColumn pats x)

rewrite :: [(String,String)] -> Seq s Char -> Build s (Pieces s)
rewrite rules x = emit (Replace First (map literal rules) x)
  where
    literal (word,out) = Pattern [Column [c] (const part) | (c,part) <- zip word (out : repeat "")]

drawPieces :: Pieces s -> Scene s
drawPieces xs = Scene (Fragments xs) []
