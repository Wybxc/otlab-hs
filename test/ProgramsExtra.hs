{-# LANGUAGE TypeApplications, DataKinds #-}
-- Additional behavior checks using only the public combinators.
module ProgramsExtra where
import Data.Bits (xor)
import Data.Maybe (fromMaybe)
import OTLab
import Programs

newtype Affine = A (Int,Int) deriving (Ord,Eq,Show)
instance Semigroup Affine where
  A (a,b) <> A (c,d) = A ((c*a) `mod` 7,(c*b+d) `mod` 7)
instance Monoid Affine where
  mempty = A (1,0)

asBody :: Build s (Seq s Ink) -> Build s (Scene s)
asBody = fmap draw

scalar :: Build s (Val s Ink) -> Build s (Scene s)
scalar action = results . (:[]) <$> action

extra :: [(String,Program)]
extra =
  [ ("keep7",checks [7]),("range7",threshold 100)
  , ("duo",checks [3,7]),("duoExact",checks [3,7]),("wide",checks [17,19])
  , ("z80",z80),("sum2",rightSum 2)
  , ("shared",program $ do
      ds <- inputDigits
      r <- decimal ds >>= (`modulo` 7)
      body <- mapHost drawDigit ds
      a <- mapHost tailNumber r
      b <- mapHost (yes . (==0)) r
      pure (beside body [a,b]))
  , ("both",program $ do
      ds <- inputDigits
      n <- decimal ds
      a <- modulo n 3
      b <- modulo n 7
      body <- mapHost drawDigit ds
      flag <- zipE (\x y -> yes (x==0 && y==0)) a b
      pure (beside body [flag]))
  , ("residues",program $ do
      ds <- inputDigits
      body <- mapE (`modE` 7) ds >>= mapHost drawDigit
      flag <- decimal ds >>= (`modulo` 7) >>= mapHost (yes . (==0))
      pure (beside body [flag]))
  , ("prefix",program $ do
      ds <- inputDigits
      let next s x = let v = (s+x) `mod` 3 in (v,v)
      ps <- scanL next 0 ds
      body <- zipE (\d v -> marked d (v==0)) ds ps
      count <- foldE (\n v -> (n+fromEnum (v==0)) `mod` 10) 0 ps
      trailing <- mapHost tailNumber count
      pure (beside body [trailing]))
  , ("unique",program $ do
      ds <- inputDigits
      let step q x = (max q x,q)
      left <- scanL step (-1) ds
      right <- scanR step (-1) ds
      others <- zipE max left right
      asBody (zipE (\d v -> marked d (d>v)) ds others))
  , ("peaks",program $ do
      ds <- inputDigits
      peaks <- local (\l c r -> maybe True (<c) l && maybe True (<c) r) ds
      body <- zipE marked ds peaks
      count <- foldE (\n b -> (n+fromEnum b) `mod` 10) 0 peaks
      out <- mapHost tailNumber count
      pure (beside body [out]))
  , ("mod7",program $ do
      n <- inputDigits >>= decimal
      scalar (modulo n 7 >>= mapHost (yes . (==0))))
  , ("affine7",program $ do
      m <- inputDigits >>= reduceE (\d -> A (3,d `mod` 7))
      scalar (mapHost (\(A (_,r)) -> yes (r==0)) m))
  , ("depth",program $ do
      xs <- source "()"
      let step n c = let t = n + if c=='(' then 1 else -1
                      in if n>=0 && t>=0 && t<=4 then t else -1
      scalar (foldE step (0::Int) xs >>= mapHost (yes . (==0))))
  , ("sequential",program $ do
      xs <- source "ABCD"
      let first q x = let a = fromMaybe x q in (Just a,glyph a)
      asBody (scanL first Nothing xs))
  , ("snapshot",program $ do
      xs <- source "ABCD"
      asBody (local (\l c _ -> glyph (fromMaybe c l)) xs))
  , ("focus",program $ do
      xs <- source "AB0" >>= filterE (/='0')
      drawSelected <$> local (\l c _ -> glyph (fromMaybe c l)) xs)
  , ("highlight",program $ do
      cs <- source "AB\"\\"
      let next (inside,esc) c =
            let here = if c == '"' && not esc then not inside else inside
             in ((here,not esc && c=='\\'), if here || inside then ink ['!',c] else glyph c)
      asBody (scanL next (False,False) cs))
  , ("chart",program $ do
      ds <- inputDigits
      top <- foldE max 0 ds >>= broadcast
      asBody (zipE (\d m -> (ink "dot"){dx=30,dy=600*d `div` max 1 m,advance=350}) ds top))
  , ("pairs",program $ do
      xs <- source "A"
      drawPieces <$> replace [Pattern [Column "A" (const "1"),Column "A" (const "0")]] xs)
  , ("priority",program $ do
      xs <- source "AB"
      let pattern' sets out = Pattern (zipWith (\s c -> Column s (const [c])) sets out)
      drawPieces <$> replace [pattern' ["A","AB"] "10",pattern' ["AB","B"] "01",
                               pattern' ["A","A","B"] "000"] xs)
  , ("mergeShift",program $ do
      xs <- inputBits
      asBody (shift 3 0 xs >>= mapHost (1-) >>= shift 5 1 >>= mapHost drawDigit))
  , ("parity",program $ do
      xs <- inputBits
      pairs <- local (\_ x r -> (x,fromMaybe 0 r)) xs
      let next q (x,r) = let b = fromMaybe x q `xor` r in (Just b,b)
      asBody (scanL next Nothing pairs >>= mapHost drawDigit))
  , ("pair",program $ do
      xs <- source "01"
      asBody (local (\_ c r -> if r==Just '1' then (glyph c){dx=18,dy=96,advance=648}
                                                   else glyph c) xs))
  , ("metrics",program $ do
      xs <- source "01"
      asBody (mapHost (\c -> (glyph c){advance=if c=='0' then 420 else 730}) xs))
  ] ++ [("shift"++show k,program $ asBody (inputBits >>= shift k 0 >>= mapHost drawDigit))
       | k <- [1,2,4,6,8,9]]

allPrograms :: [(String,Program)]
allPrograms = [(name e,example e) | e <- examples] ++ extra
