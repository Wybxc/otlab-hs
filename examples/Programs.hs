{-# LANGUAGE DataKinds, TypeApplications #-}
-- | Ordinary client code. The compiler never branches on an example's name.
module Programs where

import Control.Monad (foldM, forM)
import Data.Bits (xor)
import Data.Char (digitToInt)
import Data.Maybe (fromMaybe, isJust)
import OTLab
import qualified OTLab.Symbolic as E

data Example = Example { name :: String, example :: Program, sample :: String }

yes :: Bool -> Ink
yes ok = if ok then tick else cross

tailNumber :: Show a => a -> Ink
tailNumber = ink . ('|':) . show

marked :: Digit -> Bool -> Ink
marked d flag = ink ((if flag then "!" else "") ++ show d)

checks :: [Natural] -> Program
checks divisors = program $ do
  ds <- inputDigits
  n <- decimal ds
  body <- mapHost drawDigit ds
  flags <- forM divisors $ \k -> do
    r <- mapE (\x -> x `E.mod` k) n
    mapHost (yes . (==0)) r
  pure (beside body flags)

threshold :: Natural -> Program
threshold limit = program $ do
  ds <- inputDigits
  n <- decimal ds
  body <- mapHost drawDigit ds
  large <- atLeast n limit
  r <- moduloN @7 n
  flag <- zipE (\a b -> yes (a && residue b == 0)) large r
  pure (beside body [flag])

preview :: Program
preview = program $ do
  xs <- inputBits
  let prefix s x = (s `xor` x,s `xor` x)
  p <- scanL prefix 0 xs
  z <- local (\_ c r -> c `xor` fromMaybe 0 r) p
  y <- scanL prefix 0 z
  draw <$> mapHost drawDigit y

cascade :: [Int] -> Program
cascade radices = program $ do
  xs <- inputBits
  let next prev k = scanL (\s x -> let v = (s+x) `mod` k in (v,v)) 0 prev
  out <- foldM next xs radices
  draw <$> mapHost drawDigit out

maxmark :: Program
maxmark = program $ do
  ds <- inputDigits
  m <- foldE max 0 ds
  ms <- broadcast m
  body <- zipE (\d high -> marked d (d==high)) ds ms
  out <- mapHost tailNumber m
  pure (beside body [out])

sharedShift :: Program
sharedShift = program $ do
  xs <- inputBits
  a <- shift 3 0 xs
  b <- shift 5 0 a
  c <- shift 8 0 xs
  body <- zipE (\d flag -> marked d (flag==1)) a b
  count <- foldE (\n d -> (n+d) `mod` 10) 0 c
  out <- mapHost tailNumber count
  pure (beside body [out])

quoted :: Program
quoted = program $ do
  xs <- source "0123456789\""
  let annotate inside c = (inside /= (c=='"'), (c,not inside && c/='"'))
      drawChar (c,flag) = if flag then ink ['!',c] else glyph c
  annotated <- scanL annotate False xs
  -- digitToInt cannot be evaluated on a quote. Rejected slots never call it.
  outside <- filterE snd annotated >>= mapHost (digitToInt . fst)
  seen <- foldE (\_ _ -> True) False outside
  rem7 <- decimal outside >>= (`modulo` 7)
  answer <- zipE (\r anyDigit -> yes (anyDigit && r==0)) rem7 seen
  body <- mapHost drawChar annotated
  pure (beside body [answer])

plot :: Program
plot = program $ do
  ds <- inputDigits
  m <- foldE max 0 ds
  top <- broadcast m
  let column d high =
        [(ink "dot") {dx=145,dy=200+500*d `div` max 1 high,advance=0},
         (ink ('_':show d)) {dx=150,dy=(-115)}]
  body <- zipE column ds top
  label <- mapHost tailNumber m
  pure (besideMany body [label])

stack :: Program
stack = program $ do
  chars <- source "AB"
  let base = (ink "dot"){outgoing=Just (0,160)}
      point 'A' = base
      point _ = base {advance=0,incoming=Just (0,0)}
  draw <$> mapHost point chars

connect :: Program
connect = program $ do
  chars <- source "01"
  let join _ c next =
        let pin@(a,_) = if c=='0' then (480,96) else (560,-64)
         in (glyph c) {incoming=Just (0,0),outgoing=Just pin,advance=if isJust next then a else 600}
  draw <$> local join chars

once :: Program
once = program $ do
  as <- source "A"
  drawPieces <$> rewrite [("AA","A"),("A","10")] as

z80 :: Program
z80 = program $ do
  let hex = "0123456789ABCDEF"
      fixed c str = Column [c] (const str)
      load = Pattern [fixed '3' "LD",fixed 'E' " A,",Column hex (:[]),Column hex (\d -> [d,'H'])]
      halt = Pattern [fixed '7' "HA",fixed '6' "LT"]
  bytes <- source hex
  drawPieces <$> replace [load,halt] bytes

rightSum :: Int -> Program
rightSum k = program $ do
  xs <- source (take k "0123456789") >>= mapHost digitToInt
  pairs <- local (\_ x r -> (x + fromMaybe 0 r) `mod` k) xs
  let add s x = let t = (s+x) `mod` k in (t,t)
  prefix <- scanL add 0 pairs
  draw <$> mapHost drawDigit prefix

rule90 :: Int -> Program
rule90 generations = program $ do
  xs <- inputBits
  let step prev _ = local (\l _ r -> fromMaybe 0 l `xor` fromMaybe 0 r) prev
  ys <- foldM step xs [1..generations]
  draw <$> mapHost drawDigit ys

examples :: [Example]
examples =
  [ Example "decimal" (checks [6,3]) "0021"
  , Example "preview" preview "10110"
  , Example "cascade" (cascade [3,2,2,2,2]) "1011001011010011"
  , Example "huge7" (threshold 12345678) "0012345683"
  , Example "quoted" quoted "1\"999\"4"
  , Example "maxmark" maxmark "319429"
  , Example "sharedShift" sharedShift "1100101011001010"
  , Example "plot" plot "31425"
  , Example "stack" stack "ABBBBABBABABBB"
  , Example "connect" connect "00001101"
  , Example "once" once "AAAAA"
  , Example "z80Span" z80 "3E01763E"
  , Example "sum10" (rightSum 10) "31415926"
  , Example "rule90" (rule90 3) "000010000"
  ]

-- Tiny map programs for the interactive guide. Each uses the public API.
byDigit, byTable, byNumber :: Program
byDigit = program $ do
  ds <- inputDigits
  rs <- mapE (liftHost (\x -> x `mod` 7)) ds
  draw <$> mapHost drawDigit rs

byTable = program $ do
  ds <- inputDigits
  let cert = certifyOn [0..9] (`mod` 7)
  rs <- mapE (tableE cert) ds
  draw <$> mapHost drawDigit rs

byNumber = program $ do
  n <- inputDigits >>= decimal
  r <- mapE (\x -> x `E.mod` 7) n
  result <- mapHost (ink . show) r
  pure (results [result])

catalog :: [Example]
catalog =
  [ Example "digit7" byDigit "987"
  , Example "table7" byTable "987"
  , Example "number7" byNumber "987" ] ++ examples
