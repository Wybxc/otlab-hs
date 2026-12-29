-- | Tiny original display alphabet. Output pictures can replace this
-- renderer without changing the lookup interpreter or any source graph.
module OTLab.Font.Outlines (Outline, outlineFor, simpleGlyph, bounds) where

import Data.Bits (testBit)
import Data.Char (digitToInt, toUpper)
import Data.List (mapAccumL)
import qualified Data.ByteString as B
import OTLab.Font.Binary

type Outline = [[(Int,Int)]]

-- Five-bit rows, encoded in base 32. Each horizontal run is one contour.
rows :: Char -> [Int]
rows c = case lookup (toUpper c) designs of
  Just s -> map val s
  Nothing -> []
  where
    val a | a >= 'A' = fromEnum a - fromEnum 'A' + 10
          | otherwise = digitToInt a
    designs =
      zip "0123456789"
        ["EHHHHHE","4C4444E","EH1248V","U11E11U","26AIIV2",
         "VGGU11U","EGGUHHE","V124888","EHHEHHE","EHHF11E"]
      ++ zip "ABCDEFGHIJKLMNOPQRSTUVWXYZ"
        ["EHHVHHH","UHHUHHU","FGGGGGF","UHHHHHU","VGGUGGV","VGGUGGG",
         "FGGJHHF","HHHVHHH","E44444E","72222IC","HIKOKIH","GGGGGGV",
         "HRLLHHH","HPLJHHH","EHHHHHE","UHHUGGG","EHHHLID","UHHUKIH",
         "FGGE11U","V444444","HHHHHHE","HHHHHA4","HHHLLLA","HHA4AHH",
         "HHA4444","V1248GV"]
      ++ zip ".,:;!?+-*/=()[]<>_\"'\\|#%"
        ["0000066","0000668","0660660","0660668","4444404","EH12404","004VE40",
         "000V000","0LAEAL0","112448G","00V0V00","2488842","8422248","E88888E",
         "E22222E","1248421","G84248G","000000V","AA00000","4400000","GG84421",
         "4444444","AAVAAVA","HI2489H"]

box :: Int -> Int -> Int -> Int -> [(Int,Int)]
box x y w h = [(x,y),(x,y+h),(x+w,y+h),(x+w,y)]

outlineFor :: Maybe String -> Either String Outline
outlineFor Nothing = Right []
outlineFor (Just " ") = Right []
outlineFor (Just "dot") = Right [box 25 0 190 110]
outlineFor (Just "✓") = Right [[(32,310),(220,70),(577,554),(482,630),(217,260),(119,386)]]
outlineFor (Just "×") = Right [[(50,150),(118,82),(300,264),(482,82),(550,150),(368,332),
                                 (550,514),(482,582),(300,400),(118,582),(50,514),(232,332)]]
outlineFor (Just code) = case reverse code of
  c:prefix | not (null (rows c)), prefix `elem` ["","!","_","|"] ->
    let pitch = if prefix == "_" then 55 else 96
        x0 = if prefix == "_" then 15 else 60
        runs y i bits
          | i >= 5 = []
          | not (testBit bits (4-i)) = runs y (i+1) bits
          | otherwise = let n = length (takeWhile (testBit bits) [4-i,3-i..0])
                         in box (x0 + pitch*i) (pitch*(6-y)) (pitch*n-5) (pitch-5)
                             : runs y (i+n) bits
        accent = case prefix of
          "!" -> [box 45 (-110) 510 64]
          "|" -> [box 0 36 35 576]
          _ -> []
     in Right (accent ++ concat (zipWith (\y -> runs y 0) [0..] (rows c)))
  _ -> Left ("no outline for " ++ show code ++ " (supply a custom renderer)")

bounds :: Outline -> (Int,Int,Int,Int)
bounds [] = (0,0,0,0)
bounds shape = let (xs,ys) = unzip (concat shape) in (minimum xs, minimum ys, maximum xs, maximum ys)

-- Simple, unhinted TrueType contours. On-curve flags, signed long deltas.
simpleGlyph :: Outline -> Bytes
simpleGlyph [] = B.empty
simpleGlyph contours =
  let (a,b,c,d) = bounds contours
      ends = drop 1 (scanl (+) (-1) (map length contours))
      points = concat contours
      deltas = snd (mapAccumL (\p x -> (x,x-p)) 0 (map fst points))
      yDeltas = snd (mapAccumL (\p y -> (y,y-p)) 0 (map snd points))
   in pad4 (array16 ([length contours,a,b,c,d] ++ ends ++ [0])
         <> B.replicate (length points) 1 <> array16 (deltas ++ yDeltas))
