-- | Pure TrueType writer. The public boundary is a validated, closed IR.
module OTLab.Font (font, fontWith, Outline, outlineFor, sfntChecksum) where

import Control.Monad (unless)
import Data.Char (isAlphaNum,isAscii,ord)
import Data.List (mapAccumL,sortOn)
import qualified Data.ByteString as B
import qualified Data.Map.Strict as M
import qualified Data.Text as T
import Data.Text.Encoding (encodeUtf16BE)
import Data.Word (Word32)
import OTLab.Font.Binary
import OTLab.Font.Layout
import OTLab.Font.Outlines
import OTLab.Lookup

searchFields :: Int -> Int -> [Int]
searchFields unit n =
  let (power,exponent') = last (takeWhile ((<=n) . fst) (zip (iterate (*2) 1) [0..]))
   in [unit*power,exponent',unit*(n-power)]

charMap :: [(Int,Int)] -> Bytes
charMap entries =
  let n = length entries+1
      codes = map fst entries ++ [0xffff]
      delta = map (\(c,g) -> g-c) entries ++ [1]
      fmt = array16 ([4,16+8*n,0,2*n] ++ searchFields 2 n ++ codes ++ [0]
                        ++ codes ++ delta ++ replicate n 0)
   in array16 [0,2,0,3] <> array32 [20] <> array16 [3,1] <> array32 [20] <> fmt

names :: String -> Block
names family = block ([U 0,U count,U (6+12*count)] ++ concat headers ++ map Raw strings)
  where
    ps = take 63 (filter (\c -> isAscii c && isAlphaNum c) family ++ "-Regular")
    records = [(1,family),(2,"Regular"),(3,"OTLab:"++ps++":1.0"),
               (4,family++" Regular"),(5,"Version 1.000"),(6,ps)]
    strings = [encodeUtf16BE (T.pack val) | (_,val) <- records]
    count = length strings
    offsets = scanl (+) 0 (map B.length strings)
    headers = zipWith3 (\(k,_) s off -> map U [3,1,0x0409,k,B.length s,off]) records strings offsets

font :: String -> IR -> Block
font = fontWith outlineFor

fontWith :: (Maybe String -> Either String Outline) -> String -> IR -> Block
fontWith renderer family ir = do
  validate ir
  unless (not (null family) && length family <= 96) (Left "invalid font family length")
  unless (all ((<65535) . ord) (M.keys (cmap ir)) && M.size (cmap ir) <= 8000)
    (Left "outside format 4 cmap limits")
  let chars = [(ord c, glyphIds ir M.! g) | (c,g) <- M.toAscList (cmap ir)]
      first = minimum (map fst chars)
      final = maximum (map fst chars)
      widths = map width (M.elems (metrics ir))
      n = length widths
      context = maximum (1:[1+2*radius l | l <- lookups ir])
  shapes <- traverse (renderer . outline) (M.elems (metrics ir))
  unless (all legal shapes) (Left "simple contour exceeds coordinate, contour or point bounds")
  let records = map simpleGlyph shapes
      index = scanl (+) 0 (map B.length records)
      (xmin,ymin,xmax,ymax) = bounds (concat shapes)
      minRight = minimum (zipWith (\w sh -> let (_,_,x,_) = bounds sh in w-x) widths shapes)
      bearings = map (\sh -> let (x,_,_,_) = bounds sh in x) shapes
      peak f = maximum (map f shapes)
      headTable = array32 [0x10000,0x10000,0,0x5f0f3cf5] <> array16 [3,1000]
               <> array32 [0,3850070400,0,3850070400]
               <> array16 [xmin,ymin,xmax,ymax,0,8,2,1,0]
      hhea = array32 [0x10000] <> array16
             [820,-200,80,maximum widths,minimum bearings,minRight,xmax,1,0,0,0,0,0,0,0,n]
      hmtx = array16 (concat (zipWith (\w x -> [w,x]) widths bearings))
      maxp = array32 [0x10000] <> array16
             [n,peak (length . concat),peak length,0,0,1,0,0,0,0,0,0,0,0]
      spacing = filter (>0) widths
      avg = min 32767 (sum spacing `div` max 1 (length spacing))
      os2 = array16 [4,avg,400,5,0,650,600,0,75,650,600,0,350,50,300,0]
         <> B.replicate 10 0 <> array32 [1,0,0,0] <> ascii "OTLH"
         <> array16 [0xc0,first,final,820,-200,80,850,220] <> array32 [1,0]
         <> array16 [490,667,0,32,context]
      tables = [("OS/2",os2),("cmap",charMap chars),("glyf",B.concat records),
                ("head",headTable),("hhea",hhea),("hmtx",hmtx),("loca",array32 index),
                ("maxp",maxp),("post",array32 [0x30000,0] <> array16 [-105,58] <> B.replicate 20 0)]
  unless (minRight >= -32768 && minRight <= 32767) (Left "horizontal bearing outside Int16")
  extra <- traverse sequenceA (("name",names family):layoutTables ir)
  pure (pack (sortOn fst (tables++extra)))
  where
    legal sh = length sh < 32768 && length (concat sh) < 65536 &&
      all (\p -> length p >= 3 && all (\(x,y) -> ok x && ok y) p) sh
    ok x = x >= -16383 && x <= 16383

-- The directory checksum of head is taken while checkSumAdjustment is zero.
pack :: [(String,Bytes)] -> Bytes
pack tables =
  let n = length tables
      header = array32 [0x10000] <> array16 (n:searchFields 16 n)
      entry off (tag,b) =
        let row = ascii tag <> array32 [fromIntegral (checksum b),off,B.length b]
         in (off+B.length (pad4 b),(tag,off,row))
      (_,entries) = mapAccumL entry (12+16*n) tables
      whole = B.concat (header : [r | (_,_,r) <- entries] ++ map (pad4 . snd) tables)
      offset = 8 + sum [o | ("head",o,_) <- entries]
      adjustment = 0xB1B0AFBA - checksum whole
   in B.take offset whole <> array32 [fromIntegral adjustment] <> B.drop (offset+4) whole

sfntChecksum :: Bytes -> Word32
sfntChecksum = checksum
