-- | Small checked big-endian blocks for OpenType tables. A pointer refers
-- to the start of its enclosing block. The child body is appended exactly once.
module OTLab.Font.Binary where

import qualified Data.ByteString as B
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Builder as W
import qualified Data.ByteString.Char8 as C
import Data.Bits (shiftL, (.|.))
import Data.Word (Word32)
import Control.Monad (unless)

type Bytes = B.ByteString
type Block = Either String Bytes

bytes :: W.Builder -> Bytes
bytes = BL.toStrict . W.toLazyByteString

w16 :: Int -> W.Builder
w16 = W.word16BE . fromIntegral

w32 :: Int -> W.Builder
w32 = W.word32BE . fromIntegral

array16 :: [Int] -> Bytes
array16 = bytes . foldMap w16

array32 :: [Int] -> Bytes
array32 = bytes . foldMap w32

ascii :: String -> Bytes
ascii = C.pack

data Field = U Int | Signed Int | Link Block | Raw Bytes

block :: [Field] -> Block
block fields = do
  let size (Raw x) = B.length x
      size _ = 2
      emit (Raw b) = pure (W.byteString b, B.empty)
      emit (U v) = do
        unless (v >= 0 && v <= 65535) (Left ("OpenType UInt16 overflow: " ++ show v))
        pure (w16 v, B.empty)
      emit (Signed v) = do
        unless (v >= -32768 && v <= 32767) (Left ("OpenType Int16 overflow: " ++ show v))
        pure (w16 v, B.empty)
      emit (Link x) = do
        child <- x
        pure (mempty,child)
      go _ [] = pure (mempty,mempty)
      go offset (f:fs) = do
        (v,child) <- emit f
        field <- case f of
          Link{} -> do
            unless (offset <= 65535) (Left "OpenType offset exceeds 16 bits; use a smaller cover")
            pure (w16 offset)
          _ -> pure v
        (rest,extras) <- go (offset + B.length child) fs
        pure (field <> rest,W.byteString child <> extras)
  (fixed,tailData) <- go (sum (map size fields)) fields
  pure (bytes (fixed <> tailData))

offsetArray :: [Block] -> [Field]
offsetArray xs = U (length xs) : map Link xs

pad4 :: Bytes -> Bytes
pad4 b = b <> B.replicate ((-B.length b) `mod` 4) 0

wordAt :: Bytes -> Int -> Word32
wordAt bytes' i = foldl (\acc j -> (acc `shiftL` 8) .|. fromIntegral (B.index bytes' j)) 0 [i..i+3]

checksum :: Bytes -> Word32
checksum input = let b = pad4 input in sum [wordAt b i | i <- [0,4..B.length b - 4]]
