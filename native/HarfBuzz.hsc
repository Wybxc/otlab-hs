{-# LANGUAGE ForeignFunctionInterface #-}
-- | Optional real engine adapter. Record offsets are read from the installed
-- headers, never guessed. No HarfBuzz dependency in the library or writer.
module HarfBuzz (Engine, withFont, shape, check, timeBatch, version) where

#include <hb.h>
#include <hb-ot.h>

import Control.Exception (bracket)
import Control.Monad (forM, forM_, unless)
import qualified Data.ByteString as B
import qualified Data.ByteString.Char8 as Char8
import qualified Data.Map.Strict as M
import Foreign
import Foreign.C
import GHC.Clock (getMonotonicTimeNSec)
import OTLab.Pipeline

type Handle = Ptr ()
data Engine = Engine Handle (Ptr ())

foreign import ccall unsafe "hb_version_string" versionString :: IO CString
foreign import ccall unsafe "hb_blob_create" createBlob :: CString -> CUInt -> CInt -> Ptr () -> FunPtr (Ptr () -> IO ()) -> IO Handle
foreign import ccall unsafe "hb_blob_destroy" freeBlob :: Handle -> IO ()
foreign import ccall unsafe "hb_face_create" makeFace :: Handle -> CUInt -> IO Handle
foreign import ccall unsafe "hb_face_destroy" freeFace :: Handle -> IO ()
foreign import ccall unsafe "hb_font_create" makeFont :: Handle -> IO Handle
foreign import ccall unsafe "hb_ot_font_set_funcs" setOT :: Handle -> IO ()
foreign import ccall unsafe "hb_font_destroy" freeFont :: Handle -> IO ()
foreign import ccall unsafe "hb_buffer_create" makeBuffer :: IO Handle
foreign import ccall unsafe "hb_buffer_destroy" freeBuffer :: Handle -> IO ()
foreign import ccall unsafe "hb_buffer_add_utf8" addText :: Handle -> CString -> CInt -> CUInt -> CInt -> IO ()
foreign import ccall unsafe "hb_buffer_set_direction" setDir :: Handle -> CInt -> IO ()
foreign import ccall unsafe "hb_buffer_set_script" setScript :: Handle -> CUInt -> IO ()
foreign import ccall unsafe "hb_language_from_string" language :: CString -> CInt -> IO Handle
foreign import ccall unsafe "hb_buffer_set_language" setLang :: Handle -> Handle -> IO ()
foreign import ccall unsafe "hb_feature_from_string" featureFrom :: CString -> CInt -> Ptr () -> IO CInt
foreign import ccall unsafe "hb_shape" shapeBuffer :: Handle -> Handle -> Ptr () -> CUInt -> IO ()
foreign import ccall unsafe "hb_buffer_get_glyph_infos" infos :: Handle -> Ptr CUInt -> IO (Ptr ())
foreign import ccall unsafe "hb_buffer_get_glyph_positions" positions :: Handle -> Ptr CUInt -> IO (Ptr ())

version :: IO String
version = versionString >>= peekCString

withFont :: B.ByteString -> (Engine -> IO a) -> IO a
withFont bytes use = B.useAsCStringLen bytes $ \(p,n) ->
  bracket (createBlob p (fromIntegral n) #{const HB_MEMORY_MODE_READONLY} nullPtr nullFunPtr) freeBlob $ \blob ->
  bracket (makeFace blob 0) freeFace $ \face ->
  bracket (makeFont face) freeFont $ \fontPtr ->
  allocaBytes (4 * #{size hb_feature_t}) $ \features -> do
    setOT fontPtr
    forM_ (zip [0..] ["calt","kern","mark","mkmk"]) $ \(i,key) ->
      withCString key $ \s -> do
        ok <- featureFrom s (-1) (features `plusPtr` (i * #{size hb_feature_t}))
        unless (ok/=0) (fail "invalid layout feature")
    use (Engine fontPtr features)

withBuffer :: String -> (Handle -> IO a) -> IO a
withBuffer text use = bracket makeBuffer freeBuffer $ \buf -> do
  Char8.useAsCStringLen (Char8.pack text) $ \(s,n) -> addText buf s (fromIntegral n) 0 (fromIntegral n)
  setDir buf #{const HB_DIRECTION_LTR}
  setScript buf #{const HB_SCRIPT_LATIN}
  withCString "en" (\s -> language s (-1) >>= setLang buf)
  use buf

-- gid, cluster, dx, dy, x advance, y advance
type Record = (Int,Int,Int,Int,Int,Int)

shape :: Engine -> String -> IO [Record]
shape (Engine f features) text = withBuffer text $ \buf -> do
  shapeBuffer f buf features 4
  alloca $ \count -> do
    is <- infos buf count
    ps <- positions buf count
    n <- peek count
    forM [0..fromIntegral n-1] $ \i -> do
      let a = is `plusPtr` (i * #{size hb_glyph_info_t})
          b = ps `plusPtr` (i * #{size hb_glyph_position_t})
          unsigned off = fromIntegral <$> (peekByteOff a off :: IO Word32)
          signed off = fromIntegral <$> (peekByteOff b off :: IO Int32)
      (,,,,,) <$> unsigned #{offset hb_glyph_info_t,codepoint}
              <*> unsigned #{offset hb_glyph_info_t,cluster}
              <*> signed #{offset hb_glyph_position_t,x_offset}
              <*> signed #{offset hb_glyph_position_t,y_offset}
              <*> signed #{offset hb_glyph_position_t,x_advance}
              <*> signed #{offset hb_glyph_position_t,y_advance}

check :: Engine -> IR -> String -> IO ()
check engine ir t = do
  cells <- either fail pure (runIR ir t)
  let ids = glyphIds ir
      expected = [(ids M.! tag c,owner c,xPos c,yPos c,adv c,0) | c <- cells]
  actual <- shape engine t
  unless (expected == actual) (fail ("HarfBuzz mismatch on " ++ show t ++ "\nIR: "
                            ++ show expected ++ "\nHB: " ++ show actual))

-- Build independent input buffers before starting the timer. Never time
-- loading, process startup, result decoding or shaping an already shaped buffer.
timeBatch :: Engine -> String -> IO Double
timeBatch (Engine f features) t = prepare count []
  where
    count = max 3 (min 64 (4096 `div` max 1 (length t)))
    prepare 0 buffers = do
      startTime <- getMonotonicTimeNSec
      forM_ buffers $ \buf -> shapeBuffer f buf features 4
      stopTime <- getMonotonicTimeNSec
      pure (fromIntegral (stopTime - startTime) / (1000 * fromIntegral count))
    prepare n buffers = withBuffer t $ \buf -> prepare (n-1) (buf:buffers)
