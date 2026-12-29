-- | Domain vocabulary shared across stages. No front-end or backend imports.
module OTLab.Types where

type Check = Either String
type Id = Int
type Point = (Int,Int)
type Digit = Int

data Direction = Forward | Backward deriving (Eq, Ord, Show)

data Ink = Ink
  { symbol :: String, dx :: Int, dy :: Int, advance :: Int
  , incoming :: Maybe Point, outgoing :: Maybe Point
  } deriving (Eq, Ord, Show)

ink :: String -> Ink
ink s = Ink s 0 0 600 Nothing Nothing

glyph :: Char -> Ink
glyph c = ink [c]

drawDigit :: Digit -> Ink
drawDigit = ink . show

tick, cross :: Ink
tick = glyph '✓'
cross = glyph '×'
