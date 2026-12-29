-- | Public embedded language. References, terms, state and GADT constructors
-- are intentionally abstract. Use OTLab.Pipeline for compiler inspection.
module OTLab
  ( Build, Program, Expr, Shape(..), Seq, Val, Subseq, Pieces, Scene, Term
  , Value, Aligned, Stream, Finite(..), Residue, residue, Digit, Natural, Ink(..), Point
  , Certificate, certify, certifyOn, casesOf, tableE
  , Pattern(..), Column(..), ink, glyph, tick, cross, drawDigit
  , program, source, inputDigits, inputBits, mapE, modE, atLeastE, liftHost
  , mapHost, zipE, select, filterE, scanL, scanR, local, shift
  , foldE, reduceE, decimal, modulo, moduloN, atLeast, broadcast
  , rewrite, replace, draw, drawSelected, drawPieces, beside, besideMany, results
  , Options(..), Objective(..), Budget(..), Limits(..), defaults, unlimited
  , Compilation(..), Candidate(..), compile, compileWith, Linker, explain, verify, observe
  , writeFont
  ) where

import qualified Data.ByteString as B
import Numeric.Natural (Natural)
import OTLab.Compiler
import OTLab.Cost
import OTLab.Language
import OTLab.Types
import OTLab.Reference (observe)
import OTLab.Table (Limits(..))

writeFont :: FilePath -> Compilation -> IO ()
writeFont file = B.writeFile file . fontBytes . selected
