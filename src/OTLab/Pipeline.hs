-- | An inspection API. The pure compiler itself never shells out or times.
module OTLab.Pipeline
  ( module OTLab.Compiler, module OTLab.Cover, module OTLab.Cost
  , module OTLab.Lookup, module OTLab.Machine
  , module OTLab.Font, Rep, plain, canonical, variants, Fragment(..), lower, materialize, decode
  , Plan, Stage(..), stages, brief, interpret, tapes
  ) where
import OTLab.Compiler
import OTLab.Cover
import OTLab.Cost
import OTLab.Font
import OTLab.Lookup
import OTLab.Lower (Rep, plain, canonical, variants, Fragment(..), lower, materialize, decode)
import OTLab.Machine
import OTLab.Primitive (Plan,Stage(..),stages,brief,interpret,tapes)
