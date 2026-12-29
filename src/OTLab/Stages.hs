{-# LANGUAGE RankNTypes #-}
-- | Inspect and run each layer independently. The graph token stays scoped to
-- the callback. Graphs and node references cannot be forged using this API.
module OTLab.Stages
  ( TypedGraph, withGraph, graphLines, reference, Result
  , Alternative(..), alternatives, Policy(..), plan, Limits(..)
  , Plan, stages, inputMap, atInput, artwork, Stage(..), Primitive(..)
  , Edit(..), Attachment(..), Machine, Preview(..), direction, look, alphabet
  , rows, Direction(..), Label, Tape, brief, tapes, interpret
  ) where

import OTLab.Graph (checkedGraph, graphLines)
import OTLab.Language (Program(..), TypedGraph)
import OTLab.Optimize (Alternative(..), alternatives)
import OTLab.Plan (plan)
import OTLab.Primitive
import OTLab.Reference (Result, reference)
import OTLab.Schedule (Policy(..))
import OTLab.Table (Limits(..))
import OTLab.Types (Check, Direction(..))

withGraph :: Program -> (forall s. TypedGraph s -> Check a) -> Check a
withGraph (Program raw) k = checkedGraph raw >>= k
