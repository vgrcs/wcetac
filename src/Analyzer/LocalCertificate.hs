-- | Full, contextual annotations for the collecting fixed point. Indices are
-- dense; coverage references are witnesses for domain inclusion, not trusted
-- control-flow edges. The checker reconstructs outgoing obligations itself.
module Analyzer.LocalCertificate where

import Data.Array (Array)
import Analyzer.Certificate (Node)
import Analyzer.Label (Label)
import Analyzer.CountCertificate (CountWitness)
import Analyzer.FlowCertificate (FlowLayout)

data LocalAnnotation b = LocalAnnotation
  { annotationLocation :: Int
  , annotationLabel :: Label
  , annotationState :: Node b
  }

data LocalArc = LocalArc
  { arcTarget :: Int
  , arcCounter :: Maybe Int
  , arcCharge :: Integer
  } deriving (Eq, Show)

-- Architectural/timing closure is independently meaningful when no traversal
-- bound has been supplied. This component can be produced and checked without
-- count inference or optimization; it does not itself assert a finite WCET.
data InvariantEvidence b = InvariantEvidence
  { invariantEntry :: Int
  , invariantAnnotations :: Array Int (LocalAnnotation b)
  , invariantCoverage :: Array Int [Maybe LocalArc]
  , invariantCountEdges :: Array Int (Integer, Integer)
  }

-- Each slot corresponds to one outgoing obligation in the independently
-- reconstructed structured control graph. Nothing asserts infeasibility and
-- must be established by the local transformer.
data LocalCertificate b = LocalCertificate
  { localEntry :: Int
  , localAnnotations :: Array Int (LocalAnnotation b)
  , localCoverage :: Array Int [Maybe LocalArc]
  , localCountEdges :: Array Int (Integer, Integer)
  , localCounts :: CountWitness
  , localFlowLayout :: FlowLayout
  }

invariantEvidence :: LocalCertificate b -> InvariantEvidence b
invariantEvidence certificate = InvariantEvidence (localEntry certificate)
  (localAnnotations certificate) (localCoverage certificate) (localCountEdges certificate)

data LocalCheckStats = LocalCheckStats
  { checkedAnnotations :: Int
  , checkedObligations :: Int
  , checkedTransfers :: Int
  , checkedCounterInequalities :: Integer
  , checkedLPEntries :: Int
  } deriving (Eq, Show)
