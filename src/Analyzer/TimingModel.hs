-- | Service assumptions supplied independently to producer and consumer.
-- A request is one blocking instruction-fetch transfer. The optional TDM
-- comparator has its own phase; LR requestor identities are not TDM slots.
module Analyzer.TimingModel
  ( TimingModel(..), defaultTimingModel, clockPeriod, isTDM ) where

import Analyzer.LRService (LRContract, defaultLRContract)

data TimingModel = LRService LRContract | TDMComparator
  deriving (Eq, Show)

defaultTimingModel :: TimingModel
defaultTimingModel = LRService defaultLRContract

-- Common integer shifts preserve LR completion envelopes. Only the optional
-- two-slot comparator restricts shifts to a frame period.
clockPeriod :: TimingModel -> Integer
clockPeriod (LRService _) = 1
clockPeriod TDMComparator = 2

isTDM :: TimingModel -> Bool
isTDM TDMComparator = True
isTDM _ = False
