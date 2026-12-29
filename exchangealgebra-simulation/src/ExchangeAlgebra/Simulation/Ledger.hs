{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

-- | Journal entry inspection and retention configuration for the generic ledger layer.
-- The evaluator uses LedgerPolicy with its indexed carryover. This package's test suite
-- checks exact and valued balances and retention. The public library contains
-- no test-only aggregation.
module ExchangeAlgebra.Simulation.Ledger (entries, LedgerPolicy(..)) where

import Data.Binary (Binary)
import Data.Foldable (foldMap')
import GHC.Generics (Generic)
import ExchangeAlgebra.Algebra ( Alg((:@))
                               , Hat(..)
                               , HatVal
                               , toList)
import ExchangeAlgebra.Algebra.Base ( BasePart
                                    , HatBaseClass
                                    , base
                                    , hat)
import ExchangeAlgebra.Journal (Journal, Note, toMap)
import ExchangeAlgebra.Simulation.Types.Foundation (WindowLength)

-- | Returns every nonzero journal entry as its hat, unwrapped base, and stored value.
entries :: (Note n, HatVal v, HatBaseClass b) => Journal n v b -> [(Hat, BasePart b, v)]
entries journal =
  [ (entryHat, entryBase, value)
  | alg <- foldMap' pure (toMap journal)
  , value :@ hatBase <- toList alg
  , let entryHat = hat hatBase
  , let entryBase = base hatBase ]

-- | Chooses full journal retention or bounded history plus exact carryover.
data LedgerPolicy
  = KeepAll                       -- ^ Retain every historical journal entry.
  | -- | Replace expired history with an exact balance carryover.
    --
    -- Definition: [Shorter journals]
    -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#shorter-journals)
    CarryoverAfter WindowLength
  | -- | Carries over, keeping the last @window@ terms, only at the boundary after every
    -- @interval@-th term of the run counted from its first term; every other
    -- boundary leaves both ledgers unchanged. @CarryoverEvery interval window@: the interval
    -- comes first. @CarryoverEvery k w@ with @k = 1@ gives the ledgers of @CarryoverAfter w@.
    -- When the run length is not a multiple of the interval, the ledgers after the final
    -- boundary are not carried over.
    --
    -- Laws L1-L4.
    -- Target: both accounting and contract ledgers under CarryoverEvery k w, k,w > 0.
    -- Assumptions: both finite runs succeed; decisions, orders, derivations, record and common
    -- updates read only nets, current flows and nonzero components, never sides or journals.
    -- Observation and relations (same model, seed, run and execution strategy):
    --
    -- * L1: compared with CarryoverAfter w, all observation points have identical net, current
    --   flow, record and common-value bits; component/query results agree after removing zero
    --   bases. Journal entries, side totals and presence of zero bases may differ.
    -- * L2: for k=1, both ledgers have identical Binary encodings at every observation point.
    -- * L3: after run term i (zero-based), (i+1) mod k /= 0 leaves both ledgers unchanged from
    --   TermEnd to NextBoundary. When (i+1) mod k = 0, the boundary equals carryBefore for accounts
    --   and carryBeforeClosing for contracts, with cutoff=current term minus (w-1) and
    --   carryoverNote at that cutoff. Compare whole Binary encodings, including decimal postings,
    --   retained window entries and closed contract removal. The initial boundary is unchanged.
    -- * L4: compared with KeepAll, exact balance maps agree at every NextBoundary only for
    --   integer postings whose sum of absolute values over the original posting stream is below
    --   2^53. This is not an exact-balance promise for arbitrary Double postings.
    --
    -- Numeric tolerance: zero (bits/encodings for L1-L3, exact normalized balance maps for L4).
    -- Instances: successful net-only models with both ledgers; tests cover Sequential and
    -- ParChunk 2, integer and decimal fixtures, k in {1,2,3,5}, w in {1,2}, and k=21,w=1.
    --
    -- Definition: [Shorter journals]
    -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#shorter-journals)
    CarryoverEvery WindowLength WindowLength
  deriving (Eq, Show, Generic, Binary)
