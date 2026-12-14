{-# LANGUAGE CPP #-}
-- | Generic cohort postings, due queries over indexed cohort nets, and FIFO allocation.
-- This ledger layer builds on ExchangeAlgebra postings; family-specific cohort modules
-- specialize its key and note types and read the nets through the ledger's index readouts.
-- Read 'CohortJournal', 'open', and 'close' first, then the due queries and 'fifoSplit'.
module ExchangeAlgebra.Simulation.Cohort
  ( -- * Cohort journals and postings
    CohortJournal
  , open
  , close
    -- * Due queries
  , outstandingBy
  , restrictKeys
  , dueTotal
    -- * FIFO allocation
  , fifoSplit
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import qualified ExchangeAlgebra.Algebra as EA
import ExchangeAlgebra.Algebra.Base (HasElementKeys, BaseClass, HatBase((:<)))
import ExchangeAlgebra.Journal (Journal, Note)
import qualified ExchangeAlgebra.Journal as EJ
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , PostedError
                                       , Posting
                                       , entry
                                       , posted)

------------------------------------------------------------------
-- * Cohort journals and postings
------------------------------------------------------------------

-- | A debit-credit cohort journal parameterized by note, stored value, and cohort key.
type CohortJournal n v k = Journal n v (HatBase k)

-- | Opens a cohort balance with a checked @Not@ posting.
--
-- Law target: the balance of equal open and close postings. Preconditions: @value@ is strictly
-- positive and passes 'posted'. After the caller posts the two results under notes, the indexed
-- net of @key@ is exactly zero and the key stays in its component. Observation: the component's
-- net map, including its represented zero entry. Numeric tolerance: exact, since
-- @value - value == 0@. Applicable instances: every valid value and ordered key.
open
  :: (BaseClass k, HasElementKeys k)
  => k
  -> Double
  -> Either PostedError (Posting Double (HatBase k))
open key value = fmap (\amount -> entry NotSide amount key) (posted value)

-- | Closes part or all of a cohort balance with a checked @Hat@ posting.
close
  :: (BaseClass k, HasElementKeys k)
  => k
  -> Double
  -> Either PostedError (Posting Double (HatBase k))
close key value = fmap (\amount -> entry HatSide amount key) (posted value)

------------------------------------------------------------------
-- * Due queries
------------------------------------------------------------------

-- | Groups the positive nets of matching cohorts by their due coordinate, adding the cohorts of
-- one coordinate in the given order. The caller passes indexed nets in ascending key order.
outstandingBy :: Ord t => (k -> Bool) -> (k -> t) -> [(k, Double)] -> Map t Double
outstandingBy matches dueOfKey cohorts = foldl' add Map.empty
  [ (dueOfKey key, amount)
  | (key, amount) <- cohorts
  , matches key
  , amount > 0 ]
  where
    add grouped (due, amount) = Map.insertWith (flip (+)) due amount grouped

-- | Retains journal entries whose cohort keys match, for exact calculations over a materialized
-- journal. Stage readouts use the index readouts instead.
restrictKeys
  :: (Note n, EA.HatVal v, BaseClass k, HasElementKeys k)
  => (k -> Bool)
  -> CohortJournal n v k
  -> CohortJournal n v k
restrictKeys matches = EJ.map (EA.filter selected)
  where
    selected (_ EA.:@ (_ :< key)) = matches key
    selected _                    = False

-- | Adds the values due no later than the cutoff in ascending due order.
dueTotal :: Ord t => t -> Map t Double -> Double
dueTotal cutoff = foldl' (+) 0 . Map.elems . Map.filterWithKey (\due _ -> due <= cutoff)

------------------------------------------------------------------
-- * FIFO allocation
------------------------------------------------------------------

-- | Allocates a requested value across due cohorts from the earliest coordinate onward. Each
-- cohort receives no more than its available value, so an allocation read from a cohort's
-- non-negative indexed net leaves that net non-negative after the closing entry.
--
-- Law target: 'fifoSplit' on @Map t Double@. Preconditions: the request and cohort values are
-- non-negative integers and both the request and due-value sum are at most @2^53@. Relation: each
-- result lies between zero and its input cohort, and the result sum is the lesser of the request
-- and total due availability. Observation: compare the complete returned map and its exact sum.
-- Numeric tolerance: exact equality under the stated exactly representable integer domain.
-- Applicable instances: every ordered due-coordinate type @t@.
fifoSplit :: Ord t => t -> Double -> Map t Double -> Map t Double
fifoSplit cutoff requested cohorts = Map.fromAscList (go requested dueCohorts)
  where
    -- Only cohorts due by the current cutoff participate in FIFO fulfilment.
    dueCohorts = filter ((<= cutoff) . fst) (Map.toAscList cohorts)
    go _ [] = []
    go remaining ((due, available):rest)
      | remaining <= 0 = (due, 0) : go 0 rest
      | otherwise =
          -- Fulfil no more than both the remaining request and this cohort's balance.
          let fulfilled = min remaining available
          in (due, fulfilled) : go (remaining - fulfilled) rest
