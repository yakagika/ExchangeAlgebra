{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | The exogenous final demand of a fixed-price input-output economy: a base level per
-- final-demand sector and good, plus signed per-term additions (Definition 6.1.4). The schedule
-- names its final-demand sectors; a model passes the same set to
-- 'ExchangeAlgebra.Simulation.Template.Trade.Roles.mkRoles', so the final users are declared once.
--
-- 'checkFinalDemand' checks what the schedule alone determines (identifiers, membership of every
-- key in the declared set, base levels, and the sum of each addition with its base), and
-- 'checkDemandTerms' checks the addition terms against a run. Both return the first failure in
-- ascending key order. Neither requires a final-demand sector: a model without final users passes
-- the empty set, and a model that needs one checks that itself. Whether a demanded good is
-- produced, or a final user is not a producer, is checked against the roles and the product map by
-- the model, not here. 'finalDemandAt' evaluates the schedule at one term with one checked
-- rounding.
--
-- Layer: template (fixed-price input-output). It uses the axes and the core's
-- signed quantities and run settings. A model's @setup@ checks its demand with it, its @checkRun@
-- checks the terms, and a stage evaluates the schedule.
--
-- Reading order: t'FinalDemand', 'DemandError', 'checkFinalDemand', 'checkDemandTerms', then
-- 'finalDemandAt'.
module ExchangeAlgebra.Simulation.Template.Trade.Demand
  ( -- * The schedule
    FinalDemand(..)
    -- * Checks
  , DemandError(..)
  , checkFinalDemand
  , checkDemandTerms
    -- * Evaluation
  , finalDemandAt
  ) where

import Control.Monad (when, unless)
import Data.Bifunctor (first)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import GHC.Generics (Generic)

import ExchangeAlgebra.Simulation.Eval (Run(..))
import ExchangeAlgebra.Simulation.Types ( NumericError
                      , addSignedQuantity)

import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , Quantity
                                , SectorId
                                , finiteNonNegative
                                , isNegativeGood
                                , isNegativeSector)

------------------------------------------------------------------
-- * The schedule
------------------------------------------------------------------

-- | Exogenous final demand: a base level per final-demand sector and good, plus a finite list
-- of signed per-term additions (Definition 6.1.4). A pulse is one addition; a step is one
-- addition for every term from its start. The constructor is public: 'checkFinalDemand' is the
-- check, not a smart constructor, so a model builds the value and checks it in its @setup@.
data FinalDemand t = FinalDemand
  { fdBase      :: !(Map (SectorId, Good) Quantity)     -- ^ Base level of each sector and good.
  , fdSectors   :: !(Set SectorId)                      -- ^ Final-demand sectors F (may be empty).
  , fdAdditions :: !(Map (SectorId, Good, t) Double) -- ^ Signed addition in one term.
  }
  deriving stock (Eq, Show, Generic)

------------------------------------------------------------------
-- * Checks
------------------------------------------------------------------

-- | Why a final-demand schedule was rejected. Every failure is an input rejection, returned by the
-- model's @setup@ ('checkFinalDemand') or @checkRun@ ('checkDemandTerms'). A model with its own
-- error type maps each constructor to its own.
data DemandError t
  = NegativeDemandSector SectorId
    -- ^ A declared sector or a key's sector has a negative identifier (an ExchangeAlgebra
    -- wildcard).
  | NegativeDemandGood Good
    -- ^ A key's good has a negative identifier (an ExchangeAlgebra wildcard).
  | DemandSectorOutsideSet SectorId
    -- ^ A base or addition key names a sector outside the declared set.
  | InvalidDemandLevel SectorId Good Quantity
    -- ^ A base level is negative or not finite.
  | DemandAdditionNumeric SectorId Good t NumericError
    -- ^ An addition and its base do not sum to a non-negative quantity inside the numeric domain.
  | DemandAdditionOutsideRun t
    -- ^ An addition's term lies outside the run's inclusive range.
  deriving stock (Eq, Show)

-- | Checks what the schedule alone determines, returning the first failure (Definition 6.1.4):
--
-- 1. every declared sector, in ascending order, is not negative ('NegativeDemandSector');
-- 2. every base key, in ascending key order: its sector is not negative, its good is not negative
--    ('NegativeDemandGood'), its sector is declared ('DemandSectorOutsideSet'), then its level is
--    finite and not negative ('InvalidDemandLevel');
-- 3. every addition, in ascending key order: the same three key checks, then the exact sum with the
--    key's base (0 when absent) rounds once to a non-negative quantity ('DemandAdditionNumeric').
--
-- An empty set of declared sectors is accepted; so are zero levels, which still name their keys.
-- Pure and total. Does not read the terms of the run ('checkDemandTerms').
checkFinalDemand :: forall t. FinalDemand t -> Either (DemandError t) ()
checkFinalDemand demand = do
  mapM_ checkSector (Set.toAscList (fdSectors demand))
  mapM_ checkBase (Map.toAscList (fdBase demand))
  mapM_ checkAddition (Map.toAscList (fdAdditions demand))
  where
    -- Reject negative sector identifiers before checking schedule membership.
    checkSector :: SectorId -> Either (DemandError t) ()
    checkSector sector = when (isNegativeSector sector)
                       $ Left
                       $ NegativeDemandSector sector

    -- The key checks precede the numeric check of both kinds of schedule entry.
    checkKey :: SectorId -> Good -> Either (DemandError t) ()
    checkKey sector good = do
      checkSector sector

      when (isNegativeGood good)
        $ Left
        $ NegativeDemandGood good

      unless (sector `Set.member` fdSectors demand)
        $ Left
        $ DemandSectorOutsideSet sector

    -- Base levels must be finite and nonnegative, including explicitly named zero levels.
    checkBase :: ((SectorId, Good), Quantity) -> Either (DemandError t) ()
    checkBase ((sector, good), value) = do
      checkKey sector good

      unless (finiteNonNegative value)
        $ Left
        $ InvalidDemandLevel sector good value

    -- A signed addition is checked after one exact addition to its base, absent bases being zero.
    checkAddition :: ((SectorId, Good, t), Double) -> Either (DemandError t) ()
    checkAddition ((sector, good, term), value) = do
      checkKey sector good

      let -- The absent base is zero; add the signed change once with checked rounding.
          base :: Quantity
          base = Map.findWithDefault 0 (sector, good) (fdBase demand)

          total :: Either NumericError Quantity
          total = addSignedQuantity base value

      () <$ first (DemandAdditionNumeric sector good term) total

-- | Rejects the first addition, in ascending key order, whose term lies outside the run's
-- inclusive range (Definition 6.1.4). Run-dependent, so a model calls it from @checkRun@ before
-- the first term. Pure and total.
checkDemandTerms :: forall t. Ord t => Run t -> FinalDemand t -> Either (DemandError t) ()
checkDemandTerms run demand = mapM_ check (Map.keys (fdAdditions demand))
  where
    (firstTerm, lastTerm) = runTerms run

    -- Traverse keys in ascending order and keep both run boundaries inclusive.
    check :: (SectorId, Good, t) -> Either (DemandError t) ()
    check (_, _, term)
      | term < firstTerm || term > lastTerm = Left (DemandAdditionOutsideRun term)
      | otherwise                           = Right ()

------------------------------------------------------------------
-- * Evaluation
------------------------------------------------------------------

-- | Evaluates Q_{f,i}(t) on the union of base keys and additions at this term.
-- Rational addition precedes the single checked rounding (Definition 6.1.4).
finalDemandAt :: Eq t
              => FinalDemand t
              -> t
              -> Either NumericError (Map (SectorId, Good) Quantity)
finalDemandAt demand term = traverse quantity (Map.fromSet id keys)
  where
    -- Delta at t only; discard the term axis after selecting the current additions.
    additions :: Map (SectorId, Good) Double
    additions = Map.fromList
      [ ((sector, good), value)
      | ((sector, good, at), value) <- Map.toAscList (fdAdditions demand), at == term ]

    -- Evaluate every pair with a base or a current addition; only membership matters here.
    keys :: Set (SectorId, Good)
    keys = Map.keysSet (fdBase demand) `Set.union` Map.keysSet additions

    quantity :: (SectorId, Good) -> Either NumericError Quantity
    quantity key = addSignedQuantity (Map.findWithDefault 0 key (fdBase demand))
                                  (Map.findWithDefault 0 key additions)
