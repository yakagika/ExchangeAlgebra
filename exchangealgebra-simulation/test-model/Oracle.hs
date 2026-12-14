{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeFamilies #-}

-- | Independent test-side Rational balance oracle and journal retention helpers.
-- The bodies preserve the former library checks; only conversion signatures fix Double.
-- Tests compare the runtime indexes with these exact aggregations, without sharing EA Exact.
-- Read the projection helpers, retention, and balance checks in that order.
module Oracle ( -- * Journal projection and aggregation
                balanceMap
              , balanceEq
              , asOf
              , termOnly
              , flowOf
                -- * Retention
              , carryover
              , applyLedgerPolicy
                -- * Balance checks
              , balancedExact
              , balancedNearly
              , valuedSides
              , valuedBalanced) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import ExchangeAlgebra.Algebra ( Hat(..)
                               , HatVal
                               , Redundant(norm)
                               , (.@))
import ExchangeAlgebra.Accounting.Exchange (Exchange(..))
import ExchangeAlgebra.Algebra.Base ( BasePart
                                    , CountUnit(..)
                                    , HatBase((:<))
                                    , HatBaseClass
                                    , merge )
import ExchangeAlgebra.Accounting.Account (AccountTitles(..), Side(..))
import ExchangeAlgebra.Accounting.Exchange (whichSide)
import ExchangeAlgebra.Journal ( Journal
                               , Note(..)
                               , filterWithNote
                               , projWithNote
                               , sigmaM
                               , (.|))
import ExchangeAlgebra.Journal.Core (HasNotePeriod(..))

import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..), entries)
import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes

------------------------------------------------------------------
-- * Journal projection and aggregation
------------------------------------------------------------------

-- | Aggregates debit-credit entries exactly into Rational balances by unwrapped base
-- (Definition 3.3).
balanceMap :: (Note n, HatBaseClass b, Ord (BasePart b)) => Journal n Double b
           -> Either NumericError (Map (BasePart b) Rational)
balanceMap journal = foldl' addEntry (Right Map.empty) (entries journal)
  where
    addEntry acc (entryHat, entryBase, value) = do
      current <- acc

      -- Convert each stored value before applying its debit-credit sign in Rational.
      exact <- toSigned value
      signed <- case entryHat of
        Not    -> Right exact
        Hat    -> Right (negate exact)
        HatNot -> Left InvalidHat
      pure $ Map.insertWith (+)
                           entryBase
                           signed
                           current

-- | Compares two journals by exact normalized Rational balances (Law 3.3).
balanceEq :: (Note n, HatBaseClass b, Ord (BasePart b)) => Journal n Double b
          -> Journal n Double b
          -> Either NumericError Bool
balanceEq left right = (==) <$> normalized left <*> normalized right
  where normalized = fmap (Map.filter (/= 0)) . balanceMap

-- | Retains journal entries whose note term is no later than the requested absolute term
-- (Definition 3.1).
asOf :: (HasNotePeriod n, HatVal v, HatBaseClass b) => PeriodOf n -> Journal n v b -> Journal n v b
asOf t = filterWithNote (\note _ -> periodOf note <= t)

-- | Retains journal entries whose note term equals the requested absolute term (Definition 3.1).
termOnly :: (HasNotePeriod n, HatVal v, HatBaseClass b)
         => PeriodOf n
         -> Journal n v b
         -> Journal n v b
termOnly t = filterWithNote (\note _ -> periodOf note == t)

-- | Selects entries exactly matching one complete note (Definition 3.1).
-- A plank query keeps exact-match behavior because EA's 'projWithNote' treats plank as a wildcard.
-- For the open-economy note, the plank @(Init, Term minBound)@ cannot be constructed through
-- 'mkTerm', whose domain is bounded by @abs n <= 2^40@.
flowOf :: (Note n, HatVal v, HatBaseClass b) => n -> Journal n v b -> Journal n v b
flowOf target
  | isPlank target = filterWithNote (\note _ -> note == target)
  | otherwise      = projWithNote [target]

------------------------------------------------------------------
-- * Retention
------------------------------------------------------------------

-- | Applies retention after a term, preserving older balances as carryover entries.
-- The Int counts completed terms from the run's start, independently of its absolute term
-- (Definition 3.2).
applyLedgerPolicy ::
  ( TermNote n
  , TimeAxis (PeriodOf n)
  , HatBaseClass b
  , Ord (BasePart b)
  ) => LedgerPolicy
  -> Int
  -> PeriodOf n
  -> Journal n Double b
  -> Either NumericError (Journal n Double b)
applyLedgerPolicy KeepAll _ _ journal = Right journal
applyLedgerPolicy (CarryoverEvery interval window) completed term journal
  | completed `mod` unWindowLength interval == 0 =
      applyLedgerPolicy (CarryoverAfter window)
                        completed
                        term
                        journal
  | otherwise = Right journal
applyLedgerPolicy (CarryoverAfter length') _ term journal = carryover cutOff journal
  where
    -- Keep the configured inclusive window by compacting everything before this term.
    cutOff = retreat (unWindowLength length' - 1) term
    retreat steps value
      | steps <= 0 = value
      | otherwise = retreat (steps - 1) (prevTerm value)

-- | Replaces entries strictly before the supplied cut-off with one rounded balance entry per base,
-- noted with the note type's 'carryoverNote' at the cut-off (Definition 3.2).
carryover ::
  ( TermNote n
  , TimeAxis (PeriodOf n)
  , HatBaseClass b
  , Ord (BasePart b)
  ) => PeriodOf n
    -> Journal n Double b
    -> Either NumericError (Journal n Double b)
carryover cutOff journal = do
  -- Aggregate expired history exactly before creating one entry per nonzero base.
  balances <- balanceMap expired
  compacted <- sigmaM (Map.toAscList (Map.filter (/= 0) balances)) makeEntry
  pure (retained <> compacted)
  where
    -- Partition the journal at the cutoff without changing retained entry order.
    expired = filterWithNote (\entryNote _ -> termDiff (periodOf entryNote) cutOff >= 1) journal
    retained = filterWithNote (\entryNote _ -> termDiff (periodOf entryNote) cutOff < 1) journal
    makeEntry (entryBase, amount) = do
      value <- fromSigned (abs amount)
      let entryHat
            | amount > 0 = Not
            | otherwise = Hat
      pure ((value .@ merge entryHat entryBase) .| carryoverNote cutOff)

------------------------------------------------------------------
-- * Balance checks
------------------------------------------------------------------

-- | Tests exact equality of EA's Double debit and credit norms (Law 3.6).
--
-- This is not a Rational equality. It is exact only when the concrete finite
-- entry values and every intermediate Double sum are representable. Wildcard
-- bases are outside the function's semantic precondition.
balancedExact :: (Exchange a n b, HatVal n, Eq n) => a n b -> Bool
balancedExact value = norm (decL value) == norm (decR value)

-- | Uses EA's scale-aware debit-credit comparison for floating-point journals (Law 3.6).
balancedNearly :: (Exchange a n b, HatVal n) => a n b -> Bool
balancedNearly = balance

-- | Values selected entries in Dollar and returns exact Rational debit and credit totals
-- (Definition 3.8).
valuedSides :: Note n => (AccountKey -> Bool)
            -> (AccountKey -> Rational -> Either NumericError Rational)
            -> Journal n Double AccountBase
            -> Either NumericError (Rational, Rational)
valuedSides select valueAmount = foldl' addEntry (Right (0, 0)) . entries
  where
    addEntry result (entryHat, key@(title, good, owner, unit), stored)
      | not (select key) = result
      | otherwise = do
          exact <- toSigned stored
          case (title, entryHat) of
            (AccountTitle, _) -> Left InvalidTitle
            (_, HatNot)       -> Left InvalidHat
            _                 -> do
              (debits, credits) <- result
              valued <- case unit of
                Amount -> valueAmount key exact
                Dollar    -> Right exact
                _      -> Left (Unrepresentable exact)
              case whichSide (entryHat :< (title, good, owner, unit)) of
                Debit  -> Right (debits + valued, credits)
                Credit -> Right (debits, credits + valued)
                Side   -> Left InvalidTitle

-- | Tests exact valued debit-credit equality after Rational aggregation (Definition 3.8).
valuedBalanced :: Note n => (AccountKey -> Bool)
               -> (AccountKey -> Rational -> Either NumericError Rational)
               -> Journal n Double AccountBase
               -> Either NumericError Bool
valuedBalanced select valueAmount journal =
  uncurry (==) <$> valuedSides select valueAmount journal
