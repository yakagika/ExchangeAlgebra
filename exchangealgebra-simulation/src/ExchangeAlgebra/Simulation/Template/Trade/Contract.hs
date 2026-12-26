{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE RoleAnnotations #-}

-- | Cohort keys, postings, and outstanding-balance queries for contracts. This fixed-price
-- input-output template layer uses the generic ledger and template axes; model stages and readouts
-- consume it. Read 'Purpose' and t'ContractKey' first, then the posting functions, and finish with
-- the cohort queries, which read the indexed nets of the contract ledger through its t'Readers'.
-- Definition 6.1.1 and Law 6.1.1 specify the cohort ledger.
--
-- Each contract event has two forms. The checked form ('issue', 'fulfil', ...) returns a checked
-- posting. The entry form ('issueEntry', 'fulfilEntry', ...) returns the same event as one
-- unchecked entry, for a stage that posts it with 'ExchangeAlgebra.Simulation.Context.postContract'
-- or assembles a posting with 'ExchangeAlgebra.Simulation.Context.entriesPosting': an opening event
-- on the Not side, a closing event on the Hat side, on the cohort's base, as the checked form
-- builds it. The entry forms are pure and total and check nothing. The posting checks each entry
-- where it is posted, in the order written, with the same rule as the checked forms
-- ('ExchangeAlgebra.Algebra.Posting.posted': finite, not negative, at most the posting bound; zero
-- adds nothing), and a rejected value fails the stage with the same error the checked form gives
-- through 'ExchangeAlgebra.Simulation.Context.fromPosted'. The preconditions of each event (a
-- positive quantity, the due term, the residual) are the caller's in both forms: neither checks
-- them.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.Trade.Contract
  ( -- * Contract keys and journals
    Purpose(..)
  , ContractKey
  , ContractKeyOf(..)
  , ContractBase
  , ContractJournal
  , ContractReaders
    -- * Checked routes
  , ValidRoute
  , mkValidRoute
  , mkSelfCapitalRoute
  , routeSupplier
  , routeCustomer
  , routeGood
  , routePurpose
  , routeKey
    -- * Contract postings
  , mkContractKey
  , mkSelfContractKey
  , issue
  , present
  , pipeline
  , fulfil
  , cancel
  , writeOff
  , rollOver
    -- * Contract entries
  , issueEntry
  , presentEntry
  , pipelineEntry
  , fulfilEntry
  , cancelEntry
  , writeOffEntry
  , rollOverEntry
    -- * Contract queries
  , dueCohorts
  , routeCohorts
  , supplierCohorts
  , cohortBalance
  , outstanding
  , dueTotal
  , fifoSplit
    -- * Errors
  , ContractError(..)
  ) where

import Control.DeepSeq (NFData(..))
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import Data.List (sortBy)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Set (Set)
import qualified Data.Set as Set
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra.Base ( HasElementKeys(..)
                                    , BaseClass
                                    , Element(..)
                                    , HatBase)
import qualified ExchangeAlgebra.Algebra.Base as Base
import ExchangeAlgebra.Algebra.Posting (PostedError, Posting)

import qualified ExchangeAlgebra.Simulation.Cohort as Cohort
import ExchangeAlgebra.Simulation.Context ( Entries
                        , Side(..)
                        , Sided(..)
                        , (.@) )
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys ( ContractAxes(..)
                                , ContractLedger
                                , RoutePartitioned
                                , dueOf
                                , withDue )

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | 'mkValidRoute' and 'mkContractKey' reject a wildcard purpose first, then self-dealing.
-- 'mkSelfCapitalRoute' and 'mkSelfContractKey' reject a wildcard first, then a mismatch
-- between the purpose and the intended use (Definitions 6.1.1 and 6.13.2).
data ContractError
  = SelfDealing SectorId          -- ^ Supplier and customer are the same sector (Definition 6.1.1).
  | -- | Contract event quantity is not strictly positive (Definition 6.1.1).
    NonPositiveQuantity Quantity
  | -- | A checked constructor found a wildcard in the purpose (Definition 6.13.2).
    WildcardPurpose
  | -- | 'mkSelfCapitalRoute' received a non-capital use, or 'mkSelfContractKey' a capital use.
    PurposeClassMismatch
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Contract keys and journals
------------------------------------------------------------------

-- | Supplier, customer, good, purpose, and due-term identity of one contract cohort
-- (Definitions 6.1.1 and 6.13.2).
data ContractKeyOf p t = ContractKey
  { -- | Sector obliged to deliver the contracted good (Definition 6.1.1).
    ckSupplier :: !SectorId
  , -- | Sector entitled to receive the contracted good (Definition 6.1.1).
    ckCustomer :: !SectorId
  , -- | Good delivered by the contract (Definition 6.1.1).
    ckGood :: !Good
  , -- | Economic use assigned to the contracted good (Definition 6.13.2).
    ckPurpose :: !p
  , -- | Earliest term in which fulfilment is permitted (Definition 6.1.1).
    ckDue :: !t }
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Cohort key for the default purpose and period types (Definition 6.1.1).
type ContractKey = ContractKeyOf Purpose Term

-- | Provides tuple-delegated wildcard matching over all five contract axes
-- (Definitions 6.1.1 and 6.13.2).
instance (Element p, Element t) => Element (ContractKeyOf p t) where
  wildcard = ContractKey wildcard
                         wildcard
                         wildcard
                         wildcard
                         wildcard
  haveWildcard = haveWildcard . keyTuple
  equal left right = equal (keyTuple left) (keyTuple right)
  ignoreWildcard left right = fromKeyTuple (ignoreWildcard (keyTuple left) (keyTuple right))

-- | Converts a ContractKey to the tuple used by ExchangeAlgebra matching (Definition 6.13.2).
keyTuple :: ContractKeyOf p t -> (SectorId, SectorId, Good, p, t)
keyTuple key = (ckSupplier key, ckCustomer key, ckGood key, ckPurpose key, ckDue key)

-- | Reconstructs a ContractKey after tuple-delegated ExchangeAlgebra matching (Definition 6.13.2).
fromKeyTuple :: (SectorId, SectorId, Good, p, t) -> ContractKeyOf p t
fromKeyTuple (supplier, customer, good, purpose, due) =
  ContractKey supplier
              customer
              good
              purpose
              due

-- | Declares ContractKey as the unwrapped contract journal base (Definition 6.1.1).
instance (Element p, Element t) => BaseClass (ContractKeyOf p t)

-- | Exposes all five contract coordinates to ExchangeAlgebra wildcard matching (Definition 6.13.2).
instance (Element p, Element t) => HasElementKeys (ContractKeyOf p t) where
  toElementKeys = toElementKeys . keyTuple

-- | The template's five coordinates are the entire default key.
instance (PurposeAxis p, Element t) => ContractAxes (ContractKeyOf p t) where
  type ContractRest (ContractKeyOf p t) = ()
  type ContractPurpose (ContractKeyOf p t) = p
  type ContractTerm (ContractKeyOf p t) = t
  contract supplier customer good purpose due () = ContractKey supplier customer good purpose due
  coordinates = keyTuple
  contractRest _ = ()

-- | Debit-credit hatted base whose payload is a ContractKey (Definition 6.1.1).
type ContractBase = HatBase ContractKey

-- | Groups each supplier-customer route under its supplier for indexed contract readouts.
instance (Element p, Element t) => Partition (HatBase (ContractKeyOf p t)) where
  type PartKey (HatBase (ContractKeyOf p t)) = (SectorId, SectorId)
  partKey _ key = (ckSupplier key, ckCustomer key)
  type Group (HatBase (ContractKeyOf p t)) = SectorId
  groupOf _ (supplier, _) = supplier

-- | Exact cohort event journal of a model with events @e@, indexed by event tag and absolute
-- term (Definition 6.1.1).
type ContractJournal e c = Cohort.CohortJournal (KitEvent e, ContractTerm c) Double c

-- | Index readouts of the contract ledger of a model with events @e@: one component per
-- supplier-customer route, grouped by supplier.
type ContractReaders e c = Readers (KitEvent e, ContractTerm c) (HatBase c)

------------------------------------------------------------------
-- * Checked routes
------------------------------------------------------------------

-- A different purpose type can classify the same representation differently.
type role ValidRoute nominal

-- | A trade route checked once at model construction: supplier, customer, good, and a concrete
-- purpose (Definitions 6.1.1 and 6.13.2). The constructor is not exported. 'mkValidRoute' builds
-- routes between distinct sectors. 'mkSelfCapitalRoute' admits an industry's own product as its
-- capital good (Definition 6.13.5). So a stage that forms its contract keys with 'routeKey'
-- cannot form a wildcard-purpose key, and forms a self key only for a capital purpose.
data ValidRoute p = ValidRoute !SectorId !SectorId !Good !p
  deriving stock (Eq, Ord, Show)

-- | Forces the four coordinates. Written by hand: a derived instance would need 'Generic', whose
-- 'GHC.Generics.to' would build a route without 'mkValidRoute'.
instance NFData p => NFData (ValidRoute p) where
  rnf (ValidRoute supplier customer good purpose) =
    rnf supplier `seq` rnf customer `seq` rnf good `seq` rnf purpose

-- | Checks one route, rejecting wildcard purpose before self-dealing (Definitions 6.1.1 and
-- 6.13.2). Self material orders use the dedicated 'mkSelfContractKey' instead.
mkValidRoute :: Element p
             => SectorId
             -> SectorId
             -> Good
             -> p
             -> Either ContractError (ValidRoute p)
mkValidRoute supplier customer good purpose
  | haveWildcard purpose  = Left WildcardPurpose
  | supplier == customer  = Left (SelfDealing supplier)
  | otherwise             = Right $ ValidRoute supplier
                                               customer
                                               good
                                               purpose

-- | An industry's route for investment in its own good (Definitions 6.13.5 and 6.13.6).
-- Rejects a wildcard component before testing for capital formation. The caller supplies the
-- industry's own good. The route is outside the trade network (Law 6.8.1).
mkSelfCapitalRoute :: PurposeAxis p
                   => SectorId
                   -> Good
                   -> p
                   -> Either ContractError (ValidRoute p)
mkSelfCapitalRoute sector good purpose
  | haveWildcard purpose    = Left WildcardPurpose
  | not (isCapital purpose) = Left PurposeClassMismatch
  | otherwise               = Right $ ValidRoute sector
                                                 sector
                                                 good
                                                 purpose

-- | Sector obliged to deliver on the route.
routeSupplier :: ValidRoute p -> SectorId
routeSupplier (ValidRoute supplier _ _ _) = supplier

-- | Sector entitled to receive on the route.
routeCustomer :: ValidRoute p -> SectorId
routeCustomer (ValidRoute _ customer _ _) = customer

-- | Good carried by the route.
routeGood :: ValidRoute p -> Good
routeGood (ValidRoute _ _ good _) = good

-- | Concrete purpose of the route, free of wildcards.
routePurpose :: ValidRoute p -> p
routePurpose (ValidRoute _ _ _ purpose) = purpose

-- | The cohort of a checked route that falls due in the given term (Definition 6.1.1).
routeKey :: ContractAxes c
         => ValidRoute (ContractPurpose c)
         -> ContractTerm c
         -> ContractRest c
         -> c
routeKey (ValidRoute supplier customer good purpose) = contract supplier customer good purpose

------------------------------------------------------------------
-- * Contract postings
------------------------------------------------------------------

-- | Constructs a concrete cohort through the same check as 'mkValidRoute', rejecting wildcard
-- purpose before self-dealing (Definitions 6.1.1 and 6.13.2).
mkContractKey :: ContractAxes c
              => SectorId
              -> SectorId
              -> Good
              -> ContractPurpose c
              -> ContractTerm c
              -> ContractRest c
              -> Either ContractError c
mkContractKey supplier customer good purpose due extra =
  (\route -> routeKey route due extra) <$> mkValidRoute supplier customer good purpose

-- | Constructs a material cohort supplied to the same industry (Definition 6.1.1).
-- Rejects a wildcard component before testing for a capital purpose. The caller chooses a
-- non-capital use that represents material input. Use 'withDue' to reuse the checked cohort.
mkSelfContractKey :: ContractAxes c
                  => SectorId
                  -> Good
                  -> ContractPurpose c
                  -> ContractTerm c
                  -> ContractRest c
                  -> Either ContractError c
mkSelfContractKey sector good purpose due extra
  | haveWildcard purpose = Left WildcardPurpose
  | isCapital purpose    = Left PurposeClassMismatch
  | otherwise            = Right $ contract sector
                                            sector
                                            good
                                            purpose
                                            due
                                            extra

-- | Builds a contract issue with the preconditions @q > 0@ and a future due term
-- (Definition 6.1.2).
issue :: (BaseClass c, HasElementKeys c)
      => c
      -> Quantity
      -> Either PostedError (Posting Double (HatBase c))
issue = Cohort.open

-- | Builds final demand with the preconditions @q > 0@, a current due term,
-- and @ckCustomer key@ equal to the final-demand sector (Definition 6.1.4).
present :: (BaseClass c, HasElementKeys c)
        => c
        -> Quantity
        -> Either PostedError (Posting Double (HatBase c))
present = Cohort.open

-- | Builds an initial capital pipeline cohort with the preconditions @q > 0@,
-- a current due term, and a capital purpose with no wildcard components (Definition 6.13.6).
pipeline :: (BaseClass c, HasElementKeys c)
         => c
         -> Quantity
         -> Either PostedError (Posting Double (HatBase c))
pipeline = Cohort.open

-- | Builds fulfilment with the preconditions @q > 0@, a due cohort,
-- and @q@ no greater than the cohort's remaining balance (Definition 6.1.3).
fulfil :: (BaseClass c, HasElementKeys c)
       => c
       -> Quantity
       -> Either PostedError (Posting Double (HatBase c))
fulfil = Cohort.close

-- | Builds a positive cancellation that reduces its cohort balance (Definition 6.1.1).
cancel :: (BaseClass c, HasElementKeys c)
       => c
       -> Quantity
       -> Either PostedError (Posting Double (HatBase c))
cancel = Cohort.close

-- | Closes the indexed residual of a cohort with one entry (Law 6.1.1). The caller passes the
-- cohort's positive indexed net; the index then adds its negation, so the net becomes exactly
-- zero. The exact journal residual can differ from zero by the index error bound E1 (see
-- "ExchangeAlgebra.Simulation.Ledger.Indexed").
writeOff :: (BaseClass c, HasElementKeys c)
         => c
         -> Quantity
         -> Either PostedError (Posting Double (HatBase c))
writeOff = Cohort.close

-- | Moves the indexed residual of each overdue cohort to the cohort of the same route due at the
-- given term (Definition 6.9.6, rollover): the residual on the Hat side of the old cohort, the
-- same value on the Not side of the new one, cohort by cohort in the given order. The caller
-- passes each cohort's positive indexed net, so every old cohort's net becomes exactly zero, as
-- with 'writeOff'; the route's total is unchanged up to the rounding of the new cohort's
-- index sum.
--
-- Preconditions (not checked): every key is due before the term and supplied by the caller's
-- sector, and every value is that cohort's positive indexed net.
rollOver :: forall c. ContractAxes c
         => ContractTerm c
         -> [(c, Quantity)]
         -> Either PostedError (Posting Double (HatBase c))
rollOver term = fmap mconcat . traverse move
  where
    move :: (c, Quantity) -> Either PostedError (Posting Double (HatBase c))
    move (key, residual) = (<>) <$> Cohort.close key residual
                                <*> Cohort.open (withDue term key) residual

------------------------------------------------------------------
-- * Contract entries
------------------------------------------------------------------

-- | 'issue' as an entry: @q@ on the Not side of the cohort (Definition 6.1.2).
issueEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
issueEntry key quantity = quantity .@ (Not :< key)

-- | 'present' as an entry: @q@ on the Not side of the cohort (Definition 6.1.4).
presentEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
presentEntry key quantity = quantity .@ (Not :< key)

-- | 'pipeline' as an entry: @q@ on the Not side of the cohort (Definition 6.13.6).
pipelineEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
pipelineEntry key quantity = quantity .@ (Not :< key)

-- | 'fulfil' as an entry: @q@ on the Hat side of the cohort (Definition 6.1.3).
fulfilEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
fulfilEntry key quantity = quantity .@ (Hat :< key)

-- | 'cancel' as an entry: @q@ on the Hat side of the cohort (Definition 6.1.1).
cancelEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
cancelEntry key quantity = quantity .@ (Hat :< key)

-- | 'writeOff' as an entry: the indexed residual on the Hat side of the cohort (Law 6.1.1).
writeOffEntry :: BaseClass c => c -> Quantity -> Entries (HatBase c)
writeOffEntry key quantity = quantity .@ (Hat :< key)

-- | 'rollOver' of one cohort as entries: the residual on the Hat side of the old cohort, then on
-- the Not side of the cohort due at the given term.
rollOverEntry :: ContractAxes c => ContractTerm c -> c -> Quantity -> Entries (HatBase c)
rollOverEntry term key quantity = (quantity .@ (Hat :< key))
                               <> (quantity .@ (Not :< withDue term key))

------------------------------------------------------------------
-- * Contract queries
------------------------------------------------------------------

-- | Retains positive cohort residuals due by the term in their input order. Callers reading
-- indexed cohorts in ascending key order therefore keep that order (Definition 6.1.1).
dueCohorts :: ContractAxes c => ContractTerm c -> [(c, Quantity)] -> [(c, Quantity)]
dueCohorts term cohorts =
  [ (key, residual)
  | (key, residual) <- cohorts
  , dueOf key <= term
  , residual > 0 ]

-- | The indexed net of every cohort on one supplier-customer route, in ascending key order.
routeCohorts :: RoutePartitioned c
             => ContractReaders e c
             -> SectorId
             -> SectorId
             -> [(c, Quantity)]
routeCohorts readers supplier customer =
  [ (cohort, getSigned residual)
  | (cohort, residual) <- readQuery readers (supplier, customer) (Base.Not Base.:< wildcard) ]

-- | The indexed cohort nets of one supplier, in ascending key order: cohorts posted
-- since the last carryover and cohorts with nonzero balances at carryover.
-- The group of a supplier lists every route it posted, initial contracts included (law IX-10 of
-- "ExchangeAlgebra.Simulation.Ledger.Indexed").
-- The model's 'Ord' may sort an extra coordinate before the customer, interleaving routes.
supplierCohorts :: ContractLedger c => ContractReaders e c -> SectorId -> [(c, Quantity)]
supplierCohorts readers supplier =
  sortBy (comparing fst)
    $ concatMap (uncurry (routeCohorts readers))
    $ readComponents readers supplier

-- | The indexed net of every cohort of the given suppliers (Definition 6.1.1). The ledger has no
-- list of all its groups, so the caller passes the checked set of every sector that can supply.
cohortBalance :: ContractLedger c => ContractReaders e c -> Set SectorId -> Map c Quantity
cohortBalance readers suppliers =
  Map.fromList (concatMap (supplierCohorts readers) (Set.toAscList suppliers))

-- | Returns positive outstanding quantities by due term for one route and purpose
-- (Definitions 6.1.1 and 6.13.2).
outstanding :: forall c e. RoutePartitioned c
            => ContractReaders e c
            -> SectorId
            -> SectorId
            -> Good
            -> ContractPurpose c
            -> Map (ContractTerm c) Quantity
outstanding readers supplier customer good purpose =
  Cohort.outstandingBy matches dueOf (routeCohorts readers supplier customer)
  where
    -- The cohorts of the good and purpose.
    matches :: c -> Bool
    matches key = keyGood == good && keyPurpose == purpose
      where
        (_, _, keyGood, keyPurpose, _) = coordinates key

-- | Adds the positive cohort quantities due no later than a term (Definition 6.1.1).
dueTotal :: Ord t => t -> Map t Quantity -> Quantity
dueTotal = Cohort.dueTotal

-- | Allocates a fulfilment quantity across due cohorts from oldest to newest (Law 6.1.1).
fifoSplit :: Ord t => t -> Quantity -> Map t Quantity -> Map t Quantity
fifoSplit = Cohort.fifoSplit
