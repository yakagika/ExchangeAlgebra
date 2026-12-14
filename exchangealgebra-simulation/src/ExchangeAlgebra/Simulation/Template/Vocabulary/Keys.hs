{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}

-- | The coordinates that input-output accounts and contracts share across models.
-- Models define the axis and ledger instances for their custom keys. Use 'located' when a sector
-- owns its accounts at one place, or construct a t'Party' with an owner and a place per account.
-- The template constructs posting keys and query keys from those choices.
--
-- Layer: template vocabulary. Uses the template axes and core partitions.
-- Reading order: 'AccountAxes' and t'Party', then 'ContractAxes' and the route constraints.
module ExchangeAlgebra.Simulation.Template.Vocabulary.Keys
  ( -- * Accounting keys
    AccountAxes(..)
  , OwnerPartitioned
    -- * Account holders
  , Party(..)
  , located
  , at
  , money
    -- * Contract keys and routes
  , ContractAxes(..)
  , RoutePartitioned
  , ContractLedger
  , dueOf
  , withDue
  , Counterparties
  ) where

import Data.Hashable (Hashable)
import ExchangeAlgebra.Accounting.Account (AccountTitles)
import ExchangeAlgebra.Algebra.Base ( BaseClass
                                    , CountUnit(Dollar)
                                    , HasElementKeys
                                    , HatBase
                                    , (.#) )
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (ownerOf)

------------------------------------------------------------------
-- * Accounting keys
------------------------------------------------------------------

-- | A key of the accounting ledger that carries the template's four axes.
--
-- * Law targets: 'account', 'axes', 'rest', and the ledger operations on account keys.
-- * Preconditions: the coordinates and rest belong to the instance's domain. The unit query
--   uses a concrete title, good, owner, and rest. Partition and title laws apply where the
--   corresponding instances are used.
-- * Relations:
--
--     * @axes (account t g o u r) = (t, g, o, u)@ and @rest (account t g o u r) = r@.
--       If @axes k = (t, g, o, u)@, then @account t g o u (rest k) = k@.
--     * @matchesQuery@ matches coordinate by coordinate. A query with only the unit open selects
--       every unit with the same title, good, owner, and rest. Only a query with the good
--       coordinate open matches a stored wildcard good, as on Cash.
--     * @partKey proxy k = o@ when @axes k = (t, g, o, u)@. If @k'@ is the payload after
--       @setAccountTitle@ to @t'@, then @axes k' = (t', g, o, u)@ and @rest k' = rest k@.
--
-- * Observations: axes, rest, reconstructed key, query match, partition key, and updated payload.
-- * Numeric tolerance: exact equality.
-- * Applicable instances: 'AccountKey' and custom account keys with their applicable ledger
--   instances.
class (BaseClass k, Ord k, Hashable k) => AccountAxes k where
  -- | What the key carries besides the four axes; @()@ when nothing.
  type Rest k
  -- | Builds a key from the four axes and the rest.
  account :: AccountTitles -> Good -> Owner -> Unit -> Rest k -> k
  -- | The four axes of a key.
  axes :: k -> (AccountTitles, Good, Owner, Unit)
  -- | The rest of a key.
  rest :: k -> Rest k

-- | The four-tuple 'AccountKey' holds only the four account axes.
instance AccountAxes AccountKey where
  type Rest AccountKey = ()
  account title good owner unit () = (title, good, owner, unit)
  axes = id
  rest _ = ()

-- | A key whose ledger is partitioned by owner. Required only of the parts that search one
-- owner's component (unit or flow queries); a part that reads one exact key
-- (a product balance) or only builds keys (a sale) works with any partition.
type OwnerPartitioned k = ( AccountAxes k
                          , Partition (HatBase k)
                          , PartKey (HatBase k) ~ Owner )

------------------------------------------------------------------
-- * Account holders
------------------------------------------------------------------

-- | One side of a trade or the holder of a balance: the sector, the owner of its accounts, and
-- where in the model's own axes each of its accounts lies. Several sectors may share one owner.
-- The place is chosen per account title and good, so that a
-- seller can hold its products at one place and its cash at another.
data Party k = Party
  { partySector :: !SectorId                         -- ^ Sector that acts in the template.
  , partyOwner  :: !Owner                            -- ^ Owner of the party's accounts.
  , partyPlace  :: !(AccountTitles -> Good -> Rest k) -- ^ Extra coordinates for each account.
  }

-- | A party that owns its accounts under its own number, with all accounts at one place.
located :: SectorId -> Rest k -> Party k
located sector place = Party sector (ownerOf sector) (\_ _ -> place)

-- | The key of one account of a party.
at :: AccountAxes a
   => Party a
   -> AccountTitles
   -> Good
   -> Unit
   -> a
at party title good unit =
  account title
          good
          (partyOwner party)
          unit
          (partyPlace party title good)

-- | A money account of a party, denominated in dollars with no particular good.
money :: AccountAxes a => AccountTitles -> Party a -> a
money title party = at party
                       title
                       (.#)
                       Dollar

------------------------------------------------------------------
-- * Contract keys and routes
------------------------------------------------------------------

-- | A key of the contract ledger that carries the template's five coordinates.
--
-- * Law targets: 'contract', 'coordinates', 'contractRest', and the ledger operations on keys.
-- * Preconditions: the coordinates and rest belong to the instance's domain. Route and group
--   laws apply to 'RoutePartitioned' and 'ContractLedger', respectively.
-- * Relations:
--
--     * @coordinates (contract s c g p d r) = (s, c, g, p, d)@ and
--       @contractRest (contract s c g p d r) = r@. If @coordinates k = (s, c, g, p, d)@,
--       then @contract s c g p d (contractRest k) = k@.
--     * @partKey proxy k = (s, c)@ when @coordinates k = (s, c, g, p, d)@, and
--       @groupOf proxy (s, c) = s@ for a ledger grouped by supplier.
--     * @matchesQuery wildcard k = True@ for every key, including every value of its rest.
--
-- * Observations: coordinates, rest, reconstructed key, partition key, group, and query match.
-- * Numeric tolerance: exact equality.
-- * Applicable instances: the default contract key and custom contract keys with their
--   applicable ledger instances.
--
-- The model's 'Ord' determines the order of complete keys. Route order may differ.
class ( BaseClass k
      , HasElementKeys k
      , Ord k
      , Hashable k
      , Ord (ContractTerm k)
      , PurposeAxis (ContractPurpose k) ) => ContractAxes k where
  -- | What the key carries besides the five coordinates; @()@ when nothing.
  type ContractRest k
  -- | The economic use assigned to a delivery.
  type ContractPurpose k
  -- | The period in which a cohort falls due.
  type ContractTerm k
  -- | Builds a key from the five coordinates and the rest.
  contract :: SectorId
           -> SectorId
           -> Good
           -> ContractPurpose k
           -> ContractTerm k
           -> ContractRest k
           -> k
  -- | The five coordinates of a key.
  coordinates :: k -> (SectorId, SectorId, Good, ContractPurpose k, ContractTerm k)
  -- | The rest of a key.
  contractRest :: k -> ContractRest k

-- | The ledger of a contract key that the template reads route by route: one component per
-- supplier-customer route. Enough for the parts that are given both ends of a route.
type RoutePartitioned k = ( ContractAxes k
                          , Partition (HatBase k)
                          , PartKey (HatBase k) ~ (SectorId, SectorId) )

-- | A route-partitioned ledger whose routes are grouped by supplier. Required only by the parts
-- that list the routes of a supplier.
type ContractLedger k = (RoutePartitioned k, Group (HatBase k) ~ SectorId)

-- | The due term of a key.
dueOf :: forall k. ContractAxes k => k -> ContractTerm k
dueOf key = due
  where
    due :: ContractTerm k
    (_, _, _, _, due) = coordinates key

-- | The same cohort due at another term; the rest of the key is kept.
withDue :: forall k. ContractAxes k => ContractTerm k -> k -> k
withDue term key = contract supplier
                            customer
                            good
                            purpose
                            term
                            (contractRest key)
  where
    supplier, customer :: SectorId
    good :: Good
    purpose :: ContractPurpose k
    (supplier, customer, good, purpose, _) = coordinates key

-- | The supplier and the customer of a contract cohort as parties of the accounting ledger.
type Counterparties c a = c -> (Party a, Party a)
