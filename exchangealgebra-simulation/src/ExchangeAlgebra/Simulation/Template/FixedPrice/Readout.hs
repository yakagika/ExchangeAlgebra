{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Economic readouts over the index readouts of the accounting and contract ledgers. This
-- fixed-price input-output template layer uses the stage view's t'Readers', contract cohorts, and
-- valuation tables, and is consumed by stages, observations, and tests. Read the stock and flow
-- readouts first, then the capital readouts. Every balance and flow is read from the 'Double'
-- indexes and differs from the exact sum of the original entries by at most the index error
-- bound E1 (see "ExchangeAlgebra.Simulation.Ledger.Indexed"). Unit conversions and sums over
-- several balances add their own rounding. Only unit conversions that need a missing price can
-- fail. Folds follow ascending key order: per-cohort parts are clipped at zero
-- before addition, and per-unit balances are clipped before conversion. Direct callers must supply
-- nonnegative concrete identifiers. Flow events are carried by the 'readEvents' field of
-- t'Reading', except for 'receivedOf', which takes its event as an argument.
-- The model chooses the event at which a final user receives its goods.
-- Definitions 6.7.1--6.7.7, 6.9.2, 6.13.3--6.13.4, 6.15.2, and 6.15.4 specify these measures.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.FixedPrice.Readout
  ( -- * Inventory, production, and demand readouts
    AccountReaders
  , FlowEvents(..)
  , Reading(..)
  , stockOf
  , shortOf
  , materialsOf
  , materialBalance
  , productBalance
  , inputStockOf
  , productionOf
  , salesOf
  , observedSalesOf
  , backlogOf
  , presentedDemand
  , newDemandOf
  , outstandingOf
  , ordersReceived
  , receivedOf
    -- * Capital readouts
  , capitalOf
  , capitalDeliveryOf
  , depreciationOf
  , capitalBacklogOf
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Set (Set)
import qualified Data.Set as Set

import ExchangeAlgebra.Algebra.Base ( CountUnit(..)
                                    , Element(wildcard)
                                    , Hat(..)
                                    , HatBase((:<)))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra.Element ((.#))
import ExchangeAlgebra.Algebra.Posting (PostSide(..))

import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractReaders
                               , ValidRoute
                               , routeCohorts
                               , routeCustomer
                               , routeGood
                               , routePurpose
                               , routeSupplier
                               , supplierCohorts )
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( InputRequirement
                                       , InputStock
                                       , SelfInputStock
                                       , inputStock
                                       , inputTitle
                                       , requirementGood )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys ( AccountAxes(axes)
                                , ContractAxes(coordinates, ContractPurpose, ContractTerm)
                                , ContractLedger
                                , OwnerPartitioned
                                , Party
                                , RoutePartitioned
                                , at
                                , dueOf
                                , partyOwner
                                , partySector )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation (PriceTable, priceOf)

import ExchangeAlgebra.Simulation.Types

------------------------------------------------------------------
-- * Inventory, production, and demand readouts
------------------------------------------------------------------

-- | Index readouts of the accounting ledger of a model whose events are @e@.
type AccountReaders e t a = NotedReaders e t a

-- | Both ledgers of a reading carry the model event and period at the same boundary.
type NotedReaders e t k = Readers (KitEvent e, t) (HatBase k)

-- | The model's events whose current-term flows the standard readouts read. A model names each
-- once; a model without one of these flows still names an event and does not call its readout.
data FlowEvents e = FlowEvents
  { -- | Gross output ('productionOf'): the sum of the flows of these events. A model that
    -- produces in several stages of a term names each; an event that posted nothing adds 0.
    productionEvents  :: ![e]
  , salesEvent        :: !e -- ^ Sales and capital deliveries ('salesOf', 'capitalDeliveryOf').
  , orderEvent        :: !e -- ^ New contract issues ('ordersReceived').
  , depreciationEvent :: !e -- ^ Capital depreciation ('depreciationOf').
  }

-- | Prices, the current term, both ledgers' readouts, and the events of the standard flows seen
-- together by an economic readout. Balances are those of the boundary the readers were taken at;
-- flows are those of the current term, the only term the flow index answers.
data Reading e t a c = Reading
  { readPrices    :: !PriceTable            -- ^ Unit prices for conversions.
  , readTerm      :: !t                     -- ^ Current term: flow note and due-date cut-off.
  , readLedger    :: !(AccountReaders e t a)  -- ^ Accounting ledger at this boundary.
  , readContracts :: !(NotedReaders e t c) -- ^ Contract cohorts at this boundary.
  , readEvents    :: !(FlowEvents e)        -- ^ Events of the standard flows.
  }

-- | Reads own-product balances in every unit, clips each unit at zero, and converts to Amount
-- (Definition 6.7.2).
stockOf :: forall a e t c. OwnerPartitioned a
        => Reading e t a c
        -> Good
        -> Party a
        -> Either ReadoutError Quantity
stockOf now ownGood party = named "stockOf" $ sumUnits (readPrices now) ownGood balances
  where
    owner :: Owner
    owner = partyOwner party

    -- The signed balance of every unit of the own good, in ascending base order.
    balances :: [(Unit, Quantity)]
    balances = [ (unit, getSigned value)
               | (key, value) <- readQuery (readLedger now) owner ownProducts
               , let (_, _, _, unit) = axes key ]

    -- The party's product at any unit and at the place selected for that good.
    ownProducts :: HatBase a
    ownProducts = HatNot :< at party Products ownGood (.#)

-- | Adds the ledger deficit of the own good to its due backlog (Definition 6.7.3).
--
-- > Short_i(t) = max(0, -Products_i) + B_i(t)
shortOf :: (AccountAxes a, ContractLedger c, ContractTerm c ~ t)
        => Reading e t a c
        -> Good
        -> Party a
        -> Quantity
shortOf now ownGood party = deficit + backlogOf now (partySector party)
  where
    -- A negative own-good Amount balance is the shortage before adding due backlog.
    deficit :: Quantity
    deficit = max 0 (negate (productBalance now ownGood party))

-- | Reads material balances in every unit, clips each unit at zero, and converts to Amount
-- (Definitions 6.7.1 and 6.17.2). The own good is read from the account 'SelfInputStock' names
-- ('inputTitle').
materialsOf :: OwnerPartitioned a
            => Reading e t a c
            -> SelfInputStock
            -> Good
            -> Good
            -> Party a
            -> Either ReadoutError Quantity
materialsOf now stock good ownGood party =
  named "materialsOf" $ sumUnits (readPrices now) good balances
  where
    owner :: Owner
    owner = partyOwner party

    -- The own good follows the self-input account; other inputs use raw materials.
    title :: AccountTitles
    title = inputTitle stock good ownGood

    -- The signed balance of every unit of the material, in ascending base order.
    balances :: [(Unit, Quantity)]
    balances = [ (unit, getSigned value)
               | (key, value) <- readQuery (readLedger now)
                                          owner
                                          (HatNot :< at party title good (.#))
               , let (_, _, _, unit) = axes key ]

-- | Reads the signed Amount balance of a material, the own good from the account
-- 'SelfInputStock' names (Definitions 6.7.1 and 6.17.2 (iii)).
materialBalance :: AccountAxes a
                => Reading e t a c
                -> SelfInputStock
                -> Good
                -> Good
                -> Party a
                -> Quantity
materialBalance now stock good ownGood party = getSigned $
  readNet (readLedger now) (at party (inputTitle stock good ownGood) good Amount)

-- | Reads the signed Amount balance of the sector's own product: the Products balance of its own
-- good, unclipped (Definitions 6.7.2 and 6.17.2). The stock a seller can sell; it never reads the
-- self input held in RawMaterials, so the sales stage and the product observations read this and
-- not 'materialBalance'.
productBalance :: AccountAxes a => Reading e t a c -> Good -> Party a -> Quantity
productBalance now ownGood party = getSigned $
  readNet (readLedger now) (at party Products ownGood Amount)

-- | M_gi of one resolved input requirement of sector i with own good g_i: the signed Amount
-- balance of g held by i (own good: the account 'SelfInputStock' names, other goods:
-- RawMaterials), unclipped, with the requirement's checked coefficient (Definitions 6.3.2 and
-- 6.17.2 (iii)). A negative balance counts as none in
-- the capacity, not here.
--
-- Read time: the readers' boundary. Failure: a non-finite balance is a broken ledger and fails
-- with its cause under this readout's own name; a caller that reports under its own
-- public name renames it ('ExchangeAlgebra.Simulation.Types.renamed'). It reads no price.
inputStockOf :: AccountAxes a
             => AccountReaders e t a
             -> SelfInputStock
             -> Good
             -> Party a
             -> InputRequirement
             -> Either ReadoutError InputStock
inputStockOf ledger stock ownGood party requirement = named "inputStockOf" $
  inputStock requirement balance
  where
    good :: Good
    good = requirementGood requirement

    -- M_gi: the signed Amount balance at the supplied frozen boundary.
    balance :: Quantity
    balance = getSigned
            $ readNet ledger (at party (inputTitle stock good ownGood) good Amount)

-- | Reads Not-side production under every 'productionEvents' of 'readEvents' in the current term,
-- in the requested unit (Definition 6.7.4).
-- A zero Amount needs no price; a positive conversion to Dollar requires the own-good price, and
-- a Dollar value outside the domain of a posting quantity returns the cause.
productionOf :: OwnerPartitioned a
             => Unit
             -> Reading e t a c
             -> Good
             -> Party a
             -> Either ReadoutError Quantity
productionOf unit now ownGood party = named "productionOf" $ do
  -- Production of every unit of the own good, clipped and converted to Amount.
  amount <- sumUnits (readPrices now) ownGood produced
  case unit of
    Amount               -> Right amount
    Dollar | amount == 0 -> Right 0
    Dollar               -> case priceOf (readPrices now) ownGood of
      Nothing    -> Left (Unrepresentable (toRational amount))
      Just price -> inDomain (amount * price)
    _                    -> Right amount
  where
    owner :: Owner
    owner = partyOwner party

    -- The Not-side production flow of term t of every unit, event by event in the order
    -- 'productionEvents' names them, each in ascending base order.
    produced :: [(Unit, Quantity)]
    produced = [ (unit', value)
               | event <- productionEvents (readEvents now)
               , (key, value) <- readFlow (readLedger now)
                                          (Model event, readTerm now)
                                          owner
                                          NotSide
                                          (Not :< at party Products ownGood (.#))
               , let (_, _, _, unit') = axes key ]

-- | Adds the Hat-side flow of the own good under 'salesEvent' of 'readEvents' in the current
-- term (Definition 6.7.5).
salesOf :: forall a e t c. OwnerPartitioned a => Reading e t a c -> Good -> Party a -> Quantity
salesOf now good party = foldl' (+) 0 (map snd sold)
  where
    owner :: Owner
    owner = partyOwner party

    -- Own-good Amount leaving the seller under the sales event of term t.
    sold :: [(a, Double)]
    sold = readFlow (readLedger now)
                    (flowNote salesEvent now)
                    owner
                    HatSide
                    (Hat :< at party Products good Amount)

-- | This term's sales without the industry's own equipment: 'salesOf' minus the own good that
-- the sector moved into its own Machinery in the sales event (Definitions 6.7.5 and
-- 6.13.3(a')). An observation, not a behavioural input: demand, forecast and plan read
-- 'salesOf' through 'presentedDemand', which keeps own equipment. Deliveries of equipment to
-- other sectors and self material fulfilments stay in. Without own equipment the subtrahend is
-- exactly zero and the value is that of 'salesOf'.
--
-- > X^obs_i(t) = X_i(t) - J_{i,i}(t)
observedSalesOf :: OwnerPartitioned a => Reading e t a c -> Good -> Party a -> Quantity
observedSalesOf now good party = salesOf now good party - capitalDeliveryOf now good party

-- | Adds the positive part of every cohort of the supplier due by the current term, each cohort
-- clipped at zero before it is added, in ascending cohort order (Definition 6.7.6).
-- Reads no event.
--
-- > B_i(t) = sum_{k: supplier i, due <= t} max(0, R_k)
backlogOf :: (ContractLedger c, ContractTerm c ~ t) => Reading e t a c -> SectorId -> Quantity
backlogOf now supplier = foldl' (+) 0
  [ max 0 residual
  | (key, residual) <- supplierCohorts (readContracts now) supplier
  , dueOf key <= readTerm now ]

-- | Adds this term's sales and the backlog left after sales (Definition 6.4.1).
--
-- > D_i(t) = sales_i(t) + B_i(t)
presentedDemand :: (OwnerPartitioned a, ContractLedger c, ContractTerm c ~ t)
                => Reading e t a c
                -> Good
                -> Party a
                -> Quantity
presentedDemand now good party = salesOf now good party + backlogOf now (partySector party)

-- | Adds the positive part of every cohort of the supplier's good due exactly in the current term,
-- each clipped at zero before it is added, in ascending cohort order (Definition 6.15.2).
-- Before fulfilment, this sum gives new demand nu_i(t): this term's
-- final demand, last term's orders, and at the first term the opening cohorts due then. Cohorts
-- due earlier (the backlog) are left out. Reads no event.
--
-- > nu_i(t) = sum_{k: supplier i, good g_i, due = t} max(0, R_k)
newDemandOf :: (ContractLedger c, ContractTerm c ~ t)
            => Reading e t a c
            -> Good
            -> SectorId
            -> Quantity
newDemandOf now good supplier = foldl' (+) 0
  [ max 0 residual
  | (key, residual) <- supplierCohorts (readContracts now) supplier
  , let (_, _, keyGood, _, _) = coordinates key
  , keyGood == good
  , dueOf key == readTerm now ]

-- | Adds the positive part of every cohort on the route, whatever its due term, each clipped at
-- zero before it is added, in ascending cohort order (Definition 6.15.4 (iii)). Read in the Order
-- input view, after production and before new orders, it is the open quantity O^out still owed on
-- the route. Cohorts of the same pair with another good or purpose (a Capital order) are left
-- out. Reads no event.
--
-- > O^out_ji(t) = sum_{k on (j, i, g_j, u)} max(0, R_k)
outstandingOf :: (RoutePartitioned c, ContractTerm c ~ t)
              => Reading e t a c
              -> ValidRoute (ContractPurpose c)
              -> Quantity
outstandingOf now route = foldl' (+) 0
  [ max 0 residual
  | (key, residual) <- routeCohorts (readContracts now) supplier customer
  , let (_, _, keyGood, purpose, _) = coordinates key
  , keyGood == routeGood route
  , purpose == routePurpose route ]
  where
    supplier = routeSupplier route
    customer = routeCustomer route

-- | Adds the new Not-side issues under 'orderEvent' of 'readEvents' in the current term,
-- addressed to the supplier, due after the current term (Definition 6.7.7).
ordersReceived :: forall c t e a. (ContractLedger c, ContractTerm c ~ t)
               => Reading e t a c
               -> SectorId
               -> Quantity
ordersReceived now supplier = foldl' (+) 0
  [ value
  | route <- readComponents contracts supplier
  , (key, value) <- readFlow contracts
                             (flowNote orderEvent now)
                             route
                             NotSide
                             (Not :< wildcard)
  , dueOf key > readTerm now ]
  where
    contracts :: ContractReaders e c
    contracts = readContracts now

-- | The net Amount of a good that a sector received into its Products account under one event
-- in the given term: the Not-side flow minus the Hat-side flow at @(Products, g, s, Amount)@,
-- each side added in ascending entry order, the difference clipped at zero (Definition 6.9.2).
-- A final-demand sector's purchases enter Products, so this is what it bought in that event.
--
-- > X_{g,s}(t) = max(0, Not-flow - Hat-flow)   under (event, t)
--
-- Read time: the readers' boundary; the flow index answers the current term only, so @term@ is
-- the readers' current term. Total: it reads no price and fails on nothing.
receivedOf :: OwnerPartitioned a
           => AccountReaders e t a
           -> e
           -> t
           -> Good
           -> Party a
           -> Quantity
receivedOf ledger event term good party = max 0 (flow NotSide - flow HatSide)
  where
    owner :: Owner
    owner = partyOwner party

    -- Sum this event's selected side in ascending order; the query hat is ignored by flowIn.
    flow :: PostSide -> Quantity
    flow side = foldl' (+) 0
              $ map snd
              $ readFlow ledger
                         (Model event, term)
                         owner
                         side
                         (Not :< at party Products good Amount)

------------------------------------------------------------------
-- * Capital readouts
------------------------------------------------------------------

-- | Reads the Machinery Amount balance of one good and owner (Definition 6.13.3).
capitalOf :: AccountAxes a => Reading e t a c -> Good -> Party a -> Quantity
capitalOf now good party =
  getSigned (readNet (readLedger now) (at party Machinery good Amount))

-- | Reads Not-side Machinery deliveries under 'salesEvent' of 'readEvents' in the current
-- term (Definition 6.13.3).
capitalDeliveryOf :: OwnerPartitioned a => Reading e t a c -> Good -> Party a -> Quantity
capitalDeliveryOf = machineryFlow NotSide salesEvent

-- | Reads Hat-side Machinery depreciation under 'depreciationEvent' of 'readEvents' in the
-- current term (Definition 6.13.3).
depreciationOf :: OwnerPartitioned a => Reading e t a c -> Good -> Party a -> Quantity
depreciationOf = machineryFlow HatSide depreciationEvent

-- | Adds the positive part of every capital cohort for this customer and good due by this term,
-- each clipped at zero before it is added. The ledger groups cohorts by supplier, so the
-- caller passes the checked set of every sector that can supply the customer; cohorts are read
-- in ascending supplier and cohort order (Definition 6.13.4).
capitalBacklogOf :: (RoutePartitioned c, ContractTerm c ~ t)
                 => Reading e t a c
                 -> Set SectorId
                 -> Good
                 -> SectorId
                 -> Quantity
capitalBacklogOf now suppliers good customer = foldl' (+) 0
  [ max 0 residual
  | supplier <- Set.toAscList suppliers
  , (key, residual) <- routeCohorts (readContracts now) supplier customer
  , let (_, _, keyGood, purpose, _) = coordinates key
  , keyGood == good
  , isCapital purpose
  , dueOf key <= readTerm now ]

-- | Clips each unit's balance at zero, converts it to Amount, and adds the results in the given
-- (ascending base) order (Definition 6.7.2). Dollar needs the good's price; a converted value or
-- a total outside the domain of a posting quantity returns the cause.
sumUnits :: PriceTable -> Good -> [(Unit, Quantity)] -> Either NumericError Quantity
sumUnits prices good balances = traverse convert balances >>= inDomain . foldl' (+) 0
  where
    -- One unit's clipped balance in Amount.
    convert :: (Unit, Quantity) -> Either NumericError Quantity
    convert (Amount, value) = Right (max 0 value)
    convert (Dollar, value) = maybe
      (Left (Unrepresentable (toRational (max 0 value))))
      (inDomain . (max 0 value /))
      (priceOf prices good)
    convert (_, value) = Right (max 0 value)

-- | Returns a converted value unchanged when it is finite and inside the domain of a posting
-- quantity, and the cause otherwise. The round trip through the exact value is the identity on
-- that domain, so an in-domain value keeps its bits.
inDomain :: Quantity -> Either NumericError Quantity
inDomain value = toSigned value >>= fromSigned

-- | Combines the selected standard flow event with the reading's current term.
flowNote :: (FlowEvents e -> e) -> Reading e t a c -> (KitEvent e, t)
flowNote select now = (Model (select (readEvents now)), readTerm now)

-- | Adds one side of a Machinery flow of the current term under the selected standard event.
machineryFlow :: forall a e c t. OwnerPartitioned a
              => PostSide
              -> (FlowEvents e -> e)
              -> Reading e t a c
              -> Good
              -> Party a
              -> Quantity
machineryFlow side select now good party = foldl' (+) 0 (map snd flows)
  where
    owner :: Owner
    owner = partyOwner party

    -- Machinery Amount of (good, owner) on the chosen side under (event, t).
    flows :: [(a, Double)]
    flows = readFlow (readLedger now)
                     (flowNote select now)
                     owner
                     side
                     (Not :< at party Machinery good Amount)
