{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | The computations of the market stages of a model on the fixed-price input-output template:
-- final demand presented as contract cohorts, a supplier's stock shared across its due cohorts in
-- FIFO order with their fulfilment and sale, the imports a producer receives in full, and the
-- consumption of what the final users received.
--
-- The template provides no stage. A model's stage reads the values these functions take from where
-- the model keeps them ('ExchangeAlgebra.Simulation.Context.own',
-- 'ExchangeAlgebra.Simulation.Context.param', the readers), calls the function, and posts what it
-- returns. The functions neither read the context nor post. A function whose result a stage posts
-- once returns unchecked entries ('demandPresentation', posted with
-- 'ExchangeAlgebra.Simulation.Context.postContract'); a function that checks per-cohort or per-user
-- postings in a fixed order returns them checked and joined ('salesPostings', 'consumptionPosting',
-- posted with 'ExchangeAlgebra.Simulation.Context.postPosting' and
-- 'ExchangeAlgebra.Simulation.Context.postContractPosting'), so the order of the checks and the
-- shape of the postings are the function's, not the stage's.
--
-- Layer: template (fixed-price input-output). Uses
-- "ExchangeAlgebra.Simulation.Template.Trade.Contract",
-- "ExchangeAlgebra.Simulation.Template.Trade.Allocation",
-- "ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction",
-- "ExchangeAlgebra.Simulation.Template.FixedPrice.Readout", and
-- "ExchangeAlgebra.Simulation.Template.Trade.Roles". Model stages use it through
-- "ExchangeAlgebra.Simulation.Template.FixedPriceIO".
--
-- Reading order: 'demandPresentation', then t'Seller', 'dueDeliveries', 'cohortSale', and
-- 'salesPostings', then 'consumptionPosting'.
module ExchangeAlgebra.Simulation.Template.FixedPrice.Market
  ( -- * Final-demand presentation
    demandPresentation
    -- * Sales
  , Withholding(..)
  , Seller(..)
  , dueDeliveries
  , cohortSale
  , salesPostings
    -- * Consumption
  , consumptionPosting
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import qualified Data.Set as Set
import qualified Data.Text as Text

import ExchangeAlgebra.Algebra.Base (HasElementKeys, HatBase)
import ExchangeAlgebra.Algebra.Posting (Posting)

import qualified ExchangeAlgebra.Simulation.Cohort as Cohort
import ExchangeAlgebra.Simulation.Context (Entries, entriesPosting, sigma)
import ExchangeAlgebra.Simulation.Types (EvalError, invariant)

import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout ( AccountReaders
                                    , Reading(..)
                                    , productBalance
                                    , receivedOf )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction ( Trade(..)
                                        , consumption
                                        , importDelivery
                                        , sale )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation (priceOf)
import ExchangeAlgebra.Simulation.Template.Trade.Allocation (Allocation(..))
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ValidRoute
                               , dueCohorts
                               , fulfilEntry
                               , presentEntry
                               , routeCohorts
                               , routeCustomer
                               , routeGood
                               , routeKey
                               , supplierCohorts )
import ExchangeAlgebra.Simulation.Template.Trade.Roles ( Roles
                            , ForeignSupply(..)
                            , finalSectorsOf
                            , foreignSupplyOf )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , Price
                                , Quantity
                                , QuantityFloor
                                , SectorId
                                , aboveFloor )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys ( AccountAxes
                                , ContractAxes(..)
                                , ContractLedger
                                , Counterparties
                                , OwnerPartitioned
                                , Party
                                , dueOf
                                , partySector )

------------------------------------------------------------------
-- * Final-demand presentation
------------------------------------------------------------------

-- | This term's final demand for a supplier's good, presented on its final-demand routes
-- (Definitions 6.1.4 and 6.10).
--
-- For supplier @i@ with own good @g_i@ and each checked route @(i, f, g_i, Material)@, in the
-- given order:
--
-- > reads     Q_{f,i}(t)   the schedule's quantity of (f, g_i) at t (0 when it names none)
-- > computes  Q = aboveFloor theta Q_{f,i}(t)
-- > entries   'ExchangeAlgebra.Simulation.Template.Trade.Contract.presentEntry' Q on the route's cohort due t, when Q > 0
--
-- The quantities are the schedule evaluated at t
-- ('ExchangeAlgebra.Simulation.Template.Trade.Demand.finalDemandAt', which may fail and is the
-- stage's to check); the routes are the supplier's final-demand routes, each naming its final user
-- and the good. The first argument supplies the same additional coordinates for every new cohort in
-- this call. Pure and total; it reads no ledger. The entries are unchecked: one
-- 'ExchangeAlgebra.Simulation.Context.postContract' checks them in the routes' order and posts them
-- as one posting, the same posting as the checked presentations of the same cohorts joined in that
-- order.
demandPresentation :: forall c. ContractAxes c
                   => ContractRest c
                   -> QuantityFloor
                   -> ContractTerm c
                   -> Map (SectorId, Good) Quantity
                   -> [ValidRoute (ContractPurpose c)]
                   -> Entries (HatBase c)
demandPresentation extra floorQuantity term quantities routes =
  sigma presented $ \(route, quantity) -> presentEntry (routeKey route term extra) quantity
  where
    -- Positive schedule quantities, floored separately in the supplied route order.
    presented :: [(ValidRoute (ContractPurpose c), Quantity)]
    presented = [ (route, quantity)
                | route <- routes
                , let quantity = aboveFloor floorQuantity
                               $ Map.findWithDefault 0 (routeCustomer route, routeGood route)
                                                       quantities
                , quantity > 0 ]

------------------------------------------------------------------
-- * Sales
------------------------------------------------------------------

-- | How much of the supplier's own stock stays out of the allocation (Definition 6.15.5). The
-- model decides the quantity; the template only subtracts it from the supply.
data Withholding
  = WithholdNone       -- ^ Supply the whole non-negative stock, without computing a reserve.
  | Withhold !Quantity -- ^ Keep the reserve Res_i (finite, non-negative) out of the supply.

-- | The values one supplier's sales use, as the model's stage reads them from where the model
-- keeps them. Values, not projections: the record names no model type.
data Seller a p = Seller
  { -- | The checked roles: receiving accounts and the outside supplier, if any.
    sellerRoles      :: !Roles
  , -- | @i@: the supplier whose product stock is delivered, and the customer of imports.
    sellerSector     :: !(Party a)
  , -- | @g_i@: the good it sells.
    sellerGood       :: !Good
  , -- | @p_{g_i}@: the unit price of its good.
    sellerPrice      :: !Price
  , -- | @kappa_i@: the unit material cost of its good.
    sellerCost       :: !Price
  , -- | @theta@: a cohort delivery below it is not made.
    sellerFloor      :: !QuantityFloor
  , -- | How scarce stock is shared among (customer, use) (policy mouth t'Allocation').
    sellerAllocation :: !(Allocation (SectorId, p))
  , -- | The reserve kept out of the supply before allocation (Definition 6.15.5).
    sellerWithheld   :: !Withholding
  }

-- | The delivery @x@ of every cohort of the supplier's good due by the current term: its stock
-- shared by customer and use, then split over each customer's cohorts by earliest due date,
-- breaking ties by key (Definitions 6.2.1, 6.9.6 and 6.10).
--
-- > reads     R_{ij,u,tau}   open quantity of each cohort of (i, g_i) due by t, ascending key
-- >           S = max(0, Stock_i(t))   products of g_i held by i, Amount
-- >           Res_i                    the reserve 'sellerWithheld', when one is kept
-- > computes  D_{i,(j,u)} = sum_{tau <= t} R_{ij,u,tau}   added in ascending cohort order
-- >           s = S, or max(0, S - Res_i) with a reserve (Definition 6.15.5)
-- >           X_{i,(j,u)} = allocate(s, D_i)               policy mouth 'Allocation'
-- >           x_{ij,u,tau}   X_{i,(j,u)} split over the cohorts of (j, u), earliest due first,
-- >                          never above a cohort's R, then aboveFloor theta
--
-- Returns @(key, x)@ for every positive @x@, in ascending cohort order. A self cohort (the customer
-- is the supplier) is included; how it is booked is the caller's. Read time: the readers'
-- boundary. Pure and total.
dueDeliveries :: forall a c t e. (AccountAxes a, ContractLedger c, ContractTerm c ~ t)
              => Seller a (ContractPurpose c)
              -> Reading e t a c
              -> [(c, Quantity)]
dueDeliveries seller current = Map.toAscList $ Map.fromList
  [ (key, quantity)
  | split <- Map.elems splits
  , ((_, key), filled) <- Map.toAscList split
  , let quantity = aboveFloor (sellerFloor seller) filled
  , quantity > 0 ]
  where
    term :: t
    term = readTerm current

    -- Open cohorts of the own good, due by t, in ascending key order.
    due :: [(c, Quantity)]
    due = dueCohorts term
        [ (key, residual)
        | (key, residual) <- supplierCohorts (readContracts current)
                                           (partySector (sellerSector seller))
        , let good :: Good
              (_, _, good, _, _) = coordinates key
        , good == sellerGood seller ]

    -- D_i: add residuals by customer and use in the same cohort order.
    demand :: Map (SectorId, ContractPurpose c) Quantity
    demand = foldl' add Map.empty due

    -- Preserve the left-to-right Double addition used by the model.
    add :: Map (SectorId, ContractPurpose c) Quantity
        -> (c, Quantity)
        -> Map (SectorId, ContractPurpose c) Quantity
    add amounts (key, residual) =
      Map.insertWith (flip (+)) (customerAndPurpose key) residual amounts

    -- S: negative product balances contribute no supply; self input held in RawMaterials is not
    -- for sale (Definition 6.17.2).
    stock :: Quantity
    stock = max 0 $ productBalance current (sellerGood seller) (sellerSector seller)

    -- s: the stock without the reserve; S itself when no reserve is kept.
    supply :: Quantity
    supply = case sellerWithheld seller of
      WithholdNone      -> stock
      Withhold reserved -> max 0 (stock - reserved)

    -- X_{i,(j,u)}: the stock allocated to each customer and use.
    allocated :: Map (SectorId, ContractPurpose c) Quantity
    allocated = allocate (sellerAllocation seller) supply demand

    -- Contract lots at the same due date retain their own available quantity.
    buckets :: Map (SectorId, ContractPurpose c) (Map (t, c) Quantity)
    buckets = foldl' addCohort Map.empty due
      where
        addCohort :: Map (SectorId, ContractPurpose c) (Map (t, c) Quantity)
                  -> (c, Quantity)
                  -> Map (SectorId, ContractPurpose c) (Map (t, c) Quantity)
        addCohort groups (key, residual) =
          Map.alter (Just . Map.insert (dueOf key, key) residual . fromMaybe Map.empty)
                    (customerAndPurpose key)
                    groups

    -- Only groups with both an allocation and due cohorts contribute deliveries.
    -- Split each allocation once, in due-date order and then by complete key.
    splits :: Map (SectorId, ContractPurpose c) (Map (t, c) Quantity)
    splits = Map.intersectionWith split allocated buckets
      where
        split :: Quantity -> Map (t, c) Quantity -> Map (t, c) Quantity
        split requested bucket = case Map.lookupMax bucket of
          Nothing          -> Map.empty
          Just (cutoff, _) -> Cohort.fifoSplit cutoff requested bucket

    -- Allocation groups all lots with the same customer and purpose.
    customerAndPurpose :: c -> (SectorId, ContractPurpose c)
    customerAndPurpose key = (customer, purpose)
      where
        customer :: SectorId
        purpose :: ContractPurpose c
        (_, customer, _, purpose, _) = coordinates key

-- | The standard ledger posting of one cohort delivered to another sector:
-- 'sale' on the cohort's route (the supplier, the cohort's
-- customer and use, @g_i@ at @p_{g_i}@) with @kappa_i@.
-- 'ExchangeAlgebra.Simulation.Context.entriesPosting' checks the entries in order.
--
-- Preconditions: the cohort is the seller's, so its supplier is the sector of 'sellerSector'
-- and its good is 'sellerGood'. Its route is domestic supply to another sector with a concrete
-- use, as for a route checked at setup
-- ('ExchangeAlgebra.Simulation.Template.Trade.Roles.classifyRoute'). The first argument resolves
-- both parties with sectors matching the key. Its supplier's Products Amount key of 'sellerGood'
-- must equal the key at 'sellerSector' that 'dueDeliveries' reads. The model supplies its own
-- booking for self cohorts to 'salesPostings'. Failure: the first entry outside the posting domain
-- fails with 'ExchangeAlgebra.Simulation.Types.EvalPosted'.
cohortSale :: forall a c. (AccountAxes a, HasElementKeys a, ContractAxes c)
           => Counterparties c a
           -> Seller a (ContractPurpose c)
           -> (c, Quantity)
           -> Either EvalError (Posting Double (HatBase a))
cohortSale parties seller (key, quantity) =
  entriesPosting $ sale trade (sellerCost seller) quantity
  where
    -- The caller has checked the cohort's domestic, non-self route.
    trade :: Trade a (ContractPurpose c)
    trade = Trade { tradeRoles    = sellerRoles seller
                  , tradeSupplier = supplier
                  , tradeCustomer = customer
                  , tradeGood     = sellerGood seller
                  , tradePurpose  = purpose
                  , tradePrice    = sellerPrice seller }

    supplier, customer :: Party a
    (supplier, customer) = parties key

    purpose :: ContractPurpose c
    (_, _, _, purpose, _) = coordinates key

-- | One supplier's sales of a term as two checked postings, the ledger's and the contracts', which
-- the stage posts once each (Definitions 6.1.3, 6.2.1, 6.9.1, 6.10 and 6.14.4).
--
-- The cohorts are 'dueDeliveries' of the supplier and the cohorts of the outside supplier @w@ due
-- by the current term whose customer is the supplier, each delivered in full (outside the
-- allocation and the floor) at the price of its good in the reading's price table; there are none
-- without an outside supplier. A missing import price is an invariant failure: the model must
-- reject unpriced initial import cohorts in its run check. Both lists ascend by cohort key.
--
-- Checks, in this order, the first failure deciding: the fulfilment of every delivered cohort, the
-- ledger posting of every delivered cohort, the price of every import cohort, the fulfilment of
-- every import cohort, and the ledger posting of every import cohort
-- ('importDelivery', checked by 'ExchangeAlgebra.Simulation.Context.entriesPosting').
-- The result joins per-cohort postings in cohort order, each part closed by 'mempty', the
-- delivered part before the imported part:
--
-- > ledger     (s_1 <> (... <> (s_n <> mempty))) <> (m_1 <> (... <> (m_k <> mempty)))
-- > contracts  (f_1 <> (... <> (f_n <> mempty))) <> (g_1 <> (... <> (g_k <> mempty)))
--
-- The first argument resolves the parties of an imported cohort, with sectors matching its key.
-- The second argument books one delivered cohort: 'cohortSale' for a model without self supply, or
-- the model's own booking (its entries for a self cohort, 'cohortSale' otherwise).
-- That callback only supplies the accounting posting. This function fulfils each cohort once.
--
-- Read time: the readers' boundary. Failure: the first value outside the posting domain, with the
-- error of the check that met it; the stage adds its coordinates.
salesPostings :: forall a c t e.
                 (AccountAxes a, HasElementKeys a, ContractLedger c, ContractTerm c ~ t)
              => Counterparties c a
              -> ((c, Quantity) -> Either EvalError (Posting Double (HatBase a)))
              -> Seller a (ContractPurpose c)
              -> Reading e t a c
              -> Either EvalError (Posting Double (HatBase a), Posting Double (HatBase c))
salesPostings parties book seller current = do
  fulfilled        <- fmap mconcat $ traverse fulfilDelivery deliveries
  contractSales    <- fmap mconcat $ traverse book deliveries
  importsPriced    <- traverse priceImport importsDue
  importsFulfilled <- fmap mconcat $ traverse fulfilImport importsPriced
  importSales      <- fmap mconcat $ traverse bookImport importsPriced
  pure (contractSales <> importSales, fulfilled <> importsFulfilled)
  where
    deliveries :: [(c, Quantity)]
    deliveries = dueDeliveries seller current

    -- Imports are delivered in full, without the domestic allocation or floor.
    importsDue :: [(c, Quantity)]
    importsDue = case foreignSupplyOf (sellerRoles seller) of
      Nothing      -> []
      Just outside -> dueCohorts (readTerm current)
        [ (key, residual)
        | (key, residual) <- routeCohorts (readContracts current)
                                          (fsSupplier outside)
                                           (partySector (sellerSector seller))
        , let good :: Good
              (_, _, good, _, _) = coordinates key
        , good `Set.member` fsGoods outside ]

    -- Attach each import's price; run validation must have resolved every imported good.
    priceImport :: (c, Quantity) -> Either EvalError (c, Quantity, Price)
    priceImport (key, quantity) = case priceOf (readPrices current) good of
      Nothing    -> invariant $ "salesPostings: missing import price for " <> Text.pack (show good)
      Just price -> Right (key, quantity, price)
      where
        good :: Good
        (_, _, good, _, _) = coordinates key

    -- Check one domestic fulfilment before any domestic sale.
    fulfilDelivery :: (c, Quantity) -> Either EvalError (Posting Double (HatBase c))
    fulfilDelivery (key, quantity) = entriesPosting (fulfilEntry key quantity)

    -- Check imports only after all domestic sales have succeeded.
    fulfilImport :: (c, Quantity, Price) -> Either EvalError (Posting Double (HatBase c))
    fulfilImport (key, quantity, _) = entriesPosting (fulfilEntry key quantity)

    -- One standard import posting in cohort order.
    bookImport :: (c, Quantity, Price) -> Either EvalError (Posting Double (HatBase a))
    bookImport (key, quantity, price) = entriesPosting $ importDelivery trade quantity
      where
        -- The outside supplier delivers this priced cohort to the selling industry.
        trade :: Trade a (ContractPurpose c)
        trade = Trade { tradeRoles    = sellerRoles seller
                      , tradeSupplier = supplier
                      , tradeCustomer = customer
                      , tradeGood     = good
                      , tradePurpose  = purpose
                      , tradePrice    = price }

        supplier, customer :: Party a
        (supplier, customer) = parties key

        good :: Good
        purpose :: ContractPurpose c
        (_, _, good, purpose, _) = coordinates key

------------------------------------------------------------------
-- * Consumption
------------------------------------------------------------------

-- | The consumption of a supplier's good by every final user, of what each received under the
-- given event of the term (Definitions 6.9.2 and 6.10).
--
-- For supplier @i@ with own good @g_i@ and each final user @f@ of the roles, ascending:
--
-- > reads     X = X_{g_i,f}(t)   'ExchangeAlgebra.Simulation.Template.FixedPrice.Readout.receivedOf' under the event, Amount
-- >           p                  the price of g_i
-- > posts     when X > 0: 'ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction.consumption' (f, g_i, p) X, checked
--
-- Returns the per-user postings joined in ascending user order, @P_1 <> (... <> (P_n <> mempty))@;
-- a user who received nothing adds none. @X@ is a readout clipped at zero, so the test @X > 0@
-- skips only zero. Read time: the readers' boundary; the term is the readers' current term.
-- Failure: the first entry outside the posting domain.
consumptionPosting :: forall a e t. OwnerPartitioned a
                   => (SectorId -> Party a)
                   -> Roles
                   -> AccountReaders e t a
                   -> e
                   -> t
                   -> Good
                   -> Price
                   -> Either EvalError (Posting Double (HatBase a))
consumptionPosting partyOf roles ledger event term good price =
  fmap mconcat (traverse consume finalSectors)
  where
    -- The final users are booked in ascending sector order.
    finalSectors :: [SectorId]
    finalSectors = Set.toAscList (finalSectorsOf roles)

    -- Consume only what this final user received in the selected event at t.
    consume :: SectorId -> Either EvalError (Posting Double (HatBase a))
    consume final
      | quantity > 0 = entriesPosting $ consumption party
                                                    good
                                                    price
                                                    quantity
      | otherwise    = Right mempty
      where
        party :: Party a
        party = partyOf final

        quantity :: Quantity
        quantity = receivedOf ledger
                              event
                              term
                              good
                              party
