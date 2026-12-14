{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Root of the fixed-price input-output template: what it is, how it is layered over the core, and
-- the model-facing part a model on the template starts from.
--
-- = Idea
--
-- The template supplies the standard production, trade, and inventory rules of a fixed-price
-- input-output model. Models identify agents by sector. Each party selects its own accounts, and
-- contract keys retain the model's extra coordinates from issue through delivery or rollover.
--
-- = Layers
--
-- "ExchangeAlgebra.Simulation.Template.Vocabulary.Keys" describes the accounts and contracts.
-- Production technologies use this vocabulary, trade and inventory use the technologies, and
-- fixed-price transactions and readouts combine them. The template uses the generic evaluator in
-- "ExchangeAlgebra.Simulation".
--
-- = References to the formalization
--
-- Citations such as @(Definition 6.15.4)@ in the template modules refer to the mathematical
-- formalization that this package implements. It is not yet public. After the first release of
-- this package, the definitions will be published as a chapter of the ExchangeAlgebra manual (see
-- "ExchangeAlgebra.Simulation", section References to the formalization).
--
-- = This module
--
-- The template's constraint on a model ('IOModel'), its producers, the standard ways to obtain a
-- coefficient table (re-exported from
-- "ExchangeAlgebra.Simulation.Template.InputOutput.CoefficientTable"), the roles of the sectors and
-- route classification (from "ExchangeAlgebra.Simulation.Template.Trade.Roles"), the final-demand
-- schedule (re-exported from "ExchangeAlgebra.Simulation.Template.Trade.Demand"), the standard
-- technologies and allocations (re-exported from
-- "ExchangeAlgebra.Simulation.Template.InputOutput.Technology" and
-- "ExchangeAlgebra.Simulation.Template.Trade.Allocation"), the reading of a frozen view, the
-- standard production reading and entries, the standard transactions (re-exported from
-- @ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction@), the computations of the market
-- stages (re-exported from @ExchangeAlgebra.Simulation.Template.FixedPrice.Market@), and the
-- firm-level observation.
--
-- The template provides no stage. A model writes one stage per event; the stage reads its values
-- where the model keeps them ('ExchangeAlgebra.Simulation.Context.own',
-- 'ExchangeAlgebra.Simulation.Context.param', the readers) and calls the template's functions with
-- them.
--
-- Layer: template. This module defines the model-facing template API.
--
-- Reading order: 'IOModel', 'producers', the coefficient tables, the roles and routes, the final
-- demand, the standard policies, 'readingOf', 'producible' and 'output' with their variants
-- 'producibleFrom' and 'outputFrom' and the classified 'decideProduction', the standard
-- transactions, the market stages, then 'observeFirms'.
module ExchangeAlgebra.Simulation.Template.FixedPriceIO
  ( -- * Template constraint
    IOModel
    -- * Account and contract keys
  , AccountAxes(..)
  , OwnerPartitioned
  , Party(..)
  , located
  , at
  , money
  , ContractAxes(..)
  , RoutePartitioned
  , ContractLedger
  , dueOf
  , withDue
  , Counterparties
    -- * Producers
  , producers
    -- * Coefficient tables
  , TableError(..)
  , coefficientsFromRows
  , DropThreshold
  , RandomTable
  , randomTable
  , randomCoefficients
  , productive
    -- * Roles and routes
  , ForeignSupply(..)
  , Roles
  , RoleError(..)
  , mkRoles
  , finalSectorsOf
  , foreignSupplyOf
  , importedGoodsOf
  , goodSuppliers
  , checkInputGoods
  , checkNetworkRoles
  , Supply(..)
  , RouteError(..)
  , classifyRoute
  , receivingAccount
    -- * Final demand
  , FinalDemand(..)
  , DemandError(..)
  , checkFinalDemand
  , checkDemandTerms
  , finalDemandAt
    -- * Standard technologies and allocations
  , SelfInputStock(..)
  , unconstrained
  , leontief
  , unbounded
  , proportional
  , priorityProportional
    -- * Reading a frozen view
  , readingOf
    -- * Standard production
  , producible
  , output
  , producibleFrom
  , outputFrom
  , ProductionBound(..)
  , ProductionDecision(..)
  , decideProduction
    -- * Standard transactions
  , Trade(..)
  , sale
  , importDelivery
  , consumption
  , openingStock
  , openingMaterials
  , openingCash
  , openingCapital
    -- * Market stage computations
  , demandPresentation
  , Withholding(..)
  , Seller(..)
  , dueDeliveries
  , cohortSale
  , salesPostings
  , consumptionPosting
    -- * Standard observation
  , observeFirms
  ) where

import qualified Data.Text as Text
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import ExchangeAlgebra.Algebra.Base (BaseClass, CountUnit(..), HatBase)
import ExchangeAlgebra.Algebra.Posting (PostSide(..))

import ExchangeAlgebra.Simulation.Context ( Agent
                        , Ctx
                        , Entries
                        , Side(..)
                        , Sided(..)
                        , (.@)
                        , accounts
                        , checked
                        , contracts
                        , failWith
                        , me
                        , now
                        , sigma )
import ExchangeAlgebra.Simulation.Eval (Sig)
import ExchangeAlgebra.Simulation.Model (Observation, When, observeAgents)
import ExchangeAlgebra.Simulation.Random (Label)
import ExchangeAlgebra.Simulation.Types ( ModelSig(..)
                      , NoteT
                      , Readers(..)
                      , Signed(..)
                      , named)

import ExchangeAlgebra.Simulation.Template.InputOutput.CoefficientTable ( DropThreshold
                                             , RandomTable
                                             , TableError(..)
                                             , coefficientsFromRows
                                             , productive
                                             , randomCoefficients
                                             , randomTable)
import ExchangeAlgebra.Simulation.Template.Trade.Allocation ( priorityProportional, proportional
                                                            , unbounded )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys
import ExchangeAlgebra.Simulation.Template.Trade.Demand ( DemandError(..)
                             , FinalDemand(..)
                             , checkDemandTerms
                             , checkFinalDemand
                             , finalDemandAt)
import ExchangeAlgebra.Simulation.Template.FixedPrice.Market ( Seller(..)
                                  , Withholding(..)
                                  , cohortSale
                                  , consumptionPosting
                                  , demandPresentation
                                  , dueDeliveries
                                  , salesPostings )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (ProductMap, productEntries)
import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout (FlowEvents, Reading(..))
import ExchangeAlgebra.Simulation.Template.Trade.Roles ( ForeignSupply(..)
                            , RoleError(..)
                            , RouteError(..)
                            , Roles
                            , Supply(..)
                            , checkInputGoods
                            , checkNetworkRoles
                            , classifyRoute
                            , finalSectorsOf
                            , foreignSupplyOf
                            , goodSuppliers
                            , importedGoodsOf
                            , mkRoles
                            , receivingAccount)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Capacity(..)
                                       , InputStock
                                       , SelfInputStock(..)
                                       , Technology(..)
                                       , TechnologyPolicy(..)
                                       , inputRequirements
                                       , inputTitle
                                       , inputStock
                                       , leontief
                                       , requirementGood
                                       , unconstrained)
import ExchangeAlgebra.Simulation.Template.FixedPrice.Transaction ( Trade(..)
                                       , consumption
                                       , importDelivery
                                       , openingCapital
                                       , openingCash
                                       , openingMaterials
                                       , openingStock
                                       , sale)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , Quantity
                                , QuantityFloor
                                , SectorId
                                , aboveFloor)
import ExchangeAlgebra.Simulation.Template.InputOutput.Capital (EquipmentCapacity(..))
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation (PriceTable)

------------------------------------------------------------------
-- * Template constraint
------------------------------------------------------------------

-- | A model on the template: the core constraints plus the template's account base and
-- sector key. The model chooses its period and event types.
-- Parts that read contracts also specify the key of the contract ledger.
type IOModel m a = ( Sig m, KeyT m ~ SectorId
                   , BaseT m ~ HatBase a, AccountAxes a )

------------------------------------------------------------------
-- * Producers
------------------------------------------------------------------

-- | Every producing sector of a validated product map and the good it produces, in sector order.
-- Total: the map guarantees one good per producing sector. The sector is the agent key; the good
-- goes into the model's per-agent endogenous parameters (the type
-- t'ExchangeAlgebra.Simulation.Types.AgentParamsT').
producers :: ProductMap -> Map SectorId Good
producers products = Map.fromList (productEntries products)

------------------------------------------------------------------
-- * Reading a frozen view
------------------------------------------------------------------

-- | The t'Reading' of the frozen view the action reads: the model's price table and the events of
-- its standard flows, with the context's term and both ledgers' readouts
-- ('ExchangeAlgebra.Simulation.Context.now', 'ExchangeAlgebra.Simulation.Context.accounts',
-- 'ExchangeAlgebra.Simulation.Context.contracts'). It builds the existing t'Reading' and adds
-- nothing to it; a model whose prices change in a run reads them where it keeps them and passes
-- them here.
--
-- Read time: that of the context it runs in (see "ExchangeAlgebra.Simulation.Context"); the same in
-- a stage (the type t'ExchangeAlgebra.Simulation.Context.Act') and in a derivation or record rule
-- (the type t'ExchangeAlgebra.Simulation.Context.Look'). Total.
readingOf :: (Monoid o, BaseT m ~ HatBase a, CBaseT m ~ HatBase c)
          => PriceTable
          -> FlowEvents (EventT m)
          -> Ctx s o m (Reading (EventT m) (TermT m) a c)
readingOf prices events = do
  term    <- now
  ledger  <- accounts
  cohorts <- contracts
  pure Reading { readPrices    = prices
               , readTerm      = term
               , readLedger    = ledger
               , readContracts = cohorts
               , readEvents    = events }

------------------------------------------------------------------
-- * Standard production
------------------------------------------------------------------

-- | Output of the agent this term: @min(plan, capacity)@, where the policy's capacity reads the
-- agent's input balances from the frozen view (Definitions 6.3.2 and 6.3.3). An unconstrained
-- technology returns the plan.
--
-- > reads     M_gi   balance of each input g held by i, in the account 'inputTitle' selects
-- >                  (own good: Products or RawMaterials by 'SelfInputStock', others: RawMaterials)
-- > computes  q = min(plan, PV_i),  PV_i = capacity(M_.i)   policy mouth 'TechnologyPolicy'
--
-- The first argument resolves the acting sector to the t'Party' whose accounts hold its inputs.
-- The party selects the owner and the extra coordinates for each account. The model also passes
-- the agent's own good and its choice of self-input account. Read time: the view the action
-- reads (see "ExchangeAlgebra.Simulation.Context"). Failure: a readout outside the numeric domain
-- fails the action ('ExchangeAlgebra.Simulation.Context.checked').
producible :: (AccountAxes a, Monoid o, KeyT m ~ SectorId, BaseT m ~ HatBase a)
           => (SectorId -> Party a)
           -> TechnologyPolicy a
           -> SelfInputStock
           -> Good
           -> Quantity
           -> Ctx (Agent (KeyT m) p r) o m Quantity
producible partyFor policy stock ownGood plan = do
  sector <- me
  let holder = partyFor sector
  ledger <- accounts

  -- The policy's positive input requirements, in ascending good order.
  requirements <- case inputRequirements (coefficients policy) sector of
    Left problem -> failWith ("producible: invalid input requirement: " <> Text.pack (show problem))
    Right values -> pure values

  -- M_gi: the signed Amount balance of each required good at this frozen view.
  stocks <- traverse
    (\requirement ->
      let good = requirementGood requirement

          -- M_gi: the signed Amount balance before Production commits.
          balance :: Quantity
          balance = getSigned
                  $ readNet ledger
                  $ at holder
                       (inputTitle stock good ownGood)
                       good
                       Amount
      in checked (named "producible" (inputStock requirement balance)))
    requirements

  pure $ case capacity policy stocks of
    Finite limit _ -> min plan limit
    Unbounded      -> plan

-- | The production entries for @q@ units, @q J_i@ in ExchangeAlgebra notation, from the
-- policy's unit recipe,
-- with the self input taken from the account 'SelfInputStock' names (Definition 6.17.2 (ii)):
--
-- > q <Products, g_i, i, Amount> + q c_ii ^<title(g_i,g_i), g_i, i, Amount>
-- >   + sum_{g /= g_i} q c_gi ^<RawMaterials, g, i, Amount>
--
-- Unchecked until posted ('ExchangeAlgebra.Simulation.Context.post'), in the recipe's order.
output :: BaseClass a
       => TechnologyPolicy a
       -> SelfInputStock
       -> Party a
       -> Good
       -> Quantity
       -> Entries (HatBase a)
output policy stock party ownGood quantity = case recipe policy
                                                          stock
                                                          party
                                                          ownGood of
  Technology unit -> sigma unit $ \(side, factor, base) ->
    factor * quantity .@ case side of
      NotSide -> Not :< base
      HatSide -> Hat :< base

-- | 'producible' for a model that resolved its input requirements once: the output from the input
-- stocks the stage already read, @min(plan, capacity)@ (Definitions 6.3.2 and 6.3.3). An
-- unconstrained technology returns the plan.
--
-- > computes  q = min(plan, PV_i),  PV_i = capacity(M_.i)   policy mouth 'TechnologyPolicy'
--
-- The stocks are M_.i of the resolved requirements in their order, read with
-- 'ExchangeAlgebra.Simulation.Template.FixedPrice.Readout.inputStockOf' or the model's own reader,
-- so a failed reading is reported under the reader's name. The caller applies
-- 'ExchangeAlgebra.Simulation.Template.Vocabulary.Axes.aboveFloor' and tests that q is positive
-- before posting. Pure and total.
producibleFrom :: TechnologyPolicy a -> [InputStock] -> Quantity -> Quantity
producibleFrom policy stocks plan = case capacity policy stocks of
  Finite limit _ -> min plan limit
  Unbounded      -> plan

-- | What set a sector's output before the quantity floor (Definition 6.16.3).
data ProductionBound
  = BoundByPlan                -- ^ q_raw = Plan_i: the plan, also when a capacity equals it.
  | BoundByMaterial !Good      -- ^ q_raw = PV_i < Plan_i; the binding input good.
  | BoundByEquipment !SectorId -- ^ q_raw = CAP_i < min(Plan_i, PV_i); the binding supplier.
  deriving stock (Eq, Show)

-- | A sector's output decision with what set it (Definition 6.16.3). The classification reads
-- q_raw, before the quantity floor, so a floored output keeps the constraint that set q_raw.
data ProductionDecision = ProductionDecision
  { pdRaw       :: !Quantity          -- ^ q_raw = min(Plan_i, PV_i, CAP_i).
  , pdOutput    :: !Quantity          -- ^ Prod_i: q_raw, or 0 below the quantity floor.
  , pdBound     :: !ProductionBound   -- ^ Which of Plan_i, PV_i, CAP_i equals q_raw first.
  , pdFloored   :: !Bool              -- ^ The floor fired: q_raw > 0 and Prod_i = 0.
  , pdMaterial  :: !Capacity          -- ^ PV_i, the material capacity the decision read.
  , pdEquipment :: !EquipmentCapacity -- ^ CAP_i, the equipment capacity the decision read.
  }
  deriving stock (Eq, Show)

-- | The output from the plan, the material capacity and the equipment capacity, classified
-- (Definitions 6.3.2, 6.9.6 and 6.16.3). The material capacity is the technology's value for the
-- stocks the stage read ('ExchangeAlgebra.Simulation.Template.InputOutput.Technology.capacity');
-- the equipment capacity is
-- 'ExchangeAlgebra.Simulation.Template.InputOutput.Capital.equipmentCapacity' of the opening
-- equipment, 'EquipmentUnbounded' without required equipment. With an unbounded equipment capacity,
-- 'pdRaw' is the value of 'producibleFrom' for the same stocks and plan, bit for bit. Ties go to
-- the plan, then to the material. Pure and total.
--
-- > computes  q_raw  = min(Plan_i, PV_i, CAP_i)
-- >           Prod_i = q_raw when q_raw >= theta, else 0
-- >           bound  = plan if q_raw = Plan_i, material if q_raw = PV_i, equipment otherwise
decideProduction :: QuantityFloor
                 -> Quantity
                 -> Capacity
                 -> EquipmentCapacity
                 -> ProductionDecision
decideProduction floor' plan material equipment = ProductionDecision
  { pdRaw       = raw
  , pdOutput    = produced
  , pdBound     = bound
  , pdFloored   = raw > 0 && produced == 0
  , pdMaterial  = material
  , pdEquipment = equipment }
  where
    -- min(Plan_i, PV_i): the expression of 'producibleFrom', so the default path keeps its bits.
    planned :: Quantity
    planned = case material of
      Finite limit _ -> min plan limit
      Unbounded      -> plan

    -- q_raw = min(Plan_i, PV_i, CAP_i).
    raw :: Quantity
    raw = case equipment of
      EquipmentBound limit _ -> min planned limit
      EquipmentUnbounded     -> planned

    -- Prod_i: q_raw, or 0 below the quantity floor.
    produced :: Quantity
    produced = aboveFloor floor' raw

    -- The first of Plan_i, PV_i, CAP_i that equals q_raw. The last guard is reached only by a
    -- NaN plan without any finite capacity, which is classified as the plan.
    bound :: ProductionBound
    bound
      | raw == plan                                 = BoundByPlan
      | Finite limit good <- material, raw == limit = BoundByMaterial good
      | EquipmentBound _ supplier <- equipment      = BoundByEquipment supplier
      | otherwise                                   = BoundByPlan

-- | 'output' from a recipe resolved once: the entries of @q@ units of the unit technology, @q J_i@,
-- in the recipe's order, each value the factor times @q@. Unchecked until posted
-- ('ExchangeAlgebra.Simulation.Context.post'); posted once, they make the same posting as
-- 'ExchangeAlgebra.Simulation.Template.InputOutput.Technology.produce' of the same quantity and
-- recipe.
outputFrom :: BaseClass a => Technology (HatBase a) -> Quantity -> Entries (HatBase a)
outputFrom (Technology unit) quantity = sigma unit $ \(side, factor, base) ->
  factor * quantity .@ case side of
    NotSide -> Not :< base
    HatSide -> Hat :< base

------------------------------------------------------------------
-- * Standard observation
------------------------------------------------------------------

-- | 'ExchangeAlgebra.Simulation.Model.observeAgents' in the template's words: one row per producer
-- at the point, the value the function reads for that producer (its sector and its endogenous
-- parameters, the own good among them) from the frozen accounting readouts. \"Firm\" is the
-- template's vocabulary, so the core keeps the agent name.
observeFirms :: (Sig m, KeyT m ~ SectorId, BaseT m ~ HatBase a)
             => When (EventT m)
             -> Label
             -> (SectorId -> AgentParamsT m -> Readers (NoteT m) (HatBase a) -> Double)
             -> Observation m
observeFirms = observeAgents
