{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeFamilies #-}

-- | The contract example of the fixed-price input-output template: one model whose producers
-- order fixed quantities on contracts, present final demand, sell their stock across the due
-- cohorts, produce, and let the final users consume what they bought. Not part of the public
-- library; the example executable and the tests compile this module.
--
-- The model is written against the template and the generic layer only. Its two examples differ
-- in their input alone: 'closedInput' has no outside supplier and no import coefficients,
-- 'openInput' has the outside supplier @w@ and its import coefficients.
-- With no outside supplier the roles name none, so no order, opening contract, price, or sale
-- reaches @w@: the import part of the sales computation is empty.
--
-- Every stage reads its values where the model keeps them ('own' for a producer's resolved
-- values, 'param' for the economy's) and passes them to the template's computations.
--
-- Reading order: 'Event', the inputs and their two examples, 'economySetup', the stages in event
-- order, then 'firmSeries'.
module ContractEconomy
  ( -- * Events and values
    Event(..)
  , Input(..)
  , SetupError(..)
  , Economy(..)
  , Firm(..)
  , ContractEconomy
    -- * The two examples
  , closedInput
  , openInput
    -- * Initialization
  , economySetup
    -- * Stages
  , reading
  , presentStage
  , salesStage
  , productionStage
  , orderStage
  , consumptionStage
    -- * Observation
  , firmSeries
  ) where

import Control.DeepSeq (NFData)
import Control.Monad (unless, when)
import Data.Bifunctor (first)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra.Base (CountUnit(..))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))

import ExchangeAlgebra.Simulation.Context ( Act
                        , Ctx
                        , Entries
                        , (.+)
                        , accounts
                        , atStart
                        , checked
                        , fromEval
                        , me
                        , now
                        , openWith
                        , own
                        , param
                        , post
                        , postContract
                        , postContractPosting
                        , postPosting
                        , sigma
                        , stage )
import ExchangeAlgebra.Simulation.Eval (Setup(..))
import ExchangeAlgebra.Simulation.Model ( ModelSig(..)
                      , Observation
                      , When(..) )
import ExchangeAlgebra.Simulation.Types ( KitEvent(..)
                      , NoteT
                      , Readers(..)
                      , Signed(..)
                      , Term
                      , TimeAxis(..) )

import qualified ExchangeAlgebra.Simulation.Template.Vocabulary.Keys as Keys
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountKey)
import ExchangeAlgebra.Simulation.Template.Trade.Contract (ContractKey, ckSupplier, ckCustomer)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( DemandError
                             , FinalDemand(..)
                             , ForeignSupply(..)
                             , RoleError
                             , RouteError
                             , Roles
                             , Seller(..)
                             , Supply(..)
                             , TableError
                             , Withholding(..)
                             , checkDemandTerms
                             , checkFinalDemand
                             , checkInputGoods
                             , classifyRoute
                             , coefficientsFromRows
                             , cohortSale
                             , consumptionPosting
                             , demandPresentation
                             , finalDemandAt
                             , finalSectorsOf
                             , goodSuppliers
                             , importedGoodsOf
                             , leontief
                             , mkRoles
                             , observeFirms
                             , openingCash
                             , openingStock
                             , outputFrom
                             , producers
                             , producibleFrom
                             , proportional
                             , readingOf
                             , salesPostings )
import ExchangeAlgebra.Simulation.Template.Trade.Allocation (Allocation)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                , Good(..)
                                , InputCoefficient
                                , Price
                                , Quantity
                                , QuantityFloor
                                , SectorId(..)
                                , aboveFloor
                                , finiteNonNegative )
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractBase
                               , ContractError
                               , Purpose(..)
                               , ValidRoute
                               , issueEntry
                               , mkValidRoute
                               , routeKey )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductError
                                   , identityProducts
                                   , ownerOf
                                   , producedGoods )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout ( FlowEvents(..)
                                   , Reading
                                   , inputStockOf )
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients(..)
                                       , InputRequirement
                                       , SelfInputStock(..)
                                       , Technology
                                       , TechnologyError
                                       , TechnologyPolicy(..)
                                       , inputRequirements
                                       , inputsOf
                                       , mkCoefficients )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation ( CostTable
                                     , PriceTable
                                     , ValuationError
                                     , mkCostTable
                                     , mkPriceTable
                                     , priceOf )
import qualified ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation as Valuation (unitCost)

------------------------------------------------------------------
-- * Events and values
------------------------------------------------------------------

-- | Events in execution order.
data Event
  = Present -- ^ Each producer presents this term's final demand for its good on contracts.
  | Sell    -- ^ Each producer sells its stock across the cohorts due; it receives its imports.
  | Produce -- ^ Each producer produces its plan, cut to what its inputs allow.
  | Order   -- ^ Each producer orders its fixed quantities for the next term.
  | Consume -- ^ Each final user consumes what it bought in Sell.
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | The events whose flows the template's readouts read. The model has no capital, so no readout
-- of depreciation is called; the field names an event because the record requires one.
flows :: FlowEvents Event
flows = FlowEvents { productionEvents  = [Produce]
                   , salesEvent        = Sell
                   , orderEvent        = Order
                   , depreciationEvent = Consume }

-- | Initialization parameters: every value given from outside. Only 'economySetup' reads it. The
-- closed and the open example differ in 'outside' and 'importRows' only.
data Input = Input
  { producerCount :: !Int                                  -- ^ Producers 1 to n.
  , outside       :: !(Maybe ForeignSupply)                -- ^ w and G^m, if any.
  , domesticRows  :: ![[InputCoefficient]]                 -- ^ Domestic table, producer order.
  , importRows    :: ![(Good, SectorId, InputCoefficient)] -- ^ Import coefficients m_gi.
  , finalDemand   :: !(FinalDemand Term)                   -- ^ F, base levels, and additions.
  , steadyOutput  :: !Quantity                             -- ^ SP: plan, and the order base.
  , initialStock  :: !Quantity                             -- ^ Opening stock of each own good.
  , initialCash   :: !Quantity                             -- ^ Opening cash of each producer.
  , unitPrice     :: !Price                                -- ^ p: price of every good.
  , floorOf       :: !QuantityFloor                        -- ^ theta.
  , technologyFor :: Coefficients -> TechnologyPolicy AccountKey      -- ^ Technology on the table.
  , allocationOf  :: Allocation (SectorId, Purpose)        -- ^ Sharing of scarce stock.
  }

-- | Why an input was rejected.
data SetupError
  = NoProducer
    -- ^ The producer count is not positive.
  | InvalidFloor QuantityFloor
    -- ^ The floor is not finite and non-negative.
  | InvalidSteadyOutput Quantity
    -- ^ The planned output SP is not finite and non-negative.
  | ProductsRejected ProductError
    -- ^ The producers' identifiers.
  | DemandRejected (DemandError Term)
    -- ^ The final-demand schedule.
  | RolesRejected RoleError
    -- ^ The roles (F from the schedule) or the table's goods.
  | TableRejected TableError
    -- ^ The domestic rows.
  | ImportsRejected TechnologyError
    -- ^ The merged table with the import rows.
  | RequirementRejected TechnologyError
    -- ^ An input requirement of the technology.
  | ValuationRejected ValuationError
    -- ^ The price p, or a unit cost that cannot be solved on the merged table.
  | MissingUnitCost SectorId
    -- ^ A producer without a solved unit cost.
  | MissingPrice Good
    -- ^ A producer's good without a price.
  | NoSoleSupplier Good
    -- ^ A demanded or used good without exactly one supplier.
  | RouteRejected SectorId SectorId Good RouteError
    -- ^ A route (supplier, customer, good) that breaks the roles.
  | ContractRejected SectorId SectorId Good ContractError
    -- ^ A route that cannot carry a contract cohort.
  deriving stock (Show)

-- | Endogenous parameters of the whole model.
data Economy = Economy
  { roles      :: !Roles                            -- ^ The checked roles.
  , demand     :: !(FinalDemand Term)               -- ^ The checked final-demand schedule.
  , prices     :: !PriceTable                       -- ^ p of every good, for the reading.
  , steady     :: !Quantity                         -- ^ SP: planned output per term.
  , theta      :: !QuantityFloor                    -- ^ The smallest transacted quantity.
    -- | Production technology on the table.
  , technology :: !(TechnologyPolicy AccountKey)
  , allocation :: !(Allocation (SectorId, Purpose)) -- ^ Sharing of scarce stock.
  }

-- | Endogenous parameters of one producer, resolved once at setup.
data Firm = Firm
  { ownGood     :: !Good                       -- ^ g_i.
  , ownPrice    :: !Price                      -- ^ p_{g_i}.
  , unitCost    :: !Price                      -- ^ kappa_i ('mkCostTable').
  , inputs      :: ![InputRequirement]         -- ^ c_gi > 0 of the technology, ascending good.
  , ownRecipe   :: !(Technology AccountBase)   -- ^ J_i, the unit production entries.
  , orders      :: ![(ValidRoute Purpose, Quantity)] -- ^ Fixed order c_gi SP per purchase route.
  , finalRoutes :: ![ValidRoute Purpose]       -- ^ (i, f, g_i, Material) for every f in F.
  }

-- | Marker of the contract example.
data ContractEconomy

-- | Eight type bindings and three methods; every other part takes the library's defaults. The
-- run check rejects a final-demand addition outside the run's terms.
instance ModelSig ContractEconomy where
  type EventT       ContractEconomy = Event
  type KeyT         ContractEconomy = SectorId
  type BaseT        ContractEconomy = AccountBase
  type CBaseT       ContractEconomy = ContractBase
  type InputT       ContractEconomy = Input
  type SetupErrorT  ContractEconomy = SetupError
  type ParamsT      ContractEconomy = Economy
  type AgentParamsT ContractEconomy = Firm

  setup = economySetup

  checkRun _ input run = first DemandRejected (checkDemandTerms run (finalDemand input))

  stageOf _ Present = stage presentStage
  stageOf _ Sell    = stage salesStage
  stageOf _ Produce = stage productionStage
  stageOf _ Order   = stage orderStage
  stageOf _ Consume = stage consumptionStage

------------------------------------------------------------------
-- * The two examples
------------------------------------------------------------------

-- | The closed example: two producers, one final user 3, no outside supplier and no import
-- coefficients. A positive import coefficient without an outside supplier is rejected
-- ('RolesRejected'), so the two are given or left out together.
closedInput :: Input
closedInput = Input { producerCount = 2
                    , outside       = Nothing
                    , domesticRows  = [[0.1, 0.2], [0.3, 0.1]]
                    , importRows    = []
                    , finalDemand   = FinalDemand (Map.fromList [ ((SectorId 3, Good 1), 2)
                                                                , ((SectorId 3, Good 2), 1) ])
                                                  (Set.singleton (SectorId 3))
                                                  Map.empty
                    , steadyOutput  = 4
                    , initialStock  = 5
                    , initialCash   = 10
                    , unitPrice     = 1
                    , floorOf       = 0
                    , technologyFor = leontief
                    , allocationOf  = proportional }

-- | The open example: the closed one with the outside supplier 9 of good 9 and its import
-- coefficients; nothing else changes.
openInput :: Input
openInput = closedInput
  { outside    = Just (ForeignSupply (SectorId 9) (Set.singleton (Good 9)))
  , importRows = [(Good 9, SectorId 1, 0.2), (Good 9, SectorId 2, 0.1)] }

------------------------------------------------------------------
-- * Initialization
------------------------------------------------------------------

-- | Checks the floor, the planned output, the final-demand schedule, the roles (F is the
-- schedule's declared set), the tables, and every route once; solves the unit costs; resolves
-- each producer's input requirements, recipe, fixed orders, and final-demand routes. Opening
-- entries: each producer's own stock at unit cost and its cash, each balanced by its capital
-- contribution. Opening contracts: one cohort of each fixed order, due in the first term, issued
-- in the term before.
economySetup :: Input -> Either SetupError (Setup ContractEconomy)
economySetup input = do
  unless (producerCount input > 0) (Left NoProducer)
  unless (finiteNonNegative (floorOf input)) (Left (InvalidFloor (floorOf input)))
  unless (finiteNonNegative (steadyOutput input)) (Left (InvalidSteadyOutput (steadyOutput input)))

  -- Producers 1 to n, each making its own good.
  products <- first ProductsRejected
            $ identityProducts
            $ Set.fromList
            $ map SectorId [1 .. producerCount input]

  first DemandRejected (checkFinalDemand schedule)

  declared <- first RolesRejected $ mkRoles products (fdSectors schedule) (outside input)

  Coefficients domestic <- first TableRejected
                         $ coefficientsFromRows products
                         $ domesticRows input

  -- The domestic entries followed by the import rows.
  table <- first ImportsRejected
         $ mkCoefficients
         $ triples domestic <> importRows input

  first RolesRejected (checkInputGoods declared table)

  -- p for every domestic and imported good.
  priceTable <- first ValuationRejected
              $ mkPriceTable
              $ Map.fromSet (const (unitPrice input))
              $ producedGoods products <> importedGoodsOf declared

  -- kappa_i = (sum over g /= g_i of c_gi p) / (1 - c_ii).
  costs <- first ValuationRejected (mkCostTable table products priceTable)

  -- Every demanded good reaches its final user from its one supplier, at home.
  mapM_ (demandRoute declared) demandKeys

  let policy :: TechnologyPolicy AccountKey
      policy = technologyFor input table

  firms <- Map.traverseWithKey (resolve declared table policy priceTable costs)
                               (producers products)

  pure Setup { setupParams    = Economy { roles      = declared
                                        , demand     = schedule
                                        , prices     = priceTable
                                        , steady     = steadyOutput input
                                        , theta      = floorOf input
                                        , technology = policy
                                        , allocation = allocationOf input }
             , setupAgents    = firms
             , setupShared    = ()
             , setupAccounts  = atStart [sigma (Map.toList firms) opened]
             , setupContracts = openWith (initialOrders firms <$> now) }
  where
    schedule :: FinalDemand Term
    schedule = finalDemand input

    -- Every (user, good) the schedule names, by a base level or an addition, in ascending order.
    demandKeys :: [(SectorId, Good)]
    demandKeys = Set.toAscList
               $ Map.keysSet (fdBase schedule)
                 <> Set.fromList [(user, good) | (user, good, _) <- Map.keys (fdAdditions schedule)]

    -- The producer's opening stock at unit cost, then its opening cash.
    opened :: (SectorId, Firm) -> Entries AccountBase
    opened (sector, firm) = openingStock (Keys.located sector ())
                                         (ownGood firm)
                                         (unitCost firm)
                                         (initialStock input)
                         .+ openingCash (Keys.located sector ()) (initialCash input)

    -- One cohort of every fixed order, due at the first term, issued in the term before it.
    initialOrders :: Map SectorId Firm -> Term -> [(NoteT ContractEconomy, Entries ContractBase)]
    initialOrders firms start =
      [((Model Order, prevTerm start), sigma (Map.elems firms) (ordered start))]

    -- The issues of one producer's fixed orders, due at the given term.
    ordered :: Term -> Firm -> Entries ContractBase
    ordered due firm = sigma (orders firm) $ \(path, quantity) ->
      issueEntry (routeKey path due ()) quantity

    -- A table's entries as triples.
    triples :: Map (Good, SectorId) InputCoefficient -> [(Good, SectorId, InputCoefficient)]
    triples entries = [(good, sector, value) | ((good, sector), value) <- Map.toAscList entries]

    -- kappa_s of producer s from the solved costs.
    costOf :: CostTable -> SectorId -> Either SetupError Price
    costOf costs sector = case Valuation.unitCost costs sector of
      Just cost -> Right cost
      Nothing   -> Left (MissingUnitCost sector)

    -- The one supplier of a good: its producer, or w for an imported good.
    soleSupplier :: Roles -> Good -> Either SetupError SectorId
    soleSupplier declared good = case Set.toAscList (goodSuppliers declared good) of
      [supplier] -> Right supplier
      _          -> Left (NoSoleSupplier good)

    -- A route checked against the roles.
    route :: Roles
          -> SectorId
          -> SectorId
          -> Good
          -> Either SetupError Supply
    route declared supplier customer good =
      first (RouteRejected supplier customer good) $ classifyRoute declared
                                                                   supplier
                                                                   customer
                                                                   good

    -- A material route that carries contract cohorts.
    contractRoute :: SectorId -> SectorId -> Good -> Either SetupError (ValidRoute Purpose)
    contractRoute supplier customer good =
      first (ContractRejected supplier customer good) $ mkValidRoute supplier
                                                                     customer
                                                                     good
                                                                     Material

    -- The route of one demanded good. The schedule's check put the user in F, and the roles keep
    -- F apart from the producers and w, so the classification decides the rest.
    demandRoute :: Roles -> (SectorId, Good) -> Either SetupError ()
    demandRoute declared (user, good) = do
      supplier <- soleSupplier declared good
      () <$ route declared
                  supplier
                  user
                  good

    -- The fixed order of one input of a producer: c_gi SP on its route; a self input has none.
    orderOf :: Roles
            -> SectorId
            -> (Good, InputCoefficient)
            -> Either SetupError (Maybe (ValidRoute Purpose, Quantity))
    orderOf declared customer (good, factor) = do
      supplier <- soleSupplier declared good
      supply   <- route declared
                        supplier
                        customer
                        good

      case supply of
        SelfSupply -> pure Nothing
        _          -> Just . (, factor * steadyOutput input) <$> contractRoute supplier
                                                                              customer
                                                                              good

    -- A producer's resolved values.
    resolve :: Roles
            -> Coefficients
            -> TechnologyPolicy AccountKey
            -> PriceTable
            -> CostTable
            -> SectorId
            -> Good
            -> Either SetupError Firm
    resolve declared table policy priceTable costs sector good = do
      cost    <- costOf costs sector
      price   <- maybe (Left (MissingPrice good)) Right (priceOf priceTable good)
      needs   <- first RequirementRejected (inputRequirements (coefficients policy) sector)
      bought  <- traverse (orderOf declared sector) (Map.toAscList (inputsOf table sector))
      reaches <- traverse (\user -> contractRoute sector user good)
                          (Set.toAscList (finalSectorsOf declared))

      pure Firm { ownGood     = good
                , ownPrice    = price
                , unitCost    = cost
                , inputs      = needs
                , ownRecipe   = recipe policy
                                       SelfInputInProducts
                                       (Keys.located sector ())
                                       good
                , orders      = [resolved | Just resolved <- bought]
                , finalRoutes = reaches }

------------------------------------------------------------------
-- * Stages
------------------------------------------------------------------

-- | The template's reading of the frozen view, with the economy's prices and the model's flows. It
-- runs in any context: a stage and a derivation read the same way.
reading :: Monoid o => Ctx s o ContractEconomy (Reading Event Term AccountKey ContractKey)
reading = do
  table <- param prices
  readingOf table flows

-- | Present: producer @i@ presents this term's final demand for @g_i@ on its final-demand routes.
--
-- For producer @i@ with own good @g_i@ and each final user @f@ in F:
--
-- > reads     Q_{f,i}(t)   base plus this term's addition (parameter 'demand')
-- > computes  Q = round(base + delta), then aboveFloor theta Q per user
-- > posts     ledger:    none
-- >           contracts: present Q on (i, f, g_i, Material, due t)   when Q > 0
-- > record    unchanged
presentStage :: Act ContractEconomy ()
presentStage = do
  schedule   <- param demand
  floor'     <- param theta
  routes     <- own finalRoutes
  term       <- now
  quantities <- checked (finalDemandAt schedule term)

  postContract $ demandPresentation () floor'
                                    term
                                    quantities
                                    routes

-- | Sell: producer @i@ shares its stock across the cohorts of @g_i@ due by this term, fulfils and
-- sells them, and receives in full the imports due to it.
--
-- For supplier @i@ with own good @g_i@:
--
-- > reads     R, S, p, kappa_i     due cohorts, stock, price, unit cost
-- > computes  x per due cohort     allocation, FIFO, floor ('dueDeliveries')
-- > posts     ledger:    sale per delivered cohort, then importDelivery per import cohort
-- >           contracts: fulfil per delivered cohort, then per import cohort
-- > record    unchanged
salesStage :: Act ContractEconomy ()
salesStage = do
  sector   <- me
  declared <- param roles
  floor'   <- param theta
  policy   <- param allocation
  good     <- own ownGood
  price    <- own ownPrice
  cost     <- own unitCost
  current  <- reading

  let seller :: Seller AccountKey Purpose
      seller = Seller { sellerRoles      = declared
                      , sellerSector     = Keys.located sector ()
                      , sellerGood       = good
                      , sellerPrice      = price
                      , sellerCost       = cost
                      , sellerFloor      = floor'
                      , sellerAllocation = policy
                      , sellerWithheld   = WithholdNone }

  (ledger, contracts) <- fromEval
                       $ salesPostings contractParties
                                       (cohortSale contractParties seller)
                                       seller
                                       current

  postPosting ledger
  postContractPosting contracts

-- | Produce: producer @i@ produces its plan, cut to what its inputs allow.
--
-- > reads     SP, M_gi     plan (parameter 'steady'), input balances after Sell
-- > computes  q = aboveFloor theta (min(SP, PV_i))
-- > posts     ledger: q J_i when q > 0
-- >           contracts: none
-- > record    unchanged
productionStage :: Act ContractEconomy ()
productionStage = do
  sector <- me
  policy <- param technology
  plan   <- param steady
  floor' <- param theta
  good   <- own ownGood
  needs  <- own inputs
  unit   <- own ownRecipe
  ledger <- accounts
  stocks <- checked $ traverse (inputStockOf ledger
                                             SelfInputInProducts
                                             good
                                             (Keys.located sector ()))
                               needs

  -- q: the plan cut to the capacity, and to 0 below the floor.
  let quantity :: Quantity
      quantity = aboveFloor floor' (producibleFrom policy stocks plan)

  when (quantity > 0) $ post (outputFrom unit quantity)

-- | Order: producer @i@ issues its fixed orders, due next term.
--
-- > reads     o_gi = c_gi SP   resolved at setup for each purchase route (domestic or w)
-- > computes  nothing new (o_gi is fixed at setup)
-- > posts     ledger: none
-- >           contracts: issue o_gi on (s, i, g, Material, due t+1)
-- > record    unchanged
orderStage :: Act ContractEconomy ()
orderStage = do
  routes <- own orders
  term   <- now

  postContract $ sigma routes $ \(route, quantity) ->
    issueEntry (routeKey route (nextTerm term) ()) quantity

-- | Consume: every final user consumes what it bought of @g_i@ in Sell.
--
-- > reads     X = X_{g_i,f}(t)   what f received of g_i in Sell of term t
-- >           p                  price of g_i
-- > computes  nothing new (X and p are read, not decided)
-- > posts     ledger: consumption (f, g_i, p) X when X > 0
-- >           contracts: none
-- > record    unchanged
consumptionStage :: Act ContractEconomy ()
consumptionStage = do
  declared <- param roles
  good     <- own ownGood
  price    <- own ownPrice
  term     <- now
  ledger   <- accounts
  consumed <- fromEval $ consumptionPosting (\identifier -> Keys.located identifier ())
                                            declared
                                            ledger
                                            Sell
                                            term
                                            good
                                            price

  postPosting consumed

------------------------------------------------------------------
-- * Observation
------------------------------------------------------------------

-- | Stock of every producer's own good at term end.
firmSeries :: Observation ContractEconomy
firmSeries = observeFirms TermEnd "stock" stock
  where
    -- S_i: net balance of the producer's own good.
    stock :: SectorId -> Firm -> Readers (NoteT ContractEconomy) AccountBase -> Double
    stock sector firm book = getSigned (readNet book (Products
                                                     , ownGood firm
                                                     , ownerOf sector
                                                     , Amount))

-- | The parties on a fixed-price route use their sectors as account owners.
contractParties :: Keys.Counterparties ContractKey AccountKey
contractParties key =
  (Keys.located (ckSupplier key) (), Keys.located (ckCustomer key) ())
