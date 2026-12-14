{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Executes the frozen Traders sample and checks physical stocks, route rejection, receiving
-- accounts, and independently valued journals. Test layer; reads the fixed-price template and
-- ExchangeAlgebra.Simulation evaluator. Read the fixtures and test suite first, then the unchanged
-- sample below.
module TradersSpec
  ( tradersSpec
  , Event(..)
  , Input(..)
  , SetupError(..)
  , Economy(..)
  , Source(..)
  , Firm(..)
  , Traders
  , tradersSetup
  , purchase
  , production
  , delivery
  , consume
  , firmSeries
  ) where

import Control.DeepSeq (NFData)
import Control.Monad (forM_, unless)
import Data.Bifunctor (first)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import qualified Data.HashMap.Strict as HashMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Test.Hspec

import ExchangeAlgebra.Algebra.Base (CountUnit(..), (.#))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context ( Act
                        , Entries
                        , checked
                        , (.+)
                        , accounts
                        , atStart
                        , me
                        , now
                        , own
                        , param
                        , stage
                        , post
                        , sigma)
import ExchangeAlgebra.Simulation.Eval ( Setup(..)
                     , Run(..)
                     , Ledgers(..)
                     , boundaryLedgers)
import ExchangeAlgebra.Simulation.Eval.Internal (runAll, initialWorld)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Model ( ModelSig(..)
                      , Observation
                      , Obs(..)
                      , Report(..)
                      , Snapshot
                      , When(..)
                      , mkModel
                      , runModel
                      , snapAccounts
                      , snapTerm
                      , snapWhen
                      , specOf
                      , withRetention)
import ExchangeAlgebra.Simulation.Types ( NoteT
                      , Readers(..)
                      , Signed(..)
                      , Term
                      , unTerm)

import qualified ExchangeAlgebra.Simulation.Template.Vocabulary.Keys as Keys
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountKey)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( ForeignSupply(..)
                             , RoleError
                             , Roles
                             , RouteError(..)
                             , Supply(..)
                             , TableError
                             , checkInputGoods
                             , classifyRoute
                             , coefficientsFromRows
                             , finalSectorsOf
                             , goodSuppliers
                             , importedGoodsOf
                             , leontief
                             , mkRoles
                             , observeFirms
                             , output
                             , producers
                             , producible
                             , receivingAccount
                             , DemandError(..)
                             , FinalDemand(..)
                             , Trade(..)
                             , checkFinalDemand
                             , consumption
                             , finalDemandAt
                             , importDelivery
                             , openingCash
                             , openingStock
                             , sale)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                , Good(..)
                                , InputCoefficient
                                , Owner
                                , Price
                                , Quantity
                                , SectorId(..))
import ExchangeAlgebra.Simulation.Template.Trade.Contract (Purpose(..))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductError
                                   , identityProducts
                                   , ownerOf
                                   , producedGoods)
import qualified ExchangeAlgebra.Simulation.Types as SimulationTypes
import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout (receivedOf)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients(..)
                                       , SelfInputStock(..)
                                       , TechnologyError
                                       , TechnologyPolicy
                                       , inputsOf
                                       , mkCoefficients)
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation ( CostTable
                                     , ValuationError
                                     , costValue
                                     , mkCostTable
                                     , mkPriceTable)
import qualified ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation as Valuation (unitCost)
import KitFixture (ownProductAccount)
import KitFixture (requireRight, runOf)
import Oracle (valuedSides)

------------------------------------------------------------------
-- * Independent fixtures and observations
------------------------------------------------------------------

-- | Law 10 fixture A: coefficients and demand fixed by the D2 hand calculation.
fixtureA :: Input
fixtureA = Input { producerCount = 2
                 , outside       = Just (ForeignSupply (SectorId 9) (Set.singleton (Good 9)))
                 , domesticRows  = [[0.1, 0.2], [0.3, 0.1]]
                 , importRows    = [(Good 9, SectorId 1, 0.2), (Good 9, SectorId 2, 0.1)]
                 , finalDemand   = FinalDemand (Map.fromList [ ((SectorId 3, Good 1), 2)
                                                             , ((SectorId 3, Good 2), 1) ])
                                               (Set.singleton (SectorId 3)) Map.empty
                 , steadyOutput  = 4
                 , initialStock  = 5
                 , initialCash   = 10
                 , unitPrice     = 1
                 , technologyFor = leontief }

-- | Law 10 fixture B: binary-exact coefficients and independently solved costs 0.75 and 1.
fixtureB :: Input
fixtureB = fixtureA
  { domesticRows = [[0.5, 0.25], [0.25, 0.5]]
  , importRows   = [(Good 9, SectorId 1, 0.125), (Good 9, SectorId 2, 0.25)] }

-- | Absolute tolerance for the independently calculated physical stock series.
stockTolerance :: Double
stockTolerance = 1.0e-12

-- | Relative tolerance for fixture A's non-binary-exact material costs.
valueTolerance :: Rational
valueTolerance = 1 / 1000000000000000

-- | All chronological snapshots and the full journal, including the opening note.
tradersRun :: Input
           -> Int
           -> IO ([Snapshot Traders], Journal.Journal (NoteT Traders) Double AccountBase)
tradersRun input lastTerm = do
  built <- requireRight (mkModel @Traders input)

  spec <- requireRight
        $ specOf
        $ withRetention KeepAll built

  run <- runOf 0 lastTerm
  runSeed run `shouldBe` 1729
  producerCount input `shouldBe` 2
  outside input `shouldBe` Just (ForeignSupply (SectorId 9) (Set.singleton (Good 9)))
  steadyOutput input `shouldBe` 4
  initialStock input `shouldBe` 5
  initialCash input `shouldBe` 10
  unitPrice input `shouldBe` 1

  (reverseSnapshots, boundary) <- requireRight
                                $ runAll spec
                                         run
                                         (flip (:))
                                         []

  let -- Full retained ledger, including Init and every event note.
      recorded :: Journal.Journal (NoteT Traders) Double AccountBase
      recorded = Indexed.journal
               $ accountLedger
               $ boundaryLedgers boundary

  pure (reverse reverseSnapshots, recorded)

-- | Reconstructs the valuation from input tables rather than the model's solved Firm fields.
valueDifferences :: Input -> [(SectorId, Price)] -> IO ([Rational], Int)
valueDifferences input expectedCosts = do
  (_, recorded) <- tradersRun input 3

  products <- requireRight
            $ identityProducts
            $ Set.fromList [SectorId 1, SectorId 2]

  Coefficients domestic <- requireRight
                         $ coefficientsFromRows products
                         $ domesticRows input

  -- Domestic and imported rows used as independent valuation input.

  table <- requireRight
         $ mkCoefficients
         $ [(good, sector, factor) | ((good, sector), factor) <- Map.toAscList domestic]
           <> importRows input

  prices <- requireRight
          $ mkPriceTable
          $ Map.fromSet (const (unitPrice input))
          $ producedGoods products <> Set.singleton (Good 9)

  costs <- requireRight (mkCostTable table products prices)

  forM_ expectedCosts $ \(sector, expected) ->
    Valuation.unitCost costs sector `shouldBe` Just expected

  let -- One independently valued pair for every note and every declared owner.
      pairs :: [(Owner, Journal.Journal (NoteT Traders) Double AccountBase)]
      pairs = [ (owner, algebra Journal..| note)
              | (note, algebra) <- HashMap.toList (Journal.toMap recorded)
              , owner           <- map ownerOf [SectorId 1, SectorId 2, SectorId 3, SectorId 9] ]

      -- Relative discrepancy on exact Rational totals; no Double summation is used.
      discrepancy :: (Rational, Rational) -> Rational
      discrepancy (debit, credit) = abs (debit - credit) / max 1 (abs debit)

      -- Value one owner's entries using the independently reconstructed tables.
      valueOwner :: (Owner, Journal.Journal (NoteT Traders) Double AccountBase)
                 -> IO (Rational, Rational)
      valueOwner (owner, entries) = requireRight
                                 $ valuedSides (\(_, _, heldBy, _) -> heldBy == owner)
                                               (costValue ownProductAccount costs prices products)
                                               entries

  sides <- traverse valueOwner pairs

  let differences :: [Rational]
      differences = map discrepancy sides

      maximumDifference :: Double
      maximumDifference = fromRational
                        $ maximum (0 : differences)

  putStrLn ("R6b measured value discrepancy: " <> show maximumDifference)

  pure (differences, HashMap.size (Journal.toMap recorded))

------------------------------------------------------------------
-- * Laws of the executable second user
------------------------------------------------------------------

-- | Physical series, setup rejection, valued balance, and account timing of the frozen sample.
tradersSpec :: Spec
tradersSpec = do
  extendedTradersSpec
  baseTradersSpec

-- | Physical stocks, route checks, receiving accounts, and owner balance.
baseTradersSpec :: Spec
baseTradersSpec = describe "R6b law 10 Traders" $ do
  it "(i) fixture A own stocks match the independent four-term calculation" $
    assertSeries fixtureA [5.8, 6.4, 6.6, 7.8, 7.4, 9.2, 8.2, 10.6]

  forM_ [ ("import final demand", SectorId 3, Good 9, Set.singleton (SectorId 3),
            "RouteRejected (SectorId 9) (SectorId 3) (Good 9) ImportCustomerNotProducer")
        , ("unproduced demand", SectorId 3, Good 7, Set.singleton (SectorId 3),
            "NoSoleSupplier (Good 7)")
        , ("key outside F", SectorId 2, Good 1, Set.singleton (SectorId 3),
            "DemandRejected (DemandSectorOutsideSet (SectorId 2))")
        , ("producer in F", SectorId 2, Good 1, Set.singleton (SectorId 2),
            "RolesRejected (FinalSectorProduces (SectorId 2))")
        , ("outside supplier in F", SectorId 9, Good 1, Set.singleton (SectorId 9),
            "RolesRejected (ForeignSupplierConflict (SectorId 9))") ] $
    \(label, user, good, declared, expected) -> it ("(ii) rejects " <> label) $
      case tradersSetup fixtureA
        { finalDemand = FinalDemand (Map.singleton (user, good) 1) declared Map.empty } of
        Left rejected -> show rejected `shouldBe` expected
        Right _       -> expectationFailure "invalid demand accepted"

  it "(ii) accepts a final user without another role" $
    case tradersSetup fixtureA
      { finalDemand = FinalDemand (Map.singleton (SectorId 7, Good 1) 1)
                                 (Set.singleton (SectorId 7)) Map.empty } of
      Left rejected -> expectationFailure (show rejected)
      Right _       -> pure ()

  it "(iii) fixture A balances every owner and all 17 notes within relative tolerance" $ do
    (differences, notes) <- valueDifferences fixtureA []
    notes `shouldBe` 17
    maximum (0 : differences) `shouldSatisfy` (<= valueTolerance)

  it "(iii) fixture B balances every owner and all 17 notes exactly" $ do
    (differences, notes) <- valueDifferences fixtureB [(SectorId 1, 0.75), (SectorId 2, 1)]
    notes `shouldBe` 17
    differences `shouldBe` replicate (17 * 4) 0

  it "(iv) inputs enter RawMaterials after Purchase and final goods enter Products after Delivery"
    $ do
      (snapshots, _) <- tradersRun fixtureA 3

      forM_ [(Good 2, 1.2), (Good 9, 0.8)] $ \(good, expected) -> do
        raw <- accountAt snapshots
                         0
                         (After Purchase)
                         (RawMaterials, good, SectorId 1, Amount)

        products <- accountAt snapshots
                              0
                              (After Purchase)
                              (Products, good, SectorId 1, Amount)

        abs (raw - expected) `shouldSatisfy` (<= stockTolerance)
        products `shouldBe` 0

      forM_ [(Good 1, 2), (Good 2, 1)] $ \(good, expected) -> do
        products <- accountAt snapshots
                              0
                              (After Delivery)
                              (Products, good, SectorId 3, Amount)

        raw <- accountAt snapshots
                         0
                         (After Delivery)
                         (RawMaterials, good, SectorId 3, Amount)

        products `shouldBe` expected
        raw `shouldBe` 0

  it "(v) fixture B buys only 0.5 of good 2 in term 4 after carrying the first material surplus"
    $ do
      (snapshots, _) <- tradersRun fixtureB 4

      -- Purchases precede Production: the difference isolates the quantity bought in term 4.

      previous <- accountAt snapshots
                            3
                            (After Delivery)
                            (RawMaterials, Good 2, SectorId 1, Amount)

      current <- accountAt snapshots
                           4
                           (After Purchase)
                           (RawMaterials, Good 2, SectorId 1, Amount)

      previous `shouldBe` 0.5
      current - previous `shouldBe` 0.5

-- | Reads one unique snapshot at a requested event or boundary, including monetary units.
accountAt :: [Snapshot Traders]
          -> Int
          -> When Event
          -> (AccountTitles, Good, SectorId, CountUnit)
          -> IO Quantity
accountAt snapshots term when (title, good, sector, unit) =
  case [snap | snap <- snapshots, unTerm (snapTerm snap) == term, snapWhen snap == when] of
    [snap] -> pure
            $ getSigned
            $ readNet (snapAccounts snap) (title, good, ownerOf sector, unit)
    _      -> expectationFailure "exactly one requested snapshot" >> fail "snapshot"

-- | Checks all eight stock observations against an independent ordered list.
assertSeries :: Input -> [Double] -> Expectation
assertSeries input expected = do
  run <- runOf 0 3
  runSeed run `shouldBe` 1729
  report <- requireRight (runModel @Traders input run firmSeries)
  length (reportRows report) `shouldBe` length expected

  map obsAgent (reportRows report)
    `shouldBe` concat (replicate 4 [Just (SectorId 1), Just (SectorId 2)])

  let differences :: [Double]
      differences = zipWith (\wanted actual -> abs (wanted - actual))
                            expected (map obsValue (reportRows report))

      maximumDifference :: Double
      maximumDifference = maximum (0 : differences)

  putStrLn ("R6b measured stock discrepancy: " <> show maximumDifference)
  maximumDifference `shouldSatisfy` (<= stockTolerance)

-- | Final consumption, opening funding, a pulse, and an economy without final demand.
extendedTradersSpec :: Spec
extendedTradersSpec = describe "R6b law 10 Traders extended" $ do
  it "(vi) consumes receipts and accumulates expenditure at every term" $ do
    (snapshots, _) <- tradersRun fixtureA 3

    forM_ [0 .. 3] $ \term -> forM_ [(Good 1, 2), (Good 2, 1)] $ \(good, level) -> do
      accountAt snapshots
                term
                (After Consumption)
                (Products, good, SectorId 3, Amount)
        `shouldReturn` 0

      accountAt snapshots
                term
                (After Consumption)
                (ConsumptionExpenditure, good, SectorId 3, Dollar)
        `shouldReturn` (fromIntegral (term + 1) * level)

  it "(vii) opens every producer with cash and its capital contribution" $ do
    built    <- requireRight (mkModel @Traders fixtureA)
    spec     <- requireRight (specOf built)
    run      <- runOf 0 3
    boundary <- requireRight (initialWorld spec run)

    let -- Both wildcard cash bases immediately after the opening action.
        book :: Readers (NoteT Traders) AccountBase
        book = SimulationTypes.readersOf
             $ accountLedger
             $ boundaryLedgers boundary

    forM_ [SectorId 1, SectorId 2] $ \sector -> forM_ [Cash, CapitalStock] $ \title ->
      getSigned (readNet book (title, (.#), ownerOf sector, Dollar)) `shouldBe` 10

  it "(viii) a term-two pulse changes only the first producer's stock" $ do
    let term = SimulationTypes.toTerm 2

    let pulsed = fixtureA { finalDemand = (finalDemand fixtureA)
          { fdAdditions = Map.singleton (SectorId 3, Good 1, term) 1 } }

    assertSeries pulsed [5.8, 6.4, 6.6, 7.8, 6.4, 9.2, 7.2, 10.6]

  it "(ix) accepts empty F and records only opening, purchase, and production" $ do
    let closed = fixtureA { finalDemand = FinalDemand Map.empty Set.empty Map.empty }
    assertSeries closed [7.8, 7.4, 10.6, 9.8, 13.4, 12.2, 16.2, 14.6]
    (_, recorded) <- tradersRun closed 3
    HashMap.size (Journal.toMap recorded) `shouldBe` 9

------------------------------------------------------------------
-- * The second user: types
------------------------------------------------------------------

-- | Events in execution order.
data Event
  = Purchase    -- ^ Each producer buys the inputs it lacks, at home or abroad.
  | Production  -- ^ Each producer produces its steady output.
  | Delivery    -- ^ Each producer delivers this term's final demand for its good.
  | Consumption -- ^ Each final user consumes what it received in Delivery.
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Initialization parameters: every value given from outside. Only 'tradersSetup' reads it.
data Input = Input
  { producerCount :: !Int                                  -- ^ Producers 1 to n.
  , outside       :: !(Maybe ForeignSupply)                -- ^ w and G^m, if any.
  , domesticRows  :: ![[InputCoefficient]]                 -- ^ Domestic table, producer order.
  , importRows    :: ![(Good, SectorId, InputCoefficient)] -- ^ Import coefficients m_gi.
  , finalDemand   :: !(FinalDemand Term)                   -- ^ F, base levels, and additions.
  , steadyOutput  :: !Quantity                             -- ^ SP: planned output per term.
  , initialStock  :: !Quantity                             -- ^ Opening stock of each own good.
  , initialCash   :: !Quantity                             -- ^ Opening cash of each producer.
  , unitPrice     :: !Price                                -- ^ p: price of every good.
  , technologyFor :: Coefficients -> TechnologyPolicy AccountKey      -- ^ Technology on the table.
  }

-- | Why an input was rejected.
data SetupError
  = NoProducer
    -- ^ The producer count is not positive.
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
  | ValuationRejected ValuationError
    -- ^ The price p, or a unit cost that cannot be solved on the merged table.
  | MissingUnitCost SectorId
    -- ^ A producer without a solved unit cost.
  | NoSoleSupplier Good
    -- ^ A demanded or used good without exactly one supplier.
  | RouteRejected SectorId SectorId Good RouteError
    -- ^ A purchase or delivery route (supplier, customer, good) that breaks the roles.
  deriving stock (Show)

-- | Endogenous parameters of the whole model.
data Economy = Economy
  { roles      :: !Roles            -- ^ The checked roles: stages read the receiving account.
  , demand     :: !(FinalDemand Term) -- ^ The checked final-demand schedule.
  , steady     :: !Quantity         -- ^ SP: planned output of every producer per term.
  , price      :: !Price            -- ^ p: price of every good.
  , technology :: !(TechnologyPolicy AccountKey) -- ^ Production technology on the merged table.
  }

-- | One purchase route of a producer, resolved and classified at setup: where an input comes from.
-- A self input is not bought (the producer uses its own products), so it has no source.
data Source
  = FromProducer !SectorId !Good !InputCoefficient !Price
    -- ^ A domestic producer s, its good g_s, the buyer's coefficient c_gi, and kappa_s.
  | FromAbroad !SectorId !Good !InputCoefficient
    -- ^ The outside supplier w, an imported good g, and the buyer's coefficient m_gi.

-- | Endogenous parameters of one producer, resolved once at setup.
data Firm = Firm
  { ownGood  :: !Good     -- ^ g_i: the good the producer makes.
  , unitCost :: !Price    -- ^ kappa_i: unit material cost ('mkCostTable').
  , sources  :: ![Source] -- ^ Where each bought input comes from.
  }

-- | Marker of the second user.
data Traders

-- | Seven type bindings and two methods; every other part takes the kit's defaults.
instance ModelSig Traders where
  type EventT       Traders = Event
  type KeyT         Traders = SectorId
  type BaseT        Traders = AccountBase
  type InputT       Traders = Input
  type SetupErrorT  Traders = SetupError
  type ParamsT      Traders = Economy
  type AgentParamsT Traders = Firm

  setup = tradersSetup

  stageOf _ Purchase    = stage purchase
  stageOf _ Production  = stage production
  stageOf _ Delivery    = stage delivery
  stageOf _ Consumption = stage consume

------------------------------------------------------------------
-- * The second user: initialization
------------------------------------------------------------------

-- | Checks the final-demand schedule, the roles (F is the schedule's declared set), the tables,
-- and every route once, solves the unit costs, and resolves each producer's sources. A route that
-- breaks the roles (an import sold to final demand, an unproduced demanded good) is rejected
-- here, so no stage checks a route again. Opening entries: each producer's own stock at unit cost
-- and its cash, each balanced by its capital contribution.
tradersSetup :: Input -> Either SetupError (Setup Traders)
tradersSetup input = do
  unless (producerCount input > 0) (Left NoProducer)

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
  prices <- first ValuationRejected
          $ mkPriceTable
          $ Map.fromSet (const (unitPrice input))
          $ producedGoods products <> importedGoodsOf declared

  -- kappa_i = (sum over g /= g_i of c_gi p) / (1 - c_ii).
  costs <- first ValuationRejected (mkCostTable table products prices)

  -- Every demanded good reaches its final user from its one supplier, at home.
  mapM_ (demandRoute declared) demandKeys

  firms <- Map.traverseWithKey (resolve declared table costs) (producers products)

  pure Setup { setupParams    = Economy { roles      = declared
                                        , demand     = schedule
                                        , steady     = steadyOutput input
                                        , price      = unitPrice input
                                        , technology = technologyFor input table }
             , setupAgents    = firms
             , setupShared    = ()
             , setupAccounts  = atStart [sigma (Map.toList firms) opened]
             , setupContracts = atStart [] }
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

    -- A producer's sources and unit cost.
    resolve :: Roles
            -> Coefficients
            -> CostTable
            -> SectorId
            -> Good
            -> Either SetupError Firm
    resolve declared table costs sector good = do
      cost   <- costOf costs sector
      bought <- traverse (source declared costs sector) (Map.toAscList (inputsOf table sector))

      pure Firm { ownGood  = good
                , unitCost = cost
                , sources  = [resolved | Just resolved <- bought] }

    -- The route of one demanded good. The schedule's check put the user in F, and the roles keep
    -- F apart from the producers and w, so the classification decides the rest.
    demandRoute :: Roles -> (SectorId, Good) -> Either SetupError ()
    demandRoute declared (user, good) = do
      supplier <- soleSupplier declared good
      () <$ route declared
                  supplier
                  user
                  good

    -- The classified route of one input of a producer; a self input has no source.
    source :: Roles
           -> CostTable
           -> SectorId
           -> (Good, InputCoefficient)
           -> Either SetupError (Maybe Source)
    source declared costs customer (good, factor) = do
      supplier <- soleSupplier declared good
      supply   <- route declared
                        supplier
                        customer
                        good

      case supply of
        DomesticSupply -> Just . FromProducer supplier good factor <$> costOf costs supplier
        ImportedSupply -> pure (Just (FromAbroad supplier good factor))
        SelfSupply     -> pure Nothing

------------------------------------------------------------------
-- * The second user: stages
------------------------------------------------------------------

-- | Purchase: producer @i@ buys, from the supplier of each input @g@, what the steady plan needs
-- beyond what it holds.
--
-- For buyer @i@ and each source of an input @g@:
--
-- > reads     M_gi     balance of g held by i before the purchase (receiving account of i)
-- >           SP       steady output (parameter 'steady')
-- >           c_gi     the buyer's coefficient (resolved in the source)
-- >           p        price (parameter 'price')
-- >           kappa_s  unit cost of a domestic seller s (resolved in the source)
-- > computes  o_gi = max(0, c_gi SP - M_gi)
-- > posts     ledger: sale (s, i, g, p) kappa_s o_gi from a domestic producer,
-- >                   importDelivery (w, i, g, p) o_gi from the outside supplier
-- >           contracts: none
-- > record    unchanged
purchase :: Act Traders ()
purchase = do
  buyer    <- me
  declared <- param roles
  plan     <- param steady
  unit     <- param price
  routes   <- own sources
  book     <- accounts

  let -- o_gi: what the plan needs of g beyond the balance in the account g enters.
      lack :: Good -> InputCoefficient -> Quantity
      lack good factor = max 0 (factor * plan - held good)

      -- M_gi: the buyer's balance of g in its receiving account before the purchase.
      held :: Good -> Quantity
      held good = getSigned
                $ readNet book
                $ (receivingAccount declared Material buyer, good, ownerOf buyer, Amount)

      -- The material trade of g from its supplier to the buyer.
      tradeOf :: SectorId -> Good -> Trade AccountKey Purpose
      tradeOf supplier good = Trade { tradeRoles    = declared
                                    , tradeSupplier = Keys.located supplier ()
                                    , tradeCustomer = Keys.located buyer ()
                                    , tradeGood     = good
                                    , tradePurpose  = Material
                                    , tradePrice    = unit }

      -- The entries of one source.
      bought :: Source -> Entries AccountBase
      bought (FromProducer supplier good factor cost) = sale (tradeOf supplier good)
                                                             cost
                                                             (lack good factor)
      bought (FromAbroad supplier good factor)        = importDelivery (tradeOf supplier good)
                                                                       (lack good factor)

  post (sigma routes bought)

-- | Production: every producer produces its steady output, cut to what its technology allows.
--
-- > reads     SP, g_i, M_gi (through 'producible')
-- > computes  q = min(SP, PV_i)
-- > posts     ledger: q J_i ('output')
-- >           contracts: none
-- > record    unchanged
production :: Act Traders ()
production = do
  policy   <- param technology
  plan     <- param steady
  sector   <- me
  good     <- own ownGood
  quantity <- producible (\identifier -> Keys.located identifier ()) policy
                         SelfInputInProducts
                         good
                         plan
  post $ output policy
                SelfInputInProducts
                (Keys.located sector ())
                good
                quantity

-- | Delivery: producer @i@ sells this term's final demand for @g_i@ to each final user @f@.
--
-- > reads     Q_{f,i}(t)   base plus this term's addition (parameter 'demand')
-- >           p, kappa_i
-- > computes  Q = round(base + delta) using a Rational sum
-- > posts     ledger: sale (i, f, g_i, p) kappa_i Q_{f,i}(t) for every final user
-- >           contracts: none
-- > record    unchanged
delivery :: Act Traders ()
delivery = do
  seller     <- me
  declared   <- param roles
  schedule   <- param demand
  unit       <- param price
  good       <- own ownGood
  cost       <- own unitCost
  term       <- now
  quantities <- checked (finalDemandAt schedule term)

  let -- The material trade of g_i from the seller to final user f.
      tradeTo :: SectorId -> Trade AccountKey Purpose
      tradeTo user = Trade { tradeRoles    = declared
                           , tradeSupplier = Keys.located seller ()
                           , tradeCustomer = Keys.located user ()
                           , tradeGood     = good
                           , tradePurpose  = Material
                           , tradePrice    = unit }

      -- The final users of g_i and this term's demand of each.
      demanded :: [(SectorId, Quantity)]
      demanded = [ (user, quantity)
                 | ((user, demandedGood), quantity) <- Map.toAscList quantities
                 , demandedGood == good ]

      -- The sale to one final user.
      delivered :: (SectorId, Quantity) -> Entries AccountBase
      delivered (user, quantity) = sale (tradeTo user) cost quantity

  post (sigma demanded delivered)

-- | Consumption: each final user consumes what it received of @g_i@ in Delivery this term.
--
-- For producer @i@ with own good @g_i@ and each final user @f@ in F:
--
-- > reads     X = X_{i,f}(t)    products of g_i that f received in Delivery of term t
-- >           p                 price (parameter 'price')
-- > computes  nothing new (X and p are read, not decided)
-- > posts     ledger: consumption (f, g_i, p) X
-- >           contracts: none
-- > record    unchanged
consume :: Act Traders ()
consume = do
  declared <- param roles
  unit     <- param price
  good     <- own ownGood
  term     <- now
  book     <- accounts

  let -- X_{i,f}(t): what final user f received of g_i in Delivery of term t.
      received :: SectorId -> Quantity
      received user = receivedOf book
                                 Delivery
                                 term
                                 good
                                 (Keys.located user ())

      -- The consumption of g_i by one final user.
      consumed :: SectorId -> Entries AccountBase
      consumed user = consumption (Keys.located user ())
                                  good
                                  unit
                                  (received user)

  post (sigma (Set.toAscList (finalSectorsOf declared)) consumed)

------------------------------------------------------------------
-- * The second user: observation
------------------------------------------------------------------

-- | Stock of every producer's own good at term end.
firmSeries :: Observation Traders
firmSeries = observeFirms TermEnd "stock" stock
  where
    -- S_i: net balance of the producer's own good.
    stock :: SectorId -> Firm -> Readers (NoteT Traders) AccountBase -> Double
    stock sector firm book = getSigned (readNet book (Products
                                                     , ownGood firm
                                                     , ownerOf sector
                                                     , Amount))
