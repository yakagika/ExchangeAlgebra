{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Integration tests for model-defined periods and contract purposes.
-- The fixture uses the fixed-price stages and both ledgers of the public evaluator.
-- Start with 'spec' for the expected contract balances and postings.
module TermPurposeSpec (spec) where

import Control.DeepSeq (NFData)
import Control.Monad (when)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Test.Hspec ( Spec
                  , before
                  , describe
                  , it
                  , shouldBe )

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra.Base (CountUnit(..), Element(..), HatBase)
import ExchangeAlgebra.Algebra.Posting (Posting)
import ExchangeAlgebra.Journal (Note(..))

import KitFixture (requireRight)
import ExchangeAlgebra.Simulation.Context (Side(..), Sided(..), (.@), (.+))
import qualified ExchangeAlgebra.Simulation.Context as Context
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Model ( ModelSig(..)
                      , Snapshot
                      , When(After)
                      , mkModel
                      , simulate
                      , snapAccounts
                      , snapContracts
                      , snapTerm
                      , snapWhen )
import ExchangeAlgebra.Simulation.Types ( EvalError
                      , Readers(readNet)
                      , Signed(..)
                      , TimeAxis(..) )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout ( FlowEvents(..)
                                   , Reading(..)
                                   , capitalBacklogOf
                                   , capitalDeliveryOf )
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation (PriceTable, mkPriceTable)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( Counterparties
                             , Party
                             , Roles
                             , Seller(..)
                             , Withholding(..)
                             , cohortSale
                             , dueDeliveries
                             , dueOf
                             , located
                             , mkRoles
                             , openingStock
                             , priorityProportional
                             , proportional
                             , readingOf
                             , salesPostings
                             , withDue )
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractError(..)
                               , ContractKeyOf(..)
                               , ValidRoute
                               , issueEntry
                               , mkContractKey
                               , mkSelfCapitalRoute
                               , mkSelfContractKey
                               , outstanding
                               , routeKey )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountKey
                                , Good(..)
                                , PurposeAxis(..)
                                , Quantity
                                , SectorId(..) )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (identityProducts, ownerOf)

------------------------------------------------------------------
-- * Period and purpose
------------------------------------------------------------------

-- | A quarter on a bounded axis with a reserved value beyond each end.
newtype Quarter = Quarter Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

instance TimeAxis Quarter where
  nextTerm (Quarter number) = Quarter (number + 1)
  prevTerm (Quarter number) = Quarter (number - 1)
  termDiff (Quarter start) (Quarter end) = toInteger end - toInteger start
  termInDomain (Quarter number) = -8 <= number && number <= 8

instance Element Quarter where
  wildcard = Quarter (-9)

instance Note Quarter where
  plank = Quarter 9

-- | Orders for materials and two distinct uses of equipment.
data Use
  = AnyUse      -- ^ Query across purposes.
  | Input       -- ^ Acquire raw materials.
  | Replacement -- ^ Replace existing equipment.
  | Expansion   -- ^ Add capacity.
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

instance Element Use where
  wildcard = AnyUse

instance PurposeAxis Use where
  isCapital purpose = purpose == Replacement || purpose == Expansion

-- | A purpose paired with a second use coordinate that can independently be open.
newtype CompositeUse = CompositeUse (Use, Use)
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, NFData)

instance Element CompositeUse where
  wildcard = CompositeUse wildcard
  haveWildcard (CompositeUse pair) = haveWildcard pair
  equal (CompositeUse left) (CompositeUse right) = equal left right
  ignoreWildcard (CompositeUse left) (CompositeUse right) =
    CompositeUse (ignoreWildcard left right)

instance PurposeAxis CompositeUse where
  isCapital (CompositeUse (purpose, _)) = isCapital purpose

-- | The library's own key specialized to the axes declared by the fixture.
type QuarterKey = ContractKeyOf Use Quarter

------------------------------------------------------------------
-- * Market fixture
------------------------------------------------------------------

-- | Inspect keeps a pre-sale snapshot of the contract book in every quarter.
data Event
  = Inspect -- ^ Observe the opening book.
  | Sell    -- ^ Deliver all available due orders.
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | The producer selling its own good to itself and to the other sector.
supplier :: SectorId
supplier = SectorId 1

-- | A producer receiving both equipment and raw materials from the supplier.
customer :: SectorId
customer = SectorId 2

-- | All orders in the fixture are for the supplier's good.
equipment :: Good
equipment = Good 1

-- | Each sector keeps its own accounts in a single place.
party :: SectorId -> Party AccountKey
party sector = located sector ()

-- | Resolve the supplier and customer on each cohort's route.
parties :: Counterparties QuarterKey AccountKey
parties key = (party (ckSupplier key), party (ckCustomer key))

-- | A sales-only model with fixed roles and prices and no changes to agent state.
data Market

-- | The accounting and contract snapshots share the fixture's quarter axis.
type MarketReading = Reading Event Quarter AccountKey QuarterKey

-- | Only the delivery flow is observed.
marketEvents :: FlowEvents Event
marketEvents = FlowEvents [] Sell Inspect Inspect

-- | The supplier releases just two units in quarter zero and all its stock thereafter.
sellerAt :: Roles -> Quarter -> Seller AccountKey Use
sellerAt roles term = Seller
  { sellerRoles      = roles
  , sellerSector     = party supplier
  , sellerGood       = equipment
  , sellerPrice      = 1
  , sellerCost       = 1
  , sellerFloor      = 0
  , sellerAllocation = proportional
  , sellerWithheld   = reserve
  }
  where
    reserve :: Withholding
    reserve
      | term == Quarter 0 = Withhold 98
      | otherwise         = WithholdNone

-- | For self supply, move stock to the receiving account without a cash sale.
bookDelivery :: Seller AccountKey Use
             -> (QuarterKey, Quantity)
             -> Either EvalError (Posting Double (HatBase AccountKey))
bookDelivery seller delivery@(key, quantity)
  | ckSupplier key /= ckCustomer key = cohortSale parties seller delivery
  | otherwise                        = Context.entriesPosting $
       quantity .@ Hat :< (Products, equipment, ownerOf supplier, Amount)
    .+ quantity .@ Not :< (receiving, equipment, ownerOf supplier, Amount)
  where
    receiving :: AccountTitles
    receiving
      | ckPurpose key == Input = RawMaterials
      | otherwise              = Machinery

-- | Sell: ship due cohorts from the supplier's available inventory.
--
-- > reads     roles, prices, product stock, and open cohorts for the current quarter
-- > computes  deliveries by purpose and due date with the fixture's stock reserve
-- > posts     account deliveries and the corresponding contract fulfillments
-- > record    unchanged
sellStage :: Context.Act Market ()
sellStage = do
  sector <- Context.me
  when (sector == supplier) $ do
    (roles, prices) <- Context.param id
    current         <- readingOf prices marketEvents

    let seller :: Seller AccountKey Use
        seller = sellerAt roles (readTerm current)

    (sales, fulfilled) <- Context.fromEval $ salesPostings parties
                                                           (bookDelivery seller)
                                                           seller
                                                           current
    Context.postPosting sales
    Context.postContractPosting fulfilled

instance ModelSig Market where
  type EventT Market = Event
  type KeyT Market = SectorId
  type BaseT Market = HatBase AccountKey
  type CBaseT Market = HatBase QuarterKey
  type TermT Market = Quarter
  type ParamsT Market = (Roles, PriceTable)
  stageOf _ Inspect = Context.stage (pure () :: Context.Act Market ())
  stageOf _ Sell    = Context.stage sellStage

-- | Open two cross-sector investments, one future investment, and material demand.
-- The self material order is checked once and dated one quarter later.
openingCohorts :: Either ContractError [(QuarterKey, Quantity)]
openingCohorts = do
  replacement     <- external Replacement (Quarter 0)
  expansion       <- external Expansion (Quarter 1)
  futureExpansion <- external Expansion (Quarter 2)
  materials       <- external Input (Quarter 1)

  ownReplacement <- mkSelfCapitalRoute supplier equipment Replacement
  ownExpansion   <- mkSelfCapitalRoute supplier equipment Expansion
  ownMaterials   <- mkSelfContractKey supplier
                                      equipment
                                      Input
                                      (Quarter 1)
                                      ()

  let movedMaterials :: QuarterKey
      movedMaterials = withDue (nextTerm (dueOf ownMaterials)) ownMaterials

  pure [ (replacement, 5)
       , (expansion, 7)
       , (futureExpansion, 11)
       , (materials, 13)
       , (routeKey ownReplacement (Quarter 1) (), 17)
       , (routeKey ownExpansion (Quarter 2) (), 19)
       , (movedMaterials, 23) ]
  where
    external :: Use -> Quarter -> Either ContractError QuarterKey
    external purpose due = mkContractKey supplier
                                         customer
                                         equipment
                                         purpose
                                         due
                                         ()

-- | Read both ledgers at one observed boundary.
snapshotReading :: PriceTable -> Snapshot Market -> MarketReading
snapshotReading prices snapshot = Reading
  { readPrices    = prices
  , readTerm      = snapTerm snapshot
  , readLedger    = snapAccounts snapshot
  , readContracts = snapContracts snapshot
  , readEvents    = marketEvents
  }

-- | Both market boundaries from each observed quarter, in execution order.
data MarketObservations = MarketObservations
  { marketRoles :: !Roles           -- ^ The checked production roles used by the seller.
  , beforeSales :: ![MarketReading] -- ^ Open cohorts before deliveries.
  , afterSales  :: ![MarketReading] -- ^ Fulfilled cohorts and booked deliveries.
  }

-- | Run both producers through three quarters and retain the two market boundaries.
runMarket :: IO MarketObservations
runMarket = do
  let sectors :: Set.Set SectorId
      sectors = Set.fromList [supplier, customer]

  products <- requireRight (identityProducts sectors)
  roles    <- requireRight (mkRoles products Set.empty Nothing)
  prices   <- requireRight $ mkPriceTable (Map.singleton equipment 1)
  cohorts  <- requireRight openingCohorts

  let opening :: Context.Entries (HatBase AccountKey)
      opening = openingStock (party supplier)
                             equipment
                             1
                             100

      input :: Setup Market
      input = Setup
        { setupParams    = (roles, prices)
        , setupAgents    = Map.fromSet (const ()) sectors
        , setupShared    = ()
        , setupAccounts  = Context.atStart [opening]
        , setupContracts = Context.atStart (map (uncurry issueEntry) cohorts)
        }

      collect :: MarketObservations -> Snapshot Market -> MarketObservations
      collect observations snapshot = case snapWhen snapshot of
        After Inspect -> observations { beforeSales = current : beforeSales observations }
        After Sell    -> observations { afterSales = current : afterSales observations }
        _             -> observations
        where
          current :: MarketReading
          current = snapshotReading prices snapshot

  model    <- requireRight (mkModel @Market input)
  observed <- requireRight $ simulate model
                                      (Run (Quarter 0, Quarter 2) 1729)
                                      collect
                                      (MarketObservations roles [] [])

  let chronological :: MarketObservations
      chronological = observed
        { beforeSales = reverse (beforeSales observed)
        , afterSales  = reverse (afterSales observed)
        }
  length (beforeSales chronological) `shouldBe` 3
  length (afterSales chronological) `shouldBe` 3
  pure chronological

-- | Read the amount balance directly at the title and owner's key.
amountBalance :: AccountTitles -> SectorId -> MarketReading -> Quantity
amountBalance title sector current =
  getSigned $ readNet (readLedger current) (title, equipment, ownerOf sector, Amount)

------------------------------------------------------------------
-- * Expected observations
------------------------------------------------------------------

-- | Keep custom axes observable from issue through fulfillment and checked self supply.
spec :: Spec
spec = describe "model-defined periods and contract purposes" $ do
  before runMarket $ do
    -- Fails if cohort residuals on the same route mix the two investment purposes.
    it "keeps replacement and expansion outstanding separately" $ \observed -> do
      let open :: Use -> MarketReading -> Map.Map Quarter Quantity
          open purpose current = outstanding (readContracts current)
                                             supplier
                                             customer
                                             equipment
                                             purpose
      map (open Replacement) (beforeSales observed) `shouldBe`
        [Map.singleton (Quarter 0) 5, Map.singleton (Quarter 0) 3, Map.empty]
      map (open Expansion) (beforeSales observed) `shouldBe`
        [ Map.fromList [(Quarter 1, 7), (Quarter 2, 11)]
        , Map.fromList [(Quarter 1, 7), (Quarter 2, 11)]
        , Map.singleton (Quarter 2) 11 ]

    -- Fails if allocation merges the two investment purposes into one demand group.
    it "gives scarce stock to the prioritized purpose on a shared route" $ \observed -> do
      let currentQuarter :: [MarketReading]
          currentQuarter = filter ((== Quarter 1) . readTerm) (beforeSales observed)

          -- The previous sale left 98 units in stock. Release four for this policy probe.
          seller :: Seller AccountKey Use
          seller = (sellerAt (marketRoles observed) (Quarter 1))
            { sellerAllocation = priorityProportional (== (customer, Expansion))
            , sellerWithheld   = Withhold 94
            }

          expansion :: QuarterKey
          expansion = ContractKey supplier
                                  customer
                                  equipment
                                  Expansion
                                  (Quarter 1)

      length currentQuarter `shouldBe` 1
      map (dueDeliveries seller) currentQuarter `shouldBe` [[(expansion, 4)]]

    -- Fails if backlog omits overdue or current investment or includes future or material orders.
    it "counts both due capital purposes and excludes future and material cohorts" $ \observed -> do
      let backlog :: MarketReading -> Quantity
          backlog current = capitalBacklogOf current
                                             (Set.singleton supplier)
                                             equipment
                                             customer
      map backlog (beforeSales observed) `shouldBe` [5, 3 + 7, 11]

    -- Fails if either investment is booked outside Machinery or material is booked there.
    it "books investment in Machinery and input in RawMaterials" $ \observed -> do
      let deliveries :: MarketReading -> Quantity
          deliveries current = capitalDeliveryOf current equipment (party customer)

      map deliveries (afterSales observed) `shouldBe` [2, 3 + 7, 11]
      map (amountBalance RawMaterials customer) (afterSales observed) `shouldBe` [0, 13, 13]

    -- Fails if salesPostings bypasses the model callback for either self investment purpose.
    it "books both self investments through the model callback" $ \observed -> do
      let deliveries :: MarketReading -> Quantity
          deliveries current = capitalDeliveryOf current equipment (party supplier)

          revenue :: MarketReading -> Signed
          revenue current =
            readNet (readLedger current) (Sales, equipment, ownerOf supplier, Dollar)

      map deliveries (afterSales observed) `shouldBe` [0, 17, 19]
      map revenue (afterSales observed) `shouldBe`
        [Signed 2, Signed (2 + 3 + 7 + 13), Signed (2 + 3 + 7 + 13 + 11)]

    -- Fails if the observations or moved self cohort use an incorrect period.
    it "observes custom quarters and moves a checked material cohort forward" $ \observed -> do
      let selfMaterials :: MarketReading -> Map.Map Quarter Quantity
          selfMaterials current = outstanding (readContracts current)
                                              supplier
                                              supplier
                                              equipment
                                              Input

      map readTerm (afterSales observed) `shouldBe` [Quarter 0, Quarter 1, Quarter 2]
      map selfMaterials (beforeSales observed) `shouldBe` replicate 3 (Map.singleton (Quarter 2) 23)
      map (amountBalance RawMaterials supplier) (afterSales observed) `shouldBe` [0, 0, 23]

  -- Fails if either reserved value or a term beyond the fixture's limits is valid.
  it "bounds the quarter axis and excludes its reserved values" $ do
    termInDomain (Quarter (-8)) `shouldBe` True
    termInDomain (Quarter 8) `shouldBe` True
    termInDomain (wildcard :: Quarter) `shouldBe` False
    termInDomain (plank :: Quarter) `shouldBe` False
    termInDomain (Quarter (-10)) `shouldBe` False
    termInDomain (Quarter 10) `shouldBe` False

  -- Fails if a checked self constructor accepts a wildcard or the wrong class of purpose.
  it "rejects wildcard and wrong-class purposes at the checked self entrances" $ do
    let selfRoute :: Use -> Either ContractError (ValidRoute Use)
        selfRoute = mkSelfCapitalRoute supplier equipment

        selfKey :: Use -> Either ContractError QuarterKey
        selfKey purpose = mkSelfContractKey supplier
                                            equipment
                                            purpose
                                            (Quarter 0)
                                            ()

    selfRoute AnyUse `shouldBe` Left WildcardPurpose
    selfRoute Input `shouldBe` Left PurposeClassMismatch
    selfKey AnyUse `shouldBe` Left WildcardPurpose
    selfKey Replacement `shouldBe` Left PurposeClassMismatch
    selfKey Expansion `shouldBe` Left PurposeClassMismatch

  -- Fails if a self constructor checks only a whole wildcard or classifies a partial one first.
  it "rejects a partial wildcard before checking the purpose class" $ do
    let partialInput :: CompositeUse
        partialInput = CompositeUse (Input, AnyUse)

        partialInvestment :: CompositeUse
        partialInvestment = CompositeUse (Replacement, AnyUse)

    mkSelfCapitalRoute supplier equipment partialInput `shouldBe` Left WildcardPurpose
    mkSelfContractKey @(ContractKeyOf CompositeUse Quarter) supplier
                                                           equipment
                                                           partialInvestment
                                                           (Quarter 0)
                                                           ()
      `shouldBe` Left WildcardPurpose
