{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Laws for extended account and contract keys, checked on the indexed ledgers.
module TemplatePolySpec (templatePolySpec) where

import Control.DeepSeq (NFData)
import Data.Bifunctor (first)
import Data.Binary (Binary)
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Hashable (Hashable(..))
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import qualified Test.QuickCheck as QC
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Algebra.Base
  (BaseClass, CountUnit(..), Element(..), HasElementKeys(..), HatBase((:<)))
import qualified ExchangeAlgebra.Algebra.Base as EA
import ExchangeAlgebra.Algebra.Element (matchesQuery)
import ExchangeAlgebra.Algebra.Posting (Posting)
import ExchangeAlgebra.Simulation.Context (entriesPosting)
import qualified ExchangeAlgebra.Simulation.Context as Context
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..), Sig)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Model ( ModelSig(..)
                      , Obs(..)
                      , Observation
                      , When(TermEnd)
                      , reportRows
                      , runModel )
import ExchangeAlgebra.Simulation.Types ( KitEvent(..)
                      , NumericError
                      , Readers(..)
                      , Signed(..)
                      , Term
                      , readersOf
                      , toTerm )
import ExchangeAlgebra.Simulation.Template.FixedPriceIO
import ExchangeAlgebra.Simulation.Template.FixedPrice.Readout
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Technology, mkCoefficients
                                                                  , unitRecipe )
import ExchangeAlgebra.Simulation.Template.Trade.Contract
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( identityProducts, mkProductMap
                                                              , ownerOf )
import KitFixture (requireRight)

-- | Where an account lies; a negative number is the wildcard.
newtype Region = Region Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

instance Hashable Region where
  hashWithSalt salt (Region n) = hashWithSalt salt n

instance Element Region where
  wildcard = Region (-1)

instance BaseClass Region

-- | The four axes and a region.
data RegionalKey = RegionalKey !AccountKey !Region
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (NFData)

instance Hashable RegionalKey where
  hashWithSalt salt (RegionalKey four region) = salt `hashWithSalt` four `hashWithSalt` region

-- | Wildcards are read axis by axis, as for a tuple: a query with only the unit open selects
-- every unit of the same title, good, owner, and region.
instance Element RegionalKey where
  wildcard = RegionalKey wildcard wildcard
  haveWildcard (RegionalKey four region) = haveWildcard four || haveWildcard region
  equal (RegionalKey four region) (RegionalKey four' region') =
    equal four four' && equal region region'
  ignoreWildcard (RegionalKey four region) (RegionalKey four' region') =
    RegionalKey (ignoreWildcard four four') (ignoreWildcard region region')

instance BaseClass RegionalKey

instance AccountAxes RegionalKey where
  type Rest RegionalKey = Region
  account title good owner unit = RegionalKey (title, good, owner, unit)
  axes (RegionalKey four _) = four
  rest (RegionalKey _ region) = region

instance ExBaseClass (HatBase RegionalKey) where
  getAccountTitle (_ :< RegionalKey (title, _, _, _) _) = title
  setAccountTitle (h :< RegionalKey (_, g, o, u) r) title = h :< RegionalKey (title, g, o, u) r

instance Partition (HatBase RegionalKey) where
  type PartKey (HatBase RegionalKey) = Owner
  partKey (_ :: Proxy (HatBase RegionalKey)) (RegionalKey (_, _, owner, _) _) = owner
  type Group (HatBase RegionalKey) = Owner
  groupOf _ = id

-- | Distinguish cohorts on the same route and due date.
data Lot
  = AnyLot  -- ^ Query any lot.
  | Lot !Int -- ^ Identify one concrete lot.
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, NFData)

instance Element Lot where wildcard = AnyLot

-- | The present contract key and the lot the order belongs to.
data LotKey = LotKey !ContractKey !Lot
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Hashable, NFData)

-- | Lot identity sorts before the contract axes, so key order need not be due order.
instance Ord LotKey where
  compare (LotKey key lot) (LotKey key' lot') = compare (lot, key) (lot', key')

instance Element LotKey where
  wildcard = LotKey wildcard wildcard
  haveWildcard (LotKey key lot) = haveWildcard key || haveWildcard lot
  equal (LotKey key lot) (LotKey key' lot') = equal key key' && equal lot lot'
  ignoreWildcard (LotKey key lot) (LotKey key' lot') =
    LotKey (ignoreWildcard key key') (ignoreWildcard lot lot')

instance BaseClass LotKey

instance HasElementKeys LotKey where
  toElementKeys (LotKey key lot) = toElementKeys key <> toElementKeys lot

instance ContractAxes LotKey where
  type ContractRest LotKey = Lot
  type ContractPurpose LotKey = Purpose
  type ContractTerm LotKey = Term
  contract supplier customer good purpose due lot =
    LotKey (ContractKey supplier customer good purpose due) lot
  coordinates (LotKey key _) = coordinates key
  contractRest (LotKey _ lot) = lot

-- | One component per supplier-customer route, grouped by supplier, as the present ledger.
instance Partition (HatBase LotKey) where
  type PartKey (HatBase LotKey) = (SectorId, SectorId)
  partKey _ (LotKey key _) = (ckSupplier key, ckCustomer key)
  type Group (HatBase LotKey) = SectorId
  groupOf _ (supplier, _) = supplier

-- | The same product and owner, held in two separate locations.
north :: Party RegionalKey
north = Party (SectorId 1) (Owner 42) (\_ _ -> Region 1)

-- | The other producer shares the northern owner and keeps stock in a separate region.
south :: Party RegionalKey
south = Party (SectorId 2) (Owner 42) (\_ _ -> Region 2)

-- | Product shared by the two firms in the market fixtures.
productGood :: Good
productGood = Good 1

-- | The opening time of the market fixtures and two-sector run.
start :: Term
start = toTerm 0

-- | Lots differ only on the coordinate added by the model.
lotKey :: Int -> Term -> LotKey
lotKey = deliveryLot Material

-- | Material and capital demand can coexist for the same customer and good.
deliveryLot :: Purpose -> Int -> Term -> LotKey
deliveryLot purpose lot due =
  LotKey (ContractKey (SectorId 1) (SectorId 2) productGood purpose due) (Lot lot)

-- | Give every contract its own issue before reading the indexed residuals.
openLots :: [(LotKey, Quantity)] -> IO (ContractReaders () LotKey)
openLots lots = do
  postings <- requireRight $ traverse (uncurry issue) lots
  pure $ readersOf $ foldl' (flip (Indexed.post (Init, start))) Indexed.emptyLedger postings

-- | Two producers of the same good hold distinct stocks under one owner.
market :: IO (Seller RegionalKey Purpose, Reading () Term RegionalKey LotKey)
market = do
  let sectors :: Set.Set SectorId
      sectors = Set.fromList [SectorId 1, SectorId 2]
  products <- requireRight $ mkProductMap sectors (Map.fromSet (const productGood) sectors)
  roles    <- requireRight $ mkRoles products Set.empty Nothing
  prices   <- requireRight $ mkPriceTable (Map.singleton productGood 2)

  let stocks :: Context.Entries (HatBase RegionalKey)
      stocks = openingStock north productGood 1 5 <> openingStock south productGood 1 9
  opening   <- requireRight $ entriesPosting stocks
  contracts <- openLots [(lotKey 1 start, 4), (lotKey 2 start, 7)]

  let accounts :: Indexed.Ledger (KitEvent (), Term) (HatBase RegionalKey)
      accounts = Indexed.post (Init, start) opening Indexed.emptyLedger

      seller :: Seller RegionalKey Purpose
      seller = Seller roles north productGood 2 1 0 proportional WithholdNone
  pure (seller, Reading prices start (readersOf accounts) contracts (FlowEvents [()] () () ()))

------------------------------------------------------------------
-- * Key laws
------------------------------------------------------------------

-- | A concrete extra coordinate and its matching and nonmatching query coordinates.
type RestQueries r = (r, [(r, Bool)])

-- | All concrete units in the EA key representation.
concreteUnits :: [Unit]
concreteUnits = [Yen, Dollar, Euro, CNY, Amount]

-- | Generate a concrete key and a different account title for a change of title.
accountSample :: QC.Gen (AccountKey, AccountTitles)
accountSample = do
  let titles = [Cash, Products, RawMaterials, Machinery, Sales]
  title   <- QC.elements titles
  changed <- QC.elements (filter (/= title) titles)
  good    <- Good <$> QC.chooseInt (0, 1000)
  owner   <- Owner <$> QC.chooseInt (0, 1000)
  unit    <- QC.elements concreteUnits

  pure ((title, good, owner, unit), changed)

-- | Generate a region and queries that open it or name a different region.
regionQueries :: QC.Gen (RestQueries Region)
regionQueries = do
  place <- QC.chooseInt (0, 1000)
  pure (Region place, [(wildcard, True), (Region (place + 1), False)])

-- | Account construction, decomposition, partitioning, and matching preserve each axis.
-- The generator supplies concrete stored coordinates, except for the good of a money
-- key. The raw constructor supplies the independent expected key. All comparisons
-- are exact. This law applies to both the default and regional keys.
accountKeyLaws :: forall k. ( OwnerPartitioned k, ExBaseClass (HatBase k)
                            , TitleOf (HatBase k) ~ AccountTitles
                            , Eq (Rest k), Show (Rest k) )
               => (AccountKey -> Rest k -> k)
               -> QC.Gen (RestQueries (Rest k))
               -> QC.Property
accountKeyLaws raw extra = QC.forAll ((,) <$> accountSample <*> extra) $
  \((four, changed), (place, placeQueries)) ->
    let (title, Good good, Owner owner, unit) = four
        newTitle :: AccountKey
        newTitle = (changed, Good good, Owner owner, unit)

        base :: k
        base = raw four place

        built :: k
        built = account title
                        (Good good)
                        (Owner owner)
                        unit
                        place

        rebuilt :: k
        rebuilt = case axes base of
          (t, g, o, u) -> account t
                                 g
                                 o
                                 u
                                 (rest base)

        moneyBase :: k
        moneyBase = raw (Cash, wildcard, Owner owner, Dollar) place

        query :: AccountKey -> Bool -> QC.Property
        query coordinates' expected = matchesQuery (raw coordinates' place) base QC.=== expected

        concreteMoney :: k
        concreteMoney = raw (Cash, Good good, Owner owner, Dollar) place

        openUnit :: Unit -> QC.Property
        openUnit storedUnit = matchesQuery
          (raw (title, Good good, Owner owner, wildcard) place)
          (raw (title, Good good, Owner owner, storedUnit) place) QC.=== True

    in QC.conjoin
      [ QC.counterexample "constructor and projections" $ QC.conjoin
          [ built QC.=== base
          , axes built QC.=== four
          , rest built QC.=== place
          , rebuilt QC.=== base ]
      , QC.counterexample "owner partition" $
          partKey (Proxy :: Proxy (HatBase k)) base QC.=== Owner owner
      , QC.counterexample "replacing only the title preserves the hat and every other axis" $
          QC.conjoin
            [ setAccountTitle (side :< base) changed QC.=== (side :< raw newTitle place)
            | side <- [EA.Not, EA.Hat] ]
      , QC.counterexample "stored wildcard good is literal in a one-way query" $ QC.conjoin
          [ matchesQuery concreteMoney moneyBase QC.=== False
          , matchesQuery moneyBase moneyBase QC.=== True
          , matchesQuery moneyBase concreteMoney QC.=== True ]
      , QC.counterexample "each account coordinate can be opened, and differences are rejected" $
          QC.conjoin
            ( [ query (wildcard, Good good, Owner owner, unit) True
              , query (title, wildcard, Owner owner, unit) True
              , query (title, Good good, wildcard, unit) True
              , query newTitle False
              , query (title, Good (good + 1), Owner owner, unit) False
              , query (title, Good good, Owner (owner + 1), unit) False ]
              <> map openUnit concreteUnits
              <> [ query (changed, Good good, Owner owner, wildcard) False
                 , query (title, Good (good + 1), Owner owner, wildcard) False
                 , query (title, Good good, Owner (owner + 1), wildcard) False ]
              <> [ query (title, Good good, Owner owner, otherUnit) False
                 | otherUnit <- filter (/= unit) concreteUnits ]
              <> [ matchesQuery (raw four otherPlace) base QC.=== expected
                 | (otherPlace, expected) <- placeQueries ]
              <> [ matchesQuery (raw (title, Good good, Owner owner, wildcard) otherPlace)
                                base QC.=== expected
                 | (otherPlace, expected) <- placeQueries ] ) ]

-- | The five fixed coordinates of a contract key.
type ContractCoordinates = (SectorId, SectorId, Good, Purpose, Term)

-- | Generate concrete route IDs, goods, purposes, and nonnegative due terms.
contractSample :: QC.Gen (ContractCoordinates, Term)
contractSample = do
  supplier <- SectorId <$> QC.chooseInt (0, 1000)
  customer <- SectorId <$> QC.chooseInt (0, 1000)
  good     <- Good <$> QC.chooseInt (0, 1000)
  purpose  <- QC.elements [Material, Capital]
  due      <- QC.choose (0, 1000)

  pure ((supplier, customer, good, purpose, toTerm due), toTerm (due + 1))

-- | Generate a contract lot and queries that open the lot or name a different lot.
lotQueries :: QC.Gen (RestQueries Lot)
lotQueries = do
  number <- QC.chooseInt (0, 1000)
  pure (Lot number, [(AnyLot, True), (Lot (number + 1), False)])

-- | Read and rebuild a concrete contract key without losing its route, due term or lot.
-- The raw constructor supplies the independent expected key. Match whole and partial
-- query wildcards and reject a change to any concrete coordinate. All comparisons are
-- exact for both the default and lot keys.
contractKeyLaws :: forall k. ( ContractLedger k
                             , ContractPurpose k ~ Purpose
                             , ContractTerm k ~ Term
                             , Eq (ContractRest k)
                             , Show (ContractRest k) )
                => (ContractCoordinates -> ContractRest k -> k)
                -> QC.Gen (RestQueries (ContractRest k))
                -> QC.Property
contractKeyLaws raw extra = QC.forAll ((,) <$> contractSample <*> extra) $
  \((five, nextDue), (extraPart, extraQueries)) ->
    let (SectorId supplier, SectorId customer, Good good, purpose, due) = five
        base :: k
        base = raw five extraPart

        built :: k
        built = contract (SectorId supplier)
                         (SectorId customer)
                         (Good good)
                         purpose
                         due
                         extraPart

        rebuilt :: k
        rebuilt = case coordinates base of
          (s, c, g, p, d) -> contract s
                                     c
                                     g
                                     p
                                     d
                                     (contractRest base)

        otherPurpose :: Purpose
        otherPurpose
          | purpose == Capital = Material
          | otherwise          = Capital

        query :: ContractCoordinates -> Bool -> QC.Property
        query coordinates' expected =
          matchesQuery (raw coordinates' extraPart) base QC.=== expected

    in QC.conjoin
      [ QC.counterexample "constructor and projections" $ QC.conjoin
          [ built QC.=== base
          , coordinates built QC.=== five
          , contractRest built QC.=== extraPart
          , rebuilt QC.=== base ]
      , QC.counterexample "partition by route and group by supplier" $ QC.conjoin
          [ partKey (Proxy :: Proxy (HatBase k)) base QC.=== (SectorId supplier, SectorId customer)
          , groupOf (Proxy :: Proxy (HatBase k)) (SectorId supplier, SectorId customer)
              QC.=== SectorId supplier ]
      , QC.counterexample "each contract coordinate can be opened, and differences are rejected" $
          QC.conjoin
            ( [ matchesQuery wildcard base QC.=== True
              , query (wildcard, SectorId customer, Good good, purpose, due) True
              , query (SectorId supplier, wildcard, Good good, purpose, due) True
              , query (SectorId supplier, SectorId customer, wildcard, purpose, due) True
              , query (SectorId supplier, SectorId customer, Good good, wildcard, due) True
              , query (SectorId supplier, SectorId customer, Good good, purpose, wildcard) True
              , query (wildcard, SectorId (customer + 1), Good good, purpose, due) False
              , query (SectorId (supplier + 1), wildcard, Good good, purpose, due) False
              , query (SectorId supplier, SectorId customer, wildcard, otherPurpose, due) False
              , query (SectorId supplier, SectorId customer, Good good, wildcard, nextDue) False
              , query (SectorId supplier, SectorId customer, Good (good + 1), purpose, wildcard)
                      False ]
              <> [ matchesQuery (raw five otherPart) base QC.=== expected
                 | (otherPart, expected) <- extraQueries ]
              <> [ matchesQuery
                     (raw (SectorId supplier, SectorId customer, Good good, otherPurpose, due)
                          otherPart)
                     base QC.=== False
                 | (otherPart, _) <- extraQueries ] ) ]

-- | Build a default contract key without using its class methods.
rawContract :: ContractCoordinates -> ContractKey
rawContract (supplier, customer, good, purpose, due) =
  ContractKey supplier
              customer
              good
              purpose
              due

-- | Build a lot key without using its class methods.
rawLot :: ContractCoordinates -> Lot -> LotKey
rawLot five = LotKey (rawContract five)

------------------------------------------------------------------
-- * Two-sector run over either account key
------------------------------------------------------------------

-- | Run production before executing the sale in every term.
data Event
  = Produce -- ^ Add each firm's gross output.
  | Sell    -- ^ Transfer output and cash along the fixture's sales route.
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Keep each firm's posting coordinates and production recipe fixed during the run.
data Firm a = Firm
  { holder     :: !(Party a)               -- ^ Party that holds the firm's accounts.
  , ownGood    :: !Good                    -- ^ Good produced by this firm.
  , recipeUnit :: !(Technology (HatBase a)) -- ^ Ledger entries for one unit of output.
  , buyer      :: !(Maybe (Party a))       -- ^ Customer when this firm supplies the sales route.
  }

-- | Execute the same fixture with either accounting-key representation.
data Economy a

instance ( OwnerPartitioned a, NFData (Group (HatBase a)), ExBaseClass (HatBase a)
         , Typeable a, NFData a, Show a ) => ModelSig (Economy a) where
  type EventT (Economy a) = Event
  type KeyT (Economy a) = SectorId
  type BaseT (Economy a) = HatBase a
  type ParamsT (Economy a) = Roles
  type AgentParamsT (Economy a) = Firm a
  stageOf _ Produce = Context.stage $ do
    unit <- Context.own recipeUnit
    Context.post (outputFrom unit 2.25)
  stageOf _ Sell = Context.stage sellStage

-- | Sell 0.75 units at 1.375 per unit, with an input cost of 0.5 per unit.
sellStage :: (Sig (Economy a), AccountAxes a) => Context.Act (Economy a) ()
sellStage = do
  firm  <- Context.own id
  roles <- Context.param id

  case buyer firm of
    Nothing -> pure ()
    Just customer -> do
      let trade = Trade { tradeRoles    = roles
                        , tradeSupplier = holder firm
                        , tradeCustomer = customer
                        , tradeGood     = ownGood firm
                        , tradePurpose  = Material
                        , tradePrice    = 1.375 }
      Context.post (sale trade 0.5 0.75)

-- | Run the same technology and transaction stages over either account base.
runEconomy :: forall a. (Sig (Economy a), AccountAxes a)
           => (SectorId -> Party a)
           -> Observation (Economy a)
           -> Either Text [Quantity]
runEconomy party observation = do
  let firstSector  = SectorId 1
      secondSector = SectorId 2
  products     <- first (Text.pack . show) $
    identityProducts (Set.fromList [firstSector, secondSector])
  roles        <- first (Text.pack . show) $ mkRoles products Set.empty Nothing
  coefficients <- first (Text.pack . show) $ mkCoefficients []

  let firm :: SectorId -> Good -> Maybe (Party a) -> Firm a
      firm sector good customer = Firm (party sector) good unit customer
        where
          unit :: Technology (HatBase a)
          unit = unitRecipe coefficients SelfInputInProducts (party sector) good

      opening :: Firm a -> Context.Entries (HatBase a)
      opening producer = openingStock (holder producer) (ownGood producer) 1.375 5.125

      firms :: Map.Map SectorId (Firm a)
      firms = Map.fromList
        [ (firstSector, firm firstSector (Good 1) (Just (party secondSector)))
        , (secondSector, firm secondSector (Good 2) Nothing) ]

      input :: Setup (Economy a)
      input = Setup { setupParams    = roles
                    , setupAgents    = firms
                    , setupShared    = ()
                    , setupAccounts  = Context.atStart (map opening (Map.elems firms))
                    , setupContracts = Context.atStart [] }
  report <- first (Text.pack . show) $
    runModel @(Economy a) input (Run (start, toTerm 5) 1729) observation
  pure (map obsValue (reportRows report))

-- | Look up the two firm accounts without using the party's key builder.
economyReadout :: forall a. Sig (Economy a)
               => (SectorId -> AccountKey -> a)
               -> Observation (Economy a)
economyReadout key = observeFirms TermEnd "stock" stock <> observeFirms TermEnd "cash" cash
  where
    stock :: SectorId -> Firm a -> AccountReaders Event Term a -> Quantity
    stock sector firm ledger =
      getSigned $ readNet ledger $ key sector (Products, ownGood firm, ownerOf sector, Amount)

    cash :: SectorId -> Firm a -> AccountReaders Event Term a -> Quantity
    cash sector _ ledger =
      getSigned $ readNet ledger $ key sector (Cash, wildcard, ownerOf sector, Dollar)

-- | The regional run places the firms in different regions.
runRegion :: SectorId -> Region
runRegion (SectorId sector) = Region sector

-- | A raw owner-and-region query, separate from the party's lookup and placement.
otherRegionStockRows :: SectorId
                     -> Firm RegionalKey
                     -> AccountReaders Event Term RegionalKey
                     -> Quantity
otherRegionStockRows sector firm ledger =
  fromIntegral $ length $ readQuery ledger (ownerOf sector) (EA.HatNot :< elsewhere)
  where
    elsewhere :: RegionalKey
    elsewhere = RegionalKey (Products, ownGood firm, ownerOf sector, wildcard) (otherRegion sector)

-- | Use the opposite region for a two-firm observation's query.
otherRegion :: SectorId -> Region
otherRegion sector
  | sector == SectorId 1 = Region 2
  | otherwise            = Region 1

-- | Compare quantities in their exact binary64 representation.
bits :: [Quantity] -> [Word64]
bits = map castDoubleToWord64

------------------------------------------------------------------
-- * Laws
------------------------------------------------------------------

-- | Check the class contracts and observe postings over extended keys.
templatePolySpec :: Spec
templatePolySpec = describe "extended account and contract coordinates" $ do
  prop "the default account key satisfies the axis laws" $
    accountKeyLaws @AccountKey const (pure ((), []))
  prop "the regional account key satisfies the axis laws" $
    accountKeyLaws RegionalKey regionQueries
  prop "the default contract key satisfies the axis laws" $
    contractKeyLaws (const . rawContract) (pure ((), []))
  prop "the lot contract key satisfies the axis laws" $
    contractKeyLaws rawLot lotQueries

  it "reads both regions by owner and one region by party with the unit open" $ do
    (_, boundary) <- market
    -- Only the northern balance is in dollars. The price is two dollars per unit.
    let dollars, units :: Context.Entries (HatBase RegionalKey)
        dollars = 10 Context..@ (Context.Not Context.:< at north Products productGood Dollar)
        units   = 9 Context..@ (Context.Not Context.:< at south Products productGood Amount)
    posted <- requireRight (entriesPosting (dollars <> units))
    let ledger :: Indexed.Ledger (KitEvent (), Term) (HatBase RegionalKey)
        ledger = Indexed.post (Init, start) posted Indexed.emptyLedger

        current :: Reading () Term RegionalKey LotKey
        current = boundary { readLedger = readersOf ledger }

        allPlaces :: RegionalKey
        allPlaces = RegionalKey (Products, productGood, Owner 42, wildcard) wildcard

        matches :: [(RegionalKey, Signed)]
        matches = readQuery (readLedger current) (Owner 42) (EA.HatNot :< allPlaces)
    Set.fromList [(rest key, getSigned value) | (key, value) <- matches]
      `shouldBe` Set.fromList [(Region 1, 10), (Region 2, 9)]
    stockOf current productGood north `shouldBe` Right 5
    productBalance current productGood south `shouldBe` 9

  it "splits one delivery across lots in key order and applies the floor afterwards" $ do
    (seller, current) <- market
    dueDeliveries seller current `shouldBe` [(lotKey 1 start, 4), (lotKey 2 start, 1)]
    dueDeliveries seller { sellerFloor = 2 } current `shouldBe` [(lotKey 1 start, 4)]

    -- In key order the Material quantities are 2^53, 1, 1. Left-associated binary64
    -- addition loses both ones; adding the ones first would give 2^53 + 2. Capital is
    -- a separate group with 2^53, so the literal shares from ten in stock are five each.
    -- FIFO fills the two earlier Material lots before the later one, which gets three.
    let later :: Term
        later = toTerm 1

        large :: Quantity
        large = 9007199254740992

        lateMaterial, earlyMaterial, nextMaterial, capital :: LotKey
        lateMaterial = lotKey 1 later
        earlyMaterial = lotKey 2 start
        nextMaterial = lotKey 3 start
        capital = deliveryLot Capital 4 start
    contracts <- openLots [(capital, large), (nextMaterial, 1),
                           (earlyMaterial, 1), (lateMaterial, large)]
    let tenInStock :: AccountReaders () Term RegionalKey
        tenInStock = (readLedger current) { readNet = const (Signed 10) }

        twoGroups :: Reading () Term RegionalKey LotKey
        twoGroups = current { readTerm = later, readLedger = tenInStock, readContracts = contracts }

        actual :: [(LotKey, Quantity)]
        actual = dueDeliveries seller twoGroups
    map fst actual `shouldBe` [lateMaterial, earlyMaterial, nextMaterial, capital]
    bits (map snd actual) `shouldBe` bits [3, 1, 1, 5]

  it "ships from the seller's stock and values goods at the selected producer's cost" $ do
    (seller, current) <- market
    let parties :: Counterparties LotKey RegionalKey
        parties key = (partyFor supplier, partyFor customer)
          where
            (supplier, customer, _, _, _) = coordinates key

        partyFor :: SectorId -> Party RegionalKey
        partyFor sector
          | sector == partySector north = north
          | otherwise                   = south
    (sales, closed) <- requireRight
                     $ salesPostings parties
                                     (cohortSale parties seller)
                                     seller
                                     current
    let note :: (KitEvent (), Term)
        note = (Model (), start)

        shipped :: AccountReaders () Term RegionalKey
        shipped = readersOf (Indexed.post note sales Indexed.emptyLedger)

        fulfilled :: ContractReaders () LotKey
        fulfilled = readersOf (Indexed.post note closed Indexed.emptyLedger)
    getSigned (readNet shipped (at north Products productGood Amount)) `shouldBe` (-5)
    getSigned (readNet shipped (at south Products productGood Amount)) `shouldBe` 0
    getSigned (readNet shipped (at south RawMaterials productGood Amount)) `shouldBe` 5
    let cashAt :: Region -> RegionalKey
        cashAt = RegionalKey (Cash, wildcard, Owner 42, Dollar)
    map (getSigned . readNet shipped . cashAt) [Region 1, Region 2] `shouldBe` [10, -10]
    map (getSigned . readNet fulfilled) [lotKey 1 start, lotKey 2 start] `shouldBe` [-4, -1]
    let sectors :: Set.Set SectorId
        sectors = Set.fromList [SectorId 1, SectorId 2]

        producer :: RegionalKey -> SectorId -> Bool
        producer key sector = (rest key, sector) `elem`
          [(Region 1, SectorId 1), (Region 2, SectorId 2)]
    products <- requireRight $ mkProductMap sectors (Map.fromSet (const productGood) sectors)
    coefficients <- requireRight $ mkCoefficients [(Good 3, SectorId 1, 0.5),
                                                  (Good 3, SectorId 2, 1.5)]
    prices <- requireRight $ mkPriceTable (Map.fromList [(Good 3, 2), (productGood, 4)])
    costs <- requireRight $ mkCostTable coefficients products prices
    let value :: Party RegionalKey -> Either NumericError Double
        value party = costValue producer
                                costs
                                prices
                                products
                                (at party Products productGood Amount)
                                1
    map value [north, south] `shouldBe` [Right 1, Right 3]

  it "matches the default run bit for bit and finds each firm's stock in its own region" $ do
    let plainParty :: SectorId -> Party AccountKey
        plainParty sector = located sector ()

        regionalParty :: SectorId -> Party RegionalKey
        regionalParty sector = located sector (runRegion sector)

        regionalKey :: SectorId -> AccountKey -> RegionalKey
        regionalKey sector key = RegionalKey key (runRegion sector)
    plain    <- requireRight $ runEconomy plainParty (economyReadout (const id))
    regional <- requireRight $ runEconomy regionalParty (economyReadout regionalKey)
    outside  <- requireRight
              $ runEconomy regionalParty
              $ observeFirms TermEnd "outside" otherRegionStockRows

    -- Each term opens with the prior stock, adds 2.25 and delivers 0.75 from firm 1.
    -- Firm 2 keeps its own full output. The cash changes by 0.75 * 1.375 per term.
    let expected :: [Quantity]
        expected = [ 6.625, 7.375, 1.03125, -1.03125
                   , 8.125, 9.625, 2.0625, -2.0625
                   , 9.625, 11.875, 3.09375, -3.09375
                   , 11.125, 14.125, 4.125, -4.125
                   , 12.625, 16.375, 5.15625, -5.15625
                   , 14.125, 18.625, 6.1875, -6.1875 ]
    bits plain `shouldBe` bits expected
    bits regional `shouldBe` bits plain
    bits outside `shouldBe` bits (replicate 12 0)

  it "rolls two cohorts through checked postings and entries with both lots intact" $ do
    let due :: Term
        due = toTerm 2

        oldFirst, oldSecond :: LotKey
        oldFirst = lotKey 7 start
        oldSecond = lotKey 9 (toTerm 1)

        note :: (KitEvent (), Term)
        note = (Model (), toTerm 1)

        keys :: [LotKey]
        keys = [oldFirst, oldSecond, lotKey 7 due, lotKey 9 due, lotKey 1 due]
    firstIssue  <- requireRight $ issue oldFirst 4
    secondIssue <- requireRight $ issue oldSecond 7
    moved       <- requireRight $ rollOver due [(oldFirst, 4), (oldSecond, 7)]
    entries     <- requireRight
                 $ entriesPosting (rollOverEntry due oldFirst 4 <> rollOverEntry due oldSecond 7)

    let opening :: Indexed.Ledger (KitEvent (), Term) (HatBase LotKey)
        opening = Indexed.post note secondIssue $ Indexed.post note firstIssue Indexed.emptyLedger

        residuals :: Posting Double (HatBase LotKey) -> [Quantity]
        residuals posting = map (getSigned . readNet ledger) keys
          where
            ledger :: ContractReaders () LotKey
            ledger = readersOf (Indexed.post note posting opening)
    residuals moved `shouldBe` [0, 0, 4, 7, 0]
    residuals entries `shouldBe` [0, 0, 4, 7, 0]
