{-# LANGUAGE TypeApplications #-}

-- | Laws 9 and 10 of the contract example, independent input-derived valuation and run fixtures.
-- Test layer: public example, template and core; evaluator internals only inject the competing
-- sales failures. Read the checked table helpers first, then 'contractEconomySpec'.
module ContractEconomySpec (contractEconomySpec) where

import qualified Data.Text as Text
import ExchangeAlgebra.Algebra.Value (ValueError(..))
import Control.Monad (forM, forM_)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import ContractEconomy
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (CountUnit(..), Hat(Not), HatBase((:<)))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra.Posting (PostedError(..), postingAlg)
import qualified ExchangeAlgebra.Journal as Journal
import KitFixture (ownProductAccount)
import KitFixture (requireRight, termAt, shouldSatisfyLeft)
import qualified ExchangeAlgebra.Simulation.Template.Vocabulary.Keys as Keys
import ExchangeAlgebra.Simulation.Template.FixedPriceIO hiding (at, located)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractBase
                               , ContractKey
                               , ContractKeyOf(ContractKey, ckSupplier, ckCustomer) )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology
import ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation hiding (unitCost)
import qualified ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation as Valuation
import qualified ExchangeAlgebra.Simulation.Context as Context
import ExchangeAlgebra.Simulation.Eval.Internal hiding (Spec)
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(KeepAll), entries)
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Types
import qualified Oracle
import Test.Hspec

------------------------------------------------------------------
-- * Independent valuation
------------------------------------------------------------------

-- | Tables computed directly from input, without the example's resolved setup or stage values.
data Tables = Tables
  { tableCosts    :: CostTable     -- ^ Input-derived unit costs.
  , tablePrices   :: PriceTable    -- ^ Input prices for domestic and imported goods.
  , tableProducts :: ProductMap    -- ^ Domestic ownership of goods.
  , tableRecipe   :: Coefficients  -- ^ Domestic and imported requirements.
  }

-- | Resolves the oracle tables through the existing checked table constructors.
tablesOf :: Input -> IO Tables
tablesOf input = do
  products <- requireRight
            $ identityProducts
            $ Set.fromList
            $ map SectorId [1 .. producerCount input]

  Coefficients domestic <- requireRight
                         $ coefficientsFromRows products (domesticRows input)

  let -- Convert the checked domestic matrix to the same triples as the import rows.
      triples :: [(Good, SectorId, InputCoefficient)]
      triples = [(good, sector, value) | ((good, sector), value) <- Map.toAscList domestic]

      goods :: Set.Set Good
      goods = producedGoods products <> maybe Set.empty fsGoods (outside input)

  coefficients' <- requireRight
                 $ mkCoefficients (triples <> importRows input)

  prices' <- requireRight
           $ mkPriceTable
           $ Map.fromSet (const (unitPrice input)) goods

  costs' <- requireRight (mkCostTable coefficients' products prices')
  pure (Tables costs' prices' products coefficients')

-- | Maximum relative debit-credit difference for each note and owner, in exact Rational.
-- Domain: valid nonnegative postings, fixed-price input tables; owners 1,2,3,9.
-- Law 9/10 tolerance is 1e-15, after valuation rather than unvalued quantity summation.
imbalances :: Tables -> Journal.Journal (NoteT ContractEconomy) Double AccountBase -> IO [Rational]
imbalances tables journal = forM cases $ \(note, algebra, owner) -> do
  let recorded = algebra Journal..| note

  (debit, credit) <- requireRight
                   $ Oracle.valuedSides (\(_, _, heldBy, _) -> heldBy == owner)
                                        (costValue ownProductAccount (tableCosts tables)
                                                   (tablePrices tables)
                                                   (tableProducts tables))
                                        recorded

  pure (abs (debit - credit) / max 1 (abs debit))
  where
    cases :: [(NoteT ContractEconomy, Algebra.Alg Double AccountBase, Owner)]
    cases = [(note, algebra, Owner owner)
            | (note, algebra) <- HashMap.toList (Journal.toMap journal)
            , owner <- [1, 2, 3, 9]]

-- | Asserts the allowed relative error at every note and owner.
assertBalanced :: Tables -> Journal.Journal (NoteT ContractEconomy) Double AccountBase -> IO ()
assertBalanced tables journal = do
  differences <- imbalances tables journal
  differences `shouldSatisfy` (not . null)
  maximum (0 : differences) `shouldSatisfy` (<= 1 / 10 ^ (15 :: Int))

-- | The frozen period range and seed used by the regression fixtures.
exampleRun :: IO (Run Term)
exampleRun = do
  start <- termAt 0
  end   <- termAt 3
  pure (Run (start, end) 1729)

-- | Runs the public model with complete history and requires the requested final journals.
exampleReport :: Input -> IO (Report ContractEconomy, Journals ContractEconomy)
exampleReport input = do
  run <- exampleRun

  report <- requireRight
          $ runModelWith @ContractEconomy (withRetention KeepAll)
                                          input
                                          run
                                          (firmSeries <> finalJournals)

  journals <- requireJust "missing final journals"
            $ reportJournals report

  pure (report, journals)

-- | Requires a fixture value, reporting its absence through the existing Hspec failure helper.
requireJust :: String -> Maybe a -> IO a
requireJust message = requireRight . maybe (Left message) Right

-- | Literal stock sequence from D2 section 11.3, independent of the example implementation.
expectedStocks :: [Double]
expectedStocks = [5.8, 6.4, 6.6, 7.8, 7.4, 9.2, 8.2, 10.6]

------------------------------------------------------------------
-- * Competing failures
------------------------------------------------------------------

-- | Keeps only Sell active and injects two separately posted upper-bound imported issues.
-- The real sales stage sees domestic quantity 2 and imported residual 2B.
salesFixture :: Price -> IO (ModelSpec ContractEconomy, Run Term)
salesFixture price = do
  built <- requireRight (mkModel @ContractEconomy openInput)

  Eval.Spec standard <- requireRight
                        $ specOf
                        $ withRetention KeepAll built

  supplier <- requireJust "missing producer 1"
            $ Map.lookup (SectorId 1) (msAgents standard)

  ownGood supplier `shouldBe` Good 1
  term <- termAt 0

  let -- The domestic order delivers two units before the competing imported residual.
      domestic :: ContractKey
      domestic = ContractKey (SectorId 1)
                             (SectorId 2)
                             (Good 1)
                             Material
                             term

      -- The imported order accumulates B twice across distinct opening notes.
      imported :: ContractKey
      imported = ContractKey (SectorId 9)
                             (SectorId 1)
                             (Good 9)
                             Material
                             term

      -- Different notes retain B twice without coalescing an invalid 2B posting.
      opening :: Context.Opening ContractEconomy ContractBase
      opening = Context.openWith $ pure
        [ ((Init, term), 2 Context..@ (Context.Not Context.:< domestic))
        , ((Model Present, term),
           (2 ^ (900 :: Int) :: Double) Context..@ (Context.Not Context.:< imported))
        , ((Model Produce, term),
           (2 ^ (900 :: Int) :: Double) Context..@ (Context.Not Context.:< imported)) ]

      -- Keep only the real sales stage active, so its failure is located at StageIx 1.
      behavior :: Event -> Behavior ContractEconomy
      behavior Sell = Context.stage salesStage
      behavior _    = Off

      -- Inject both orders and domestic stock without running other stages.
      configured :: ModelSpec ContractEconomy
      configured = standard
        { msAgents        = Map.singleton (SectorId 1) supplier
            { ownPrice = price
              -- Zero cost isolates cash overflow from a competing domestic cost failure.
            , unitCost = 0 }
        , msBehavior      = behavior
        , msInitContracts = opening
        , msInitLedger    = Context.atStart
            [2 Context..@ (Context.Not Context.:< (Products, Good 1, Owner 1, Amount))] }

  price * 2 `shouldSatisfy` domesticWitness
  (2 ^ (900 :: Int) :: Double) * 2 `shouldSatisfy` (> (2 ^ (900 :: Int) :: Double))
  pure (configured, Run (term, term) 1729)
  where
    -- Only the normalized control has finite domestic cash; the failing price overflows.
    domesticWitness :: Double -> Bool
    domesticWitness value
      | price == 1 = value == 2
      | otherwise  = isInfinite value

-- | Freezes payload, term, active stage, agent and source under both execution strategies.
assertSalesFailure :: PostedError -> Price -> Expectation
assertSalesFailure expected price = do
  (configured, run) <- salesFixture price

  forM_ [Sequential, ParChunk 1] $ \strategy -> do
    specification <- requireRight (mkSpec configured { msPar = EvaluateBy strategy })
    specEventIndex specification Sell `shouldBe` Just (StageIx 1)

    case runAll specification
                run
                (\() _ -> ())
                () of
      Left (EvalPosted located) -> do
        locPayload located `shouldBe` expected
        locTerm located `shouldBe` Just (Text.pack (show (fst (runTerms run))))
        locStage located `shouldBe` Just (StageIx 1)
        locAgent located `shouldBe` Just (Text.pack (show (SectorId 1)))
        locSource located `shouldBe` Nothing
      Left problem              -> expectationFailure (show problem)
      Right _                   -> expectationFailure "sales fixture unexpectedly succeeded"

------------------------------------------------------------------
-- * Individual transactions
------------------------------------------------------------------

-- | Six domestic transactions and, for the open input, one import. Values come from the oracle.
transactions :: Input -> Tables -> Quantity -> IO [(String, Context.Entries AccountBase)]
transactions input tables quantity = do
  declared <- requireRight
            $ mkRoles (tableProducts tables)
                      (fdSectors (finalDemand input))
                      (outside input)

  cost1 <- requireJust "cost 1 missing"
         $ Valuation.unitCost (tableCosts tables) (SectorId 1)

  cost2 <- requireJust "cost 2 missing"
         $ Valuation.unitCost (tableCosts tables) (SectorId 2)

  let policy :: TechnologyPolicy AccountKey
      policy = leontief (tableRecipe tables)

      recipe1 :: Technology AccountBase
      recipe1 = recipe policy
                       SelfInputInProducts
                       (Keys.located (SectorId 1) ())
                       (Good 1)

      recipe2 :: Technology AccountBase
      recipe2 = recipe policy
                       SelfInputInProducts
                       (Keys.located (SectorId 2) ())
                       (Good 2)

      -- Apply the checked roles and input price to each material delivery.
      trade :: SectorId -> SectorId -> Good -> Trade AccountKey Purpose
      trade supplier customer good = Trade declared
                                           (Keys.located supplier ())
                                           (Keys.located customer ())
                                           good
                                           Material
                                           (unitPrice input)

      -- The open fixture adds a single foreign delivery to the six domestic transactions.
      imports :: [(String, Context.Entries AccountBase)]
      imports = case outside input of
        Nothing -> []
        Just _  -> [("import 9->1", importDelivery (trade (SectorId 9) (SectorId 1) (Good 9))
                                                   quantity)]

  pure $ [ ("sale 1->2", sale (trade (SectorId 1) (SectorId 2) (Good 1)) cost1 quantity)
         , ("sale 2->3", sale (trade (SectorId 2) (SectorId 3) (Good 2)) cost2 quantity)
         , ("consumption 3", consumption (Keys.located (SectorId 3) ())
                                         (Good 1)
                                         (unitPrice input)
                                         quantity)
         , ("production 1", outputFrom recipe1 quantity)
         , ("production 2", outputFrom recipe2 quantity)
         , ("opening 1", openingStock (Keys.located (SectorId 1) ())
                                      (Good 1)
                                      cost1
                                      quantity
              Context..+ openingCash (Keys.located (SectorId 1) ()) quantity) ] <> imports

------------------------------------------------------------------
-- * Laws 9 and 10
------------------------------------------------------------------

-- | Runs frozen regression fixtures; no premise is skipped or marked pending.
contractEconomySpec :: Spec
contractEconomySpec = describe "R6c ContractEconomy" $ do
  it "records cumulative import quantities for each producer" $ do
    run <- exampleRun
    let (firstTerm, lastTerm) = runTerms run

        periods :: Quantity
        periods = fromIntegral (unTerm lastTerm - unTerm firstTerm + 1)

    forM_ [(closedInput, False), (openInput, True)] $ \(input, expectsImports) -> do
      let importedGoods :: [Good]
          importedGoods = maybe [] (Set.toAscList . fsGoods) (outside input)

          expectedQuantity :: Int -> Quantity
          expectedQuantity producer = periods * steadyOutput input
                                    * sum [importCoefficient
                                          | (_, sector, importCoefficient) <- importRows input
                                          , sector == SectorId producer]

          expectedByProducer :: [(Int, Quantity)]
          expectedByProducer = [(producer, expectedQuantity producer)
                               | producer <- [1 .. producerCount input]]

          expectedTotal :: Quantity
          expectedTotal = sum (map snd expectedByProducer)

      (outside input /= Nothing) `shouldBe` expectsImports
      case outside input of
        Nothing -> expectedTotal `shouldBe` 0
        Just _  -> expectedTotal `shouldSatisfy` (> 0)

      (_, journals) <- exampleReport input
      forM_ expectedByProducer $ \(producer, expected) -> do
        let actual :: Quantity
            actual = Journal.norm
                   $ Journal.projWithBase [Not :< (RawMaterials, good, Owner producer, Amount)
                                          | good <- importedGoods]
                                          (accountJournal journals)

        abs (actual - expected) `shouldSatisfy` (<= 1e-12)

  forM_ [("closed", closedInput, 0, 0), ("open", openInput, 16, 18)] $
    \(label, input, outsideCount, cohortCount) -> describe ("law 9 " <> label) $ do
      it "balances every opening and event note for each owner" $ do
        tables        <- tablesOf input
        (_, journals) <- exampleReport input
        assertBalanced tables (accountJournal journals)

      it "freezes foreign account and cohort algebra entry counts" $ do
        (_, journals) <- exampleReport input

        -- Count note-local algebra entries, including repeated cohort keys.
        let foreignAccounts = [() | (_, (_, _, owner, _), _) <- entries (accountJournal journals)
                                  , owner == Owner 9]

            foreignContracts = [() | (_, key, _) <- entries (contractJournal journals)
                                   , ckSupplier key == SectorId 9 || ckCustomer key == SectorId 9]

        length foreignAccounts `shouldBe` outsideCount
        length foreignContracts `shouldBe` cohortCount

      it "freezes stocks and 13 notes in both journals" $ do
        (report, journals) <- exampleReport input

        let stocks = map obsValue (reportRows report)

        length stocks `shouldBe` length expectedStocks
        forM_ (zip stocks expectedStocks) $ \(actual, expected) ->
          abs (actual - expected) `shouldSatisfy` (<= 1e-12)

        let accountNotes = HashMap.size
                         $ Journal.toMap
                         $ accountJournal journals

            contractNotes = HashMap.size
                          $ Journal.toMap
                          $ contractJournal journals

        accountNotes `shouldBe` 13
        contractNotes `shouldBe` 13

      it "consumes all final-user products" $ do
        (_, journals) <- exampleReport input

        forM_ [0 .. 3] $ \number -> do
          term <- termAt number

          forM_ [Good 1, Good 2] $ \good -> do
            let key = (Products, good, Owner 3, Amount)

                -- Holdings at the end of this term, including all earlier flows.
                throughTerm :: Journal.Journal (NoteT ContractEconomy) Double AccountBase
                throughTerm = Journal.filterWithNote (\(_, at) _ -> at <= term)
                                                    (accountJournal journals)

                -- Select this good for the final user without losing receipt evidence.
                selected :: Journal.Journal (NoteT ContractEconomy) Double AccountBase
                selected = Journal.projWithBase [Algebra.HatNot :< key] throughTerm

            balance <- requireRight (Oracle.balanceMap selected)
            Map.lookup key balance `shouldBe` Just 0

      it "records each term's ConsumptionExpenditure increment" $ do
        (_, journals) <- exampleReport input

        forM_ [0 .. 3] $ \number -> do
          term <- termAt number
          let consumptionNote = Oracle.flowOf (Model Consume, term) (accountJournal journals)

          expense <- requireRight (Oracle.balanceMap consumptionNote)

          forM_ ([(Good 1, 2), (Good 2, 1)] :: [(Good, Quantity)]) $ \(good, purchased) -> do
            let expenseKey = (ConsumptionExpenditure, good, Owner 3, Dollar)

            Map.lookup expenseKey expense `shouldBe` Just (toRational purchased)

      it "freezes the active events and their actual positions" $ do
        built         <- requireRight (mkModel @ContractEconomy input)
        specification <- requireRight (specOf built)
        let events = [minBound .. maxBound] :: [Event]

        events `shouldBe` [Present, Sell, Produce, Order, Consume]
        map (specEventIndex specification) events `shouldBe` map (Just . StageIx) [1 .. 5]
        run <- exampleRun

        -- Collect the actual committed event snapshots, in evaluator order.
        observed <- requireRight $ simulate built
                                            run
                                            (\seen snapshot -> snapWhen snapshot : seen)
                                            []

        [event | After event <- reverse observed] `shouldBe` concat (replicate 4 events)

  it "law 9 inputs agree on every non-function field except outside and importRows" $ do
    producerCount openInput `shouldBe` producerCount closedInput
    domesticRows openInput `shouldBe` domesticRows closedInput
    finalDemand openInput `shouldBe` finalDemand closedInput
    steadyOutput openInput `shouldBe` steadyOutput closedInput
    initialStock openInput `shouldBe` initialStock closedInput
    initialCash openInput `shouldBe` initialCash closedInput
    unitPrice openInput `shouldBe` unitPrice closedInput
    floorOf openInput `shouldBe` floorOf closedInput
    outside closedInput `shouldBe` Nothing
    outside openInput `shouldBe` Just (ForeignSupply (SectorId 9) (Set.singleton (Good 9)))
    importRows closedInput `shouldBe` []
    importRows openInput `shouldBe` [(Good 9, SectorId 1, 0.2), (Good 9, SectorId 2, 0.1)]

  it "law 9 rejects import rows without an outside supplier" $
    economySetup closedInput { importRows = importRows openInput } `shouldSatisfyLeft` \problem ->
      case problem of
        RolesRejected (UnproducedInputGoods goods) -> goods == Set.singleton (Good 9)
        _                                          -> False

  it "law 9 rejects NaN floor" $
    economySetup closedInput { floorOf = 0/0 } `shouldSatisfyLeft` \problem -> case problem of
      InvalidFloor value -> isNaN value
      _                  -> False

  forM_ [-1, 0/0] $ \plannedOutput ->
    it ("law 9 rejects SP " <> show plannedOutput) $
      economySetup closedInput { steadyOutput = plannedOutput } `shouldSatisfyLeft` \problem ->
        case problem of
          InvalidSteadyOutput value -> value == plannedOutput
                                       || (isNaN value && isNaN plannedOutput)
          _                         -> False

  it "law 9 rejects a demand addition in term 9 outside terms 0-3" $ do
    term9 <- termAt 9
    run   <- exampleRun

    let input = closedInput
          { finalDemand = (finalDemand closedInput)
              { fdAdditions = Map.singleton (SectorId 3, Good 1, term9) 1 } }

    runModel @ContractEconomy input run firmSeries `shouldSatisfyLeft` \problem -> case problem of
      RunRejected (DemandRejected (DemandAdditionOutsideRun actual)) -> actual == term9
      _                                                              -> False

  it "law 9 rejects domestic NonFinite before imported AboveBound" $
    assertSalesFailure (InvalidValue NonFiniteValue) 1e308

  it "law 9 reaches imported AboveBound after normalizing domestic price" $
    assertSalesFailure AboveBound 1

  forM_ [("closed", closedInput, 6), ("open", openInput, 7)] $ \(label, input, count) ->
    forM_ [0, 0.5, 1/3] $ \quantity ->
      -- Open transaction 2 has the same consumption posting as closed transaction 2, tested there.
      forM_ [index | index <- [0 .. count - 1], not (label == "open" && index == 2)] $ \index ->
        it ("law 10 " <> label <> " transaction " <> show index
             <> " quantity " <> show quantity) $ do
          tables <- tablesOf input
          trades <- transactions input tables quantity
          length trades `shouldBe` count

          case drop index trades of
            (_, transaction) : _ -> do
              posting <- requireRight (Context.entriesPosting transaction)
              term    <- termAt 0
              let recorded = postingAlg posting Journal..| (Model Sell, term)
              if quantity == 0
                then Journal.toMap recorded `shouldSatisfy` HashMap.null
                else assertBalanced tables recorded
            []                   -> expectationFailure "missing transaction fixture"

  forM_ [("closed", closedInput, 1, 6), ("open", openInput, 2, 7)] $
    \(label, base, expectedCost, count) ->
      it ("law 10 " <> label <> " compares nonzero binary-exact values strictly") $ do
        -- Half self-input and quarter cross-input give exact nonzero costs at price two.
        -- In the open fixture, each quarter import raises unit cost from one to two.
        let input = base
              { domesticRows = [[0.5, 0.25], [0.25, 0.5]]
              , unitPrice    = 2
              , importRows   = [(good, sector, 0.25) | (good, sector, _) <- importRows base] }

        tables <- tablesOf input
        Valuation.unitCost (tableCosts tables) (SectorId 1) `shouldBe` Just expectedCost
        Valuation.unitCost (tableCosts tables) (SectorId 2) `shouldBe` Just expectedCost
        trades <- transactions input tables 0.5
        term   <- termAt 0
        length trades `shouldBe` count

        forM_ trades $ \(_, transaction) -> do
          posting     <- requireRight (Context.entriesPosting transaction)
          differences <- imbalances tables (postingAlg posting Journal..| (Model Sell, term))
          differences `shouldSatisfy` all (== 0)
