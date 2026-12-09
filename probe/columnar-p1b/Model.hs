{-# LANGUAGE CPP #-}
#ifdef EA_COUNT_OWNERS
{-# LANGUAGE ExistentialQuantification #-}
#endif
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE TypeFamilies #-}

-- | Measure the public 'EJ.Journal' API on a sparse production and trade model
-- for comparison with other ledger representations. The network supplies the
-- model's fixed inputs, and the journal holds its accounting state. Start at
-- @main@ for the run or at the model section for the term operations.
--
-- Each term builds the opening, production, and sales and purchase entries,
-- reads their norm, transfers sales and purchases to gross profit, queries
-- every company's inventory and gross profit, and closes the ledger. The
-- explicitly netted closing balance supplies the next opening.
--
-- From the repository root, run
-- @stack exec sparse-trade-model -- 10000 +RTS -N1 -T@.
-- @-N1@ fixes one capability for comparable timings, and @-T@ enables the
-- RTS statistics used to measure live bytes. The difference between major
-- collections before and after build excludes the fixed inputs and opening
-- balance retained across both samples.
--
-- The reference-oracle checks every company's inventory and gross profit, and
-- the journal norm, in every term. It uses the network inputs, production
-- quantities, and opening constants in 'Double'. After the first term it uses
-- the EA opening norm only for the norm comparison. Each comparison allows
-- relative error of 1e-9 when the expected magnitude is at least 1 and
-- absolute error of 1e-9 below that magnitude.
module Model
    ( -- * Command-line entry point
      main
    ) where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Control.Monad (forM_, unless, when)
import Data.Binary (Binary)
import qualified Data.HashMap.Strict as HashMap
import Data.Hashable (Hashable)
import Data.Int (Int64)
import Data.IORef (newIORef, readIORef, writeIORef)
import Data.List (intercalate, nub, partition)
import qualified Data.Map.Strict as Map
import Data.Word (Word32, Word64)
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Accounting.Transfer
    ( TransferShare(Relabel)
    , TransferTable
    , TransferTableError
    , mkTransferTable
    , transferEntriesBy
    , (.->)
    , (|%)
    )
import ExchangeAlgebra.Algebra
    ( BaseClass
    , CountUnit(..)
    , Element(..)
    , Hat(..)
    , HatBase(..)
    , (.+)
    , (.@)
    )
import qualified ExchangeAlgebra.Algebra as EA
#ifdef EA_COUNT_BAR_WORK
import ExchangeAlgebra.Algebra.Core.Columnar (readBarWork)
#endif
#ifdef EA_COUNT_MATERIALIZE
import ExchangeAlgebra.Algebra.Core.Representation (readMaterializeCount)
#endif
import ExchangeAlgebra.Algebra.Value (MoneyDouble(..))
import qualified ExchangeAlgebra.Journal as EJ
import ExchangeAlgebra.Journal (Note(..), (.|))
import qualified ExchangeAlgebra.Simulation.Network as Network
#ifdef COLUMNAR
import qualified Data.Binary as Binary
import qualified Algebra.ColumnarProbeSpec as IndexCases
import qualified BarResult
import qualified ExchangeAlgebra.Algebra.Core.Representation as Core
import ExchangeAlgebra.Journal.Core.Representation (columnarJournalCounts)
#endif
#ifdef EA_COUNT_OWNERS
import GHC.Conc (getNumCapabilities)
import OwnerHeap (Root(..))
import qualified OwnerHeap as Owners
#ifdef COLUMNAR
import qualified Data.Vector.Strict as V
import qualified Data.Vector.Unboxed as U
import qualified ExchangeAlgebra.Algebra.Core.Columnar as Column
#endif
#endif
import qualified Observe
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getAllocationCounter)
import GHC.Exts (keepAlive#)
import GHC.Generics (Generic)
import GHC.IO (IO(..))
import GHC.Stats
    ( GCDetails(gcdetails_live_bytes)
    , RTSStats(gc, gc_elapsed_ns, gcs, major_gcs, max_live_bytes)
    , getRTSStats
    , getRTSStatsEnabled
    )
import System.Environment (getArgs)
import System.Exit (die)
import System.Mem (performMajorGC)
import System.Random (mkStdGen)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- * Model

-- | Select the query, trade construction, and closing comparison.
data Options = Options
    { bulkQuery     :: !Bool
    , sharedColumns :: !Bool
    , mapClosing    :: !Bool
    }

-- | A zero-based company identifier. The wildcard denotes a missing product owner.
newtype Company = Company Int
    deriving newtype (Eq, Ord, Show, Hashable, NFData, Binary)

instance Element Company where
    wildcard = Company (-1)

instance BaseClass Company

-- | The term number, starting at one.
type Term = Int

-- | The event component of a journal note @(event, term)@.
data EventName
    = Opening
    | Production
    | SalesPurchase
    | Plank
    deriving stock (Eq, Ord, Show, Generic)

instance Binary EventName

instance Hashable EventName

instance Note EventName where
    plank = Plank

-- | The account, product owner, recording company, and unit, with orientation.
type HatBase2 = HatBase (AccountTitles, Company, Company, CountUnit)

instance ExBaseClass HatBase2 where
    getAccountTitle (_    :< (account, _, _, _)) = account
    setAccountTitle (side :< (_, owner, company, unit)) account =
        side :< (account, owner, company, unit)

-- | Terms in quantities or yen before attaching a note.
type Alg = EA.Alg MoneyDouble HatBase2

-- | The accounting state for one term, indexed by event and term number.
type Ledger = EJ.Journal (EventName, Term) MoneyDouble HatBase2

-- | Fixed non-accounting inputs. An edge lists the supplier before the buyer.
data Inputs = Inputs
    { network      :: !(Network.TradeNetwork Company)
    , coefficients :: !(Network.InputCoefficients Company Double)
    , companies    :: ![Company]
    , tradeEdges   :: ![(Company, Company)]
    }

-- | Generate the network and coefficients and prepare their ordered traversals.
prepareInputs :: Int -> IO Inputs
prepareInputs count = do
    let identifiers = map Company [0 .. count - 1]
    graph <- evaluate $ force $ Network.kRegular (mkStdGen 0) identifiers 10
    rates <- evaluate $ force $ Network.randomCoefficients (mkStdGen 1)
        Network.defaultCoefOptions graph
    firms <- evaluate $ force $ Network.nodes graph
    links <- evaluate $ force $ Network.edges graph
    pure Inputs
        { network      = graph
        , coefficients = rates
        , companies    = firms
        , tradeEdges   = links
        }

-- | Output quantity for company @j@ in term @t@.
quantity :: Term -> Company -> Double
quantity term (Company company) =
    fromIntegral (1 + (7 * company + term) `rem` 5)

-- | Read the coefficient for a supplier and buyer from the generated network.
-- Invariant: 'Network.randomCoefficients' supplies a coefficient for every edge.
edgeCoefficient :: Inputs -> Company -> Company -> Double
edgeCoefficient inputs supplier buyer =
    case Network.coefficient (coefficients inputs) supplier buyer of
        Just rate -> rate
        Nothing   -> error "Generated coefficient coverage invariant"

-- | First-term opening inventory (quantity), cash, and capital stock (yen).
initialOpening :: [Company] -> Alg
initialOpening firms = EA.sigma firms openingPosting
  where
    openingPosting :: Company -> Alg
    openingPosting company =
           100  .@ Not :< (Products,     company,  company, Amount)
        .+ 1000 .@ Not :< (Cash,         wildcard, company, Yen)
        .+ 1000 .@ Not :< (CapitalStock, wildcard, company, Yen)

-- | Six terms for a purchase by the buyer from the supplier at one yen per unit.
purchasePosting :: MoneyDouble -> Company -> Company -> Alg
purchasePosting amount buyer supplier =
       amount .@ Not :< (Products,  supplier, buyer,    Amount)
    .+ amount .@ Hat :< (Cash,      wildcard, buyer,    Yen)
    .+ amount .@ Not :< (Purchases, wildcard, buyer,    Yen)
    .+ amount .@ Not :< (Cash,      wildcard, supplier, Yen)
    .+ amount .@ Not :< (Sales,     wildcard, supplier, Yen)
    .+ amount .@ Hat :< (Products,  supplier, supplier, Amount)

-- | Build trade entries from the purchases, sales, and production input terms.
-- This produces the same entries as 'purchasePosting' when the price is one
-- yen per unit, so each cash amount equals the corresponding product quantity.
sharedTrade :: [(Company, Company, MoneyDouble)] -> Alg -> Alg
sharedTrade rows consumed =
       purchases
    .+ sales
    .+ buyerCash
    .+ supplierCash
    .+ soldProducts
    .+ (EA..^) consumed
  where
    purchases :: Alg
    purchases = EA.sigma rows $ \(_, buyer, amount) ->
        amount .@ Not :< (Purchases, wildcard, buyer, Yen)

    sales :: Alg
    sales = EA.sigma rows $ \(supplier, _, amount) ->
        amount .@ Not :< (Sales, wildcard, supplier, Yen)

    buyerCash :: Alg
    buyerCash = (EA..^) $ EA.mapBasePart toCash purchases

    supplierCash :: Alg
    supplierCash = EA.mapBasePart toCash sales

    soldProducts :: Alg
    soldProducts = (EA..^) $ EA.mapBasePart toProducts sales

    toCash :: (AccountTitles, Company, Company, CountUnit)
           -> (AccountTitles, Company, Company, CountUnit)
    toCash (_, _, company, _) = (Cash, wildcard, company, Yen)

    toProducts :: (AccountTitles, Company, Company, CountUnit)
               -> (AccountTitles, Company, Company, CountUnit)
    toProducts (_, _, company, _) = (Products, company, company, Amount)

-- | Build one journal with separate notes for the opening, production, and trade.
buildLedger :: Options -> Inputs -> Term -> Alg -> Ledger
buildLedger options inputs term opening = openingNote .+ production .+ salesPurchase
  where
    openingNote :: Ledger
    openingNote = opening .| (Opening, term)

    production :: Ledger
    production = (outputs .+ consumed) .| (Production, term)

    outputs :: Alg
    outputs = EA.sigma (companies inputs) output

    consumed :: Alg
    consumed
        | sharedColumns options = EA.sigma rows useInputAmount
        | otherwise             = EA.sigma (tradeEdges inputs) useInput

    salesPurchase :: Ledger
    salesPurchase
        | sharedColumns options = sharedTrade rows consumed .| (SalesPurchase, term)
        | otherwise             = EJ.sigmaOn (SalesPurchase, term) (tradeEdges inputs) purchase

    rows :: [(Company, Company, MoneyDouble)]
    rows =
        [ (supplier, buyer, inputAmount supplier buyer)
        | (supplier, buyer) <- tradeEdges inputs
        ]

    output :: Company -> Alg
    output company = MoneyDouble (quantity term company) .@ Not :<
        (Products, company, company, Amount)

    useInput :: (Company, Company) -> Alg
    useInput (supplier, buyer) =
        inputAmount supplier buyer .@ Hat :< (Products, supplier, buyer, Amount)

    useInputAmount :: (Company, Company, MoneyDouble) -> Alg
    useInputAmount (supplier, buyer, amount) =
        amount .@ Hat :< (Products, supplier, buyer, Amount)

    purchase :: (Company, Company) -> Alg
    purchase (supplier, buyer) = purchasePosting (inputAmount supplier buyer) buyer supplier

    inputAmount :: Company -> Company -> MoneyDouble
    inputAmount supplier buyer = MoneyDouble (edgeCoefficient inputs supplier buyer
        * quantity term buyer)

-- | Relabel sales and purchases into gross profit while preserving their debit or credit side.
grossProfitRules :: Either (TransferTableError HatBase2) (TransferTable HatBase2)
grossProfitRules = mkTransferTable
    [ (Sales,     wildcard, wildcard, wildcard) .-> target |% Relabel
    , (Purchases, wildcard, wildcard, wildcard) .-> target |% Relabel
    ]
  where
    target :: (AccountTitles, Company, Company, CountUnit)
    target = (GrossProfit, wildcard, wildcard, wildcard)

-- | Per-company inventory quantity and gross profit in yen for the term.
queryBalances :: Options -> [Company] -> Ledger -> Ledger -> [(Double, Double)]
queryBalances options firms ledger transfer =
    queryBalancesFrom options firms (EJ.toAlg ledger) (EJ.toAlg (ledger .+ transfer))

queryBalancesFrom :: Options -> [Company] -> Alg -> Alg -> [(Double, Double)]
queryBalancesFrom options firms inventory profit = map balances firms
  where
    balances :: Company -> (Double, Double)
    balances company =
        ( readBalance (Products, company, company, Amount) inventory
        , readProfit company
        )

    readProfit :: Company -> Double
    readProfit
        | bulkQuery options = \company -> unwrap (Map.findWithDefault 0 company profits)
        | otherwise         = \company ->
            readBalance (GrossProfit, wildcard, company, Yen) profit

    profits :: Map.Map Company MoneyDouble
    profits = EA.balanceMapBy companyOf profit

    companyOf :: (AccountTitles, Company, Company, CountUnit) -> Maybe Company
    companyOf (GrossProfit, _, company, Yen) = Just company
    companyOf _                            = Nothing

    readBalance :: (AccountTitles, Company, Company, CountUnit) -> Alg -> Double
    readBalance base algebra = unwrap (EA.balanceBy [Not :< base] [Hat :< base] algebra)

-- | Extract the underlying number of units from an EA readout.
unwrap :: MoneyDouble -> Double
unwrap (MoneyDouble number) = number

-- * Validation

-- | Check the term norm and all company balances against the reference-oracle.
-- Only the permitted opening-norm offset can come from EA. The inventory
-- formula starts from the initial constant and accumulates changes through
-- the current term independently of the ledger and its carry.
validate :: Inputs
         -> Term
         -> Double
         -> Double
         -> [(Double, Double)]
         -> IO ()
validate inputs term openingNorm observedNorm observedBalances = do
    check "norm" observedNorm (openingNorm + totalOutput + 7 * totalInputs)
    forM_ (zip (companies inputs) observedBalances) verifyCompany
  where
    totalOutput :: Double
    totalOutput = sum [quantity term company | company <- companies inputs]

    totalInputs :: Double
    totalInputs = sum [sold term supplier buyer | (supplier, buyer) <- tradeEdges inputs]

    sold :: Term -> Company -> Company -> Double
    sold period supplier buyer = edgeCoefficient inputs supplier buyer * quantity period buyer

    outgoing :: Term -> Company -> Double
    outgoing period company = sum
        [sold period company buyer | buyer <- Network.buyersOf (network inputs) company]

    verifyCompany :: (Company, (Double, Double)) -> IO ()
    verifyCompany (company, (observedStock, observedProfit)) = do
        let expectedStock :: Double
            expectedStock = 100 + sum
                [quantity period company - outgoing period company | period <- [1 .. term]]

            expectedProfit :: Double
            expectedProfit = outgoing term company - sum
                [rate * quantity term company | (_, rate) <- Network.inputsOf
                    (coefficients inputs) company]

        check ("inventory of " ++ show company) observedStock expectedStock
        check ("gross profit of " ++ show company) observedProfit expectedProfit

    check :: String -> Double -> Double -> IO ()
    check label observed expected =
        unless (abs (observed - expected) <= 1e-9 * max 1 (abs expected)) $
            die $ "Term " ++ show term ++ " " ++ label ++ " expected "
                ++ show expected ++ ", got " ++ show observed

-- * Measurement

-- | Elapsed monotonic nanoseconds and current-thread allocated bytes.
data Operation = Operation !Word64 !Int64

-- | Operation measurements, the build live-byte difference, and the number of terms.
data Sample = Sample
    { operations   :: ![(String, Operation)]
    , liveBytes    :: !Integer
    , postingCount :: !Int
    }

-- | Demand the value and every component of each hat base through the public fold.
forceAlg :: Alg -> ()
forceAlg = EA.foldEntries touch ()
  where
    touch :: () -> MoneyDouble -> HatBase2 -> ()
    touch () (MoneyDouble value) (side :< (account, owner, company, unit)) =
        value `seq` side `seq` account `seq` owner `seq` company `seq` unit `seq` ()

-- | Traverse each note's terms without demanding the lazy query indexes.
forceLedger :: Ledger -> ()
forceLedger = HashMap.foldl' touch () . EJ.toMap
  where
    touch :: () -> Alg -> ()
    touch () = forceAlg

-- | Count all terms, including distinct terms with the same base under a note.
countLedger :: Ledger -> Int
countLedger = HashMap.foldl' (EA.foldEntries count) 0 . EJ.toMap
  where
    count :: Int -> MoneyDouble -> HatBase2 -> Int
    count !total _ _ = total + 1

-- | Keep a value reachable through the end of an IO action.
keepingAlive :: a -> IO b -> IO b
keepingAlive value (IO action) = IO (\state -> keepAlive# value state action)

-- | Take a major collection and read its live heap size in bytes.
majorLiveBytes :: IO Integer
majorLiveBytes = do
    performMajorGC
    stats <- getRTSStats
    pure (toInteger (gcdetails_live_bytes (gc stats)))

-- | Force the carried journal through the same public fold used in the model.
constructLedger :: Options -> Inputs -> Term -> Alg -> IO Ledger
constructLedger options inputs term opening = do
    let built = buildLedger options inputs term opening
    evaluate (forceLedger built)
    pure built

constructTransfer :: TransferTable HatBase2 -> Ledger -> IO Ledger
constructTransfer rules ledger = do
    entries <- checked (transferEntriesBy id rules ledger)
    evaluate (forceLedger entries)
    pure entries

-- | Include conversion of each closing operand in the comparison.
closingInput :: Options -> Alg -> Alg
#ifdef COLUMNAR
closingInput options | mapClosing options = Core.materialize
#endif
closingInput _ = id

constructCarry :: Options -> Ledger -> IO Alg
constructCarry options ledger = do
    let algebra = EJ.toAlg ledger
    entries <- checked (closingEntries (closingInput options algebra))
    let carried = EA.bar (closingInput options (algebra .+ entries))
    evaluate (forceAlg carried)
    pure carried

-- | Demand each intermediate to WHNF. The closing check only demands the
-- Either constructor, so the addition may demand the entries inside Right.
constructSplitCarry :: Options -> Ledger -> IO (Alg, [(String, Operation)])
constructSplitCarry options ledger = do
    (algebra, conversion) <- measure $ evaluate (EJ.toAlg ledger)
    (outcome, checking) <- measure $ evaluate (closingEntries (closingInput options algebra))
    entries <- checked outcome
    (joined, addition) <- measure $ evaluate (algebra .+ entries)
    (carried, netting) <- measure $ evaluate (EA.bar (closingInput options joined))
    ((), forcing) <- measure $ evaluate (forceAlg carried)
    pure (carried,
        [ ("closing_to_alg", conversion)
        , ("closing_entries", checking)
        , ("closing_plus", addition)
        , ("closing_bar", netting)
        , ("closing_force", forcing)
        ])

openingNormAt :: Inputs -> Term -> Alg -> Double
openingNormAt inputs term opening
    | term == 1 = 2100 * fromIntegral (length (companies inputs))
    | otherwise = unwrap (EA.norm opening)

-- | Measure an action that forces its result before returning.
measure :: IO a -> IO (a, Operation)
measure action = do
    start  <- getMonotonicTimeNSec
    before <- getAllocationCounter
    result <- action
    after  <- getAllocationCounter
    end    <- getMonotonicTimeNSec
    pure (result, Operation (end - start) (before - after))

-- | Evaluate a checked step or terminate with its error.
checked :: Show e => Either e a -> IO a
checked = either (die . show) pure

-- | Measure one term and return its EA carry and scalar measurements.
runTerm :: Bool -> Options
        -> Inputs
        -> TransferTable HatBase2
        -> Term
        -> Alg
        -> IO (Alg, Sample)
runTerm indexTimings options inputs rules term opening = do
    (ledger, buildTime, ledgerBytes) <- keepingAlive (inputs, opening) $ do
        before <- majorLiveBytes
        (built, timing) <- measure (constructLedger options inputs term opening)
        after <- keepingAlive built majorLiveBytes
        pure (built, timing, after - before)

    (observedNorm, normTime) <- measure $ evaluate $ unwrap $ EA.norm ledger
    (transfer, transferTime) <- measure (constructTransfer rules ledger)
    ((balances, repeatQuery), queryTime) <- measure $ do
        inventory <- evaluate (EJ.toAlg ledger)
        profit <- evaluate (EJ.toAlg (ledger .+ transfer))
        let firms = companies inputs
            results = queryBalancesFrom options firms inventory profit
        afterSweep <- case (indexTimings, firms, results) of
            (True, company : _, (stock,_) : _) -> do
                -- This is the first component of the actual sweep; forcing the
                -- rest of the list below reuses it. Time the repeat after the sweep.
                (first, cold) <- measure (evaluate stock)
                key <- newIORef company
                pure $ do
                    firm <- readIORef key
                    let bp = (Products, firm, firm, Amount)
                    (again, warm) <- measure $
                        evaluate (unwrap (EA.balanceBy [Not :< bp] [Hat :< bp] inventory))
                    unless (again == first) (die "Repeated inventory query differs")
                    pure [("first_inventory", cold), ("repeat_inventory", warm)]
            _ -> pure (pure [])
        forced <- evaluate (force results)
        pure (forced, afterSweep)
    singles <- repeatQuery
    (carry, closingTime) <- measure (constructCarry options ledger)

    validate inputs term (openingNormAt inputs term opening) observedNorm balances
    sample <- evaluate Sample
        { operations =
            [ ("build", buildTime)
            , ("norm", normTime)
            , ("transfer", transferTime)
            , ("query", queryTime)
            , ("closing", closingTime)
            ] ++ singles
        , liveBytes = ledgerBytes
        , postingCount = countLedger ledger
        }
    pure (carry, sample)

-- | Print one term's measurements in execution order.
printTerm :: Term -> Sample -> IO ()
printTerm term sample = do
    forM_ (operations sample) (printOperation term)
    printf "term %d ledger_live_bytes %d\n" term (liveBytes sample)
    printf "term %d postings %d\n" term (postingCount sample)

printOperation :: Term -> (String, Operation) -> IO ()
printOperation term (label, Operation elapsed allocated) =
    printf "term %d %s %d %d\n" term label elapsed allocated

-- | The middle value in three samples.
medianOfThree :: Ord a => a -> a -> a -> a
medianOfThree first second third =
    max (min first second) (min (max first second) third)

-- | Print medians of the three terms after the first term.
printMedians :: Sample -> Sample -> Sample -> IO ()
printMedians first second third = do
    sequence_ $ zipWith3 printOperation (operations first) (operations second) (operations third)
    printf "median ledger_live_bytes %d\n" $
        medianOfThree (liveBytes first) (liveBytes second) (liveBytes third)
    printf "median live_bytes_per_posting %.2f\n" $
        medianOfThree (bytesPerPosting first) (bytesPerPosting second) (bytesPerPosting third)
  where
    printOperation :: (String, Operation) -> (String, Operation) -> (String, Operation) -> IO ()
    printOperation (label, Operation time1 bytes1) (_, Operation time2 bytes2)
        (_, Operation time3 bytes3) =
            printf "median %s %d %d\n" label
                (medianOfThree time1 time2 time3) (medianOfThree bytes1 bytes2 bytes3)

    bytesPerPosting :: Sample -> Double
    bytesPerPosting sample =
        fromIntegral (liveBytes sample) / fromIntegral (postingCount sample)

-- * Command-line entry point

-- | Read a company count of at least eleven and at most one of each flag.
parseArguments :: [String] -> Either String (Int, Options)
parseArguments arguments = case counts of
    [argument] | Just count <- readMaybe argument, count >= 11
               , all (`elem` supported) flags, flags == nub flags ->
        Right (count, Options ("--bulk-query" `elem` flags) ("--shared-columns" `elem` flags)
                              ("--map-closing" `elem` flags))
    _ -> Left usage
  where
    supported = ["--bulk-query", "--shared-columns", "--map-closing"]
    (flags, counts) = partition (\argument -> take 2 argument == "--") arguments

    usage :: String
    usage = "Usage: sparse-trade-model <company-count> [--bulk-query] [--shared-columns] [--map-closing]"
         ++ " [--digest|--digest-both|--observe|--residency|--peak|--closing-split"
         ++ "|--materialize-counts|--bar-work]"
         ++ " [+RTS -N1 -T] (at least 11 companies)"

-- | List the enabled flags in a fixed order for the measurement header.
optionLabel :: Options -> String
optionLabel options = case names of
    [] -> "none"
    _  -> intercalate "," names
  where
    names :: [String]
    names = ["bulk-query" | bulkQuery options] ++ ["shared-columns" | sharedColumns options]
         ++ ["map-closing" | mapClosing options]

data Inspection = Observations | Digest (Maybe String)
#ifdef COLUMNAR
                | IndexResult BarResult.Reference
                | BarResult BarResult.Reference
#endif

-- | Run the same term computation without collecting timing or live heap data.
inspectTerm :: Inspection -> Options -> Inputs -> TransferTable HatBase2 -> Term -> Alg -> IO Alg
inspectTerm inspection options inputs rules term opening = do
    let ledger = buildLedger options inputs term opening
    evaluate (forceLedger ledger)
    let observedNorm = unwrap (EA.norm ledger)
    transfer <- checked (transferEntriesBy id rules ledger)
    evaluate (forceLedger transfer)
    let balances = queryBalances options (companies inputs) ledger transfer
        algebra = EJ.toAlg ledger
        openingNorm
            | term == 1 = 2100 * fromIntegral (length (companies inputs))
            | otherwise = unwrap (EA.norm opening)
    closing <- checked (closingEntries (closingInput options algebra))
    let carry = EA.bar (closingInput options (algebra .+ closing))
    evaluate (forceAlg carry)
    validate inputs term openingNorm observedNorm balances
    case inspection of
#ifdef COLUMNAR
        IndexResult reference -> do
            let name = "term-" ++ show term
                save = BarResult.member reference name
                mapLedger = EJ.fromMap (HashMap.map Core.materialize (EJ.toMap ledger))
                stock = Core.materialize (EJ.toAlg mapLedger)
                company = Company 0
                exact = Not :< (Products, company, company, Amount)
                companyPattern = HatNot :< (wildcard, wildcard, company, wildcard)
                pairPattern = HatNot :< (wildcard, company, company, wildcard)
                noCompany = Company (length (companies inputs))
                absent = HatNot :< (wildcard, wildcard, noCompany, wildcard)
                verify field actual expected = do
                    unless (actual == expected) (die (name ++ " map differs in " ++ field))
                    save field actual
            mapTransfer <- checked (transferEntriesBy id rules mapLedger)
            mapClosingEntries <- checked (closingEntries stock)
            let mapProfit = Core.materialize (EJ.toAlg (mapLedger .+ mapTransfer))
                expected = queryBalancesFrom options (companies inputs) stock mapProfit
            unless (expected == balances) (die (name ++ " company balances differ from map"))
            BarResult.bytes reference name "balances" (Binary.encode balances)
            unless (EJ.toMap transfer == EJ.toMap mapTransfer) (die (name ++ " transfer map"))
            BarResult.bytes reference name "transfer-journal" (Binary.encode transfer)
            BarResult.bytes reference name "transfer-show" (Binary.encode (show transfer))
            forM_ (HashMap.toList (EJ.toMap transfer)) $ \(note, postings) ->
                save ("transfer-" ++ show note) postings
            let byBase a = (EA.balanceMapBy Just a, EA.netPairMapBy Just a)
                grouped = byBase algebra
            unless (grouped == byBase stock) (die (name ++ " grouped balances differ from map"))
            BarResult.bytes reference name "grouped-balances" (Binary.encode grouped)
            verify "transfer" (EJ.toAlg transfer) (EJ.toAlg mapTransfer)
            verify "closing" closing mapClosingEntries
            verify "carry" carry (EA.bar (stock .+ mapClosingEntries))
            verify "hat" ((EA..^) algebra) ((EA..^) stock)
            forM_ [("exact",exact), ("company",companyPattern),
                   ("pair",pairPattern), ("absent",absent)] $ \(label, patternBase) -> do
                let project = EA.proj [patternBase]
                    scalar = EA.projNetNorm [patternBase]
                verify label (project algebra) (project stock)
                unless (scalar algebra == scalar stock) (die (name ++ " " ++ label ++ " norm"))
                BarResult.bytes reference name (label ++ "-net") (Binary.encode (scalar algebra))
        BarResult reference -> do
            let firm = Company 0
                exact = Not :< (Products, firm, firm, Amount)
                query = HatNot :< (Cash, wildcard, wildcard, Yen)
            BarResult.observe reference ("term-" ++ show term) exact query carry
#endif
        Digest condition -> do
            let postings = countLedger ledger
                (chunked, total) = coverage postings ledger
                prefix = maybe "digest" ("digest " ++) condition
            unless (postings == total && chunked >= 0 && chunked <= total) $
                die ("Inconsistent columnar posting counts in term " ++ show term)
            printf "%s %d %d %s %s %d\n"
                prefix term postings (show observedNorm) (Observe.digestLedger ledger) chunked
        Observations -> do
            let location = "sparse/" ++ optionLabel options ++ "/" ++ show term
            Observe.observeJournal (location ++ "/ledger") ledger
            Observe.observeJournal (location ++ "/transfer") transfer
            Observe.observeAlg (location ++ "/closing") closing
            Observe.observeAlg (location ++ "/carry") carry
            Observe.observeValue location "query" (zip (companies inputs) balances)
    pure carry

coverage :: Int -> Ledger -> (Int, Int)
#ifdef COLUMNAR
coverage _ = columnarJournalCounts
#else
coverage postings _ = (0, postings)
#endif

runInspections :: Int -> [(Inspection, Options)] -> IO ()
runInspections count configurations = do
    inputs <- prepareInputs count
    rules  <- checked grossProfitRules
    forM_ configurations $ \(inspection, options) -> do
        let opening = initialOpening (companies inputs)
        evaluate (forceAlg opening)
        carry1 <- inspectTerm inspection options inputs rules 1 opening
        carry2 <- inspectTerm inspection options inputs rules 2 carry1
        carry3 <- inspectTerm inspection options inputs rules 3 carry2
        _      <- inspectTerm inspection options inputs rules 4 carry3
        pure ()

runInspection :: Inspection -> [String] -> IO ()
runInspection inspection arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    runInspections count [(inspection, options)]

runCombinedDigest :: [String] -> IO ()
runCombinedDigest arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    when (bulkQuery options || sharedColumns options) $
        die "--digest-both runs both default and shared-column conditions"
    runInspections count
        [ (Digest (Just "default"), options)
        , (Digest (Just "shared"), options {sharedColumns = True})
        ]

-- * Heap and materialization diagnostics

data Diagnostic = Residency | Peak | Materialization | BarWork
    deriving Eq

type Checkpoint = Term -> String -> IO ()

diagnosticCheckpoint :: Diagnostic -> IO Checkpoint
diagnosticCheckpoint Residency = pure (\_ _ -> pure ())
diagnosticCheckpoint Peak = pure $ \term stage -> do
    peak <- max_live_bytes <$> getRTSStats
    printf "term %d peak_%s %d\n" term stage peak
#ifdef EA_COUNT_MATERIALIZE
diagnosticCheckpoint Materialization = do
    start <- readMaterializeCount
    previous <- newIORef start
    pure $ \term stage -> do
        current <- readMaterializeCount
        before <- readIORef previous
        writeIORef previous current
        unless (stage == "before") $
            printf "term %d materialize_%s %d\n" term stage (current - before)
#else
diagnosticCheckpoint Materialization =
    die "Compile boxed-counts or unboxed-counts to use --materialize-counts"
#endif
#ifdef EA_COUNT_BAR_WORK
diagnosticCheckpoint BarWork = do
    querySnapshot <- newIORef []
    pure $ \term stage -> case stage of
        "query" -> readBarWork >>= writeIORef querySnapshot
        "closing" -> do
            current <- readBarWork
            before <- readIORef querySnapshot
            let (operations, storage) = splitAt 6 (zipWith (-) current before)
                output label values = putStrLn (unwords (["term", show term, label] ++ map show values))
            output "bar_work" operations
            output "bar_storage" storage
        _ -> pure ()
#else
diagnosticCheckpoint BarWork =
    die "Compile with EA_COUNT_BAR_WORK to use --bar-work"
#endif

-- | Retain the same journal, transfer, and query views across the three
-- collections. Discard the compatibility list before its collection.
inspectQuery :: Options -> Term -> [Company] -> Ledger -> Ledger -> IO [(Double, Double)]
inspectQuery options term firms ledger transfer = do
    inventory <- evaluate (EJ.toAlg ledger)
    profit    <- evaluate (EJ.toAlg (ledger .+ transfer))
    let (first, rest) = splitAt 1 firms
        query = \selected -> queryBalancesFrom options selected inventory profit
    firstBalances <- keepingAlive (ledger, transfer, inventory, profit) $ do
        before <- majorLiveBytes
        balances <- evaluate (force (query first))
        after <- majorLiveBytes
        _ <- evaluate (length (EA.toList inventory))
        compatibility <- majorLiveBytes
        printf "term %d residency_prequery %d\n" term before
        printf "term %d residency_query %d\n" term after
        printf "term %d residency_compat %d\n" term compatibility
        pure balances
    evaluate (force (firstBalances ++ query rest))

runDiagnosticTerm :: Diagnostic -> Checkpoint -> Options -> Inputs
                  -> TransferTable HatBase2 -> Term -> Alg -> IO Alg
runDiagnosticTerm diagnostic checkpoint options inputs rules term opening = do
    let openingNorm = openingNormAt inputs term opening
    when (diagnostic == Residency) $ do
        _ <- evaluate openingNorm
        pure ()
    checkpoint term "before"
    ledger <- stage "build" (constructLedger options inputs term opening)
    when (diagnostic == Residency) $ do
        bytes <- keepingAlive (inputs, rules, ledger) majorLiveBytes
        printf "term %d residency_carried %d\n" term bytes
        printf "term %d postings %d\n" term (countLedger ledger)
    observedNorm <- stage "norm" (evaluate (unwrap (EA.norm ledger)))
    transfer <- stage "transfer" (constructTransfer rules ledger)
    balances <- stage "query" $ case diagnostic of
        Residency -> inspectQuery options term (companies inputs) ledger transfer
        _ -> evaluate (force (queryBalances options (companies inputs) ledger transfer))
    carry <- stage "closing" (constructCarry options ledger)
    stage "validation" (validate inputs term openingNorm observedNorm balances)
    pure carry
  where
    stage :: String -> IO a -> IO a
    stage label action = do
        result <- action
        checkpoint term label
        pure result

runDiagnostic :: Diagnostic -> [String] -> IO ()
runDiagnostic diagnostic arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    when (diagnostic == Residency && bulkQuery options) $
        die "--residency requires per-company queries"
    statsEnabled <- getRTSStatsEnabled
    unless statsEnabled (die "Enable RTS statistics with +RTS -N1 -T")
    inputs <- prepareInputs count
    rules <- checked grossProfitRules
    when (diagnostic == Residency) $ do
        baseline <- keepingAlive (inputs, rules) majorLiveBytes
        printf "residency_baseline %d\n" baseline
    let opening = initialOpening (companies inputs)
        run = runDiagnosticTerm diagnostic
    evaluate (forceAlg opening)
    checkpoint <- diagnosticCheckpoint diagnostic
    let measuredTerm = run checkpoint options inputs rules
    carry1 <- measuredTerm 1 opening
    carry2 <- measuredTerm 2 carry1
    carry3 <- measuredTerm 3 carry2
    _ <- measuredTerm 4 carry3
    printf "validated sparse-trade-model N=%d E=%d T=4 options=%s\n"
        count (Network.edgeCount (network inputs)) (optionLabel options)

#ifdef EA_COUNT_OWNERS
-- The same high-level roots are retained across the GC and the union walk.
-- Field tags only label objects already reachable from those roots.
data Participant = forall a. Participant String a (a -> [Root])
data OwnerSample = OwnerSample !Integer !Integer

participant :: String -> a -> Participant
participant name value = Participant name value (const [])

algParticipant :: String -> Alg -> Participant
#ifdef COLUMNAR
algParticipant name value = Participant name value tags
  where
    tags a = concatMap (Column.ownerFields False Root) (Core.columnarBatches a) ++ mapRoot a
    mapRoot a = case a of
        Core.Liner m _ | name == "opening" -> [Root "opening_map" m]
                       | name == "bar" -> [Root "bar_map" m]
        _ -> []
#else
algParticipant = participant
#endif

journalParticipant :: String -> Ledger -> Participant
#ifdef COLUMNAR
journalParticipant name value = Participant name value tags
  where
    tags j = Root "note" j : concatMap fields (HashMap.elems (EJ.toMap j))
    fields a = Root "alg_stop" a : concatMap (Column.ownerFields (name == "ledger") Root) (Core.columnarBatches a)
#else
journalParticipant = participant
#endif

ownerLine :: Term -> String -> Integer -> IO ()
ownerLine term label = printf "term %d %s %d\n" term label

ownerSample :: Term -> String -> Maybe OwnerSample -> [Participant] -> IO OwnerSample
ownerSample term label previous participants = keepingAlive participants $ do
    live <- majorLiveBytes
    ownerLine term ("a_" ++ label) live
#ifdef COLUMNAR
    let roots = [Root name x | Participant name x _ <- participants]
             ++ concat [tags x | Participant _ x tags <- participants]
    counted <- Owners.census term label roots
    ownerLine term ("b_" ++ label ++ "_sum") counted
#else
    let counted = 0
#endif
    forM_ previous $ \(OwnerSample oldLive oldCounted) -> do
        let delta = live - oldLive
        ownerLine term ("delta_" ++ label) delta
#ifdef COLUMNAR
        let explained = counted - oldCounted
        ownerLine term ("explained_" ++ label) explained
        ownerLine term ("gap_" ++ label) (delta - explained)
#endif
    pure (OwnerSample live counted)

-- Return only the next opening. The caller collects after this frame
-- returns, so neither query thunks nor closing operands survive by accident.
{-# NOINLINE ownerTerm #-}
ownerTerm :: Options -> Inputs -> TransferTable HatBase2 -> [Participant]
          -> OwnerSample -> Term -> Alg -> IO (Alg, OwnerSample)
ownerTerm options inputs rules fixed baseline term opening = do
    let step label previous = ownerSample term label (Just previous)
        open = algParticipant "opening" opening : fixed
    s1 <- step "opening" baseline open
    expected <- evaluate (openingNormAt inputs term opening)
    ledger <- constructLedger options inputs term opening
    let built = journalParticipant "ledger" ledger : open
    s2 <- step "built" s1 built
    ownerLine term "postings" (toInteger (countLedger ledger))
    observed <- evaluate (unwrap (EA.norm ledger))
    transfer <- constructTransfer rules ledger
    let transferred = journalParticipant "transfer" transfer : built
    s3 <- step "transfer" s2 transferred
    inventory <- evaluate (EJ.toAlg ledger)
    let stock = algParticipant "inventory" inventory : transferred
    s4 <- step "inventory" s3 stock
    profit <- evaluate (EJ.toAlg (ledger .+ transfer))
    let views = algParticipant "profit" profit : stock
    s5 <- step "profit" s4 views
    -- One call lets the tail retain the same bulk profit map as its head.
    let balances = queryBalancesFrom options (companies inputs) inventory profit
    _ <- evaluate (force (take 1 balances))
    let queried = participant "balances" balances : views
    s6 <- step "first" s5 queried
#ifdef COLUMNAR
    let current = journalParticipant "ledger" ledger : participant "input" opening : fixed
    when (term == 1) $ do
        let rows = countLedger ledger - snd (Core.columnarCounts opening)
        ownerLine term "current_rows" (toInteger rows)
        _ <- ownerSample term "current_first" Nothing current
        pure ()
    when (term == 2) $ do
        _ <- ownerSample term "opening_first" Nothing open
        pure ()
#endif
    _ <- evaluate (force balances)
    s7 <- step "all" s6 queried
#ifdef COLUMNAR
    when (term == 1) $ do
        _ <- ownerSample term "current_all" Nothing current
        pure ()
    when (term == 2) $ do
        _ <- ownerSample term "opening_all" Nothing open
        pure ()
#endif
    algebra <- evaluate (EJ.toAlg ledger)
    let closing = algParticipant "closing_input" algebra : queried
    s8 <- step "closing_input" s7 closing
    entries <- checked (closingEntries (closingInput options algebra)) >>= evaluate
    let closed = algParticipant "entries" entries : closing
    s9 <- step "entries" s8 closed
    joined <- evaluate (algebra .+ entries)
    let combined = algParticipant "joined" joined : closed
    s10 <- step "joined" s9 combined
#ifdef COLUMNAR
    Core.resetOwnerCapacity
#endif
    let carry = EA.bar (closingInput options joined)
    evaluate (forceAlg carry)
    s11 <- step "bar" s10 (algParticipant "bar" carry : combined)
#ifdef COLUMNAR
    ownerLine term "bar_terms" (toInteger (snd (Core.columnarCounts carry)))
    (hash, keys, amounts) <- Core.readOwnerCapacity
    forM_ [("hash", hash), ("keys", keys), ("amounts", amounts)] $ \(name, bytes) ->
        ownerLine term ("capacity_" ++ name) (toInteger bytes)
#endif
    validate inputs term expected observed balances
    pure (carry, s11)

runOwners :: [String] -> IO ()
runOwners arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    requireOwnerRTS
    inputs <- prepareInputs count
    rules <- checked grossProfitRules
    let fixed = [participant "input" inputs, participant "input" rules]
    baseline <- ownerSample 0 "baseline" Nothing fixed
    let run term opening = do
            (carry, previous) <- ownerTerm options inputs rules fixed baseline term opening
            _ <- ownerSample term "carry" (Just previous) (algParticipant "bar" carry : fixed)
            when (term < 4) (run (term + 1) carry)
        initial = initialOpening (companies inputs)
    evaluate (forceAlg initial)
    run 1 initial
    printf "validated sparse-trade-model N=%d E=%d T=4 options=%s\n"
        count (Network.edgeCount (network inputs)) (optionLabel options)

-- | The heap walker needs a single capability and a live-heap sample after GC.
requireOwnerRTS :: IO ()
requireOwnerRTS = do
    enabled <- getRTSStatsEnabled
    unless enabled (die "Enable RTS statistics with +RTS -N1 -T")
    caps <- getNumCapabilities
    unless (caps == 1) (die "Owner measurements require +RTS -N1")

#endif
#if defined(EA_COUNT_OWNERS) && defined(COLUMNAR)
-- | Estimate the storage of a mixed-side residual in one uniform table.
-- Store sides in a separate unboxed column and verify reconstruction in row order.
flatEstimate :: [String] -> IO ()
flatEstimate arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    requireOwnerRTS
    inputs <- prepareInputs count
    rules <- checked grossProfitRules
    ledger <- constructLedger options inputs 1 (initialOpening (companies inputs))
    result <- constructCarry options ledger
    let rows a = reverse (EA.foldEntries (\xs v b -> (v,b) : xs) [] a)
        source = rows result
        flat = EA.sigma source (\(v, _ :< bp) -> v .@ Not :< bp)
        sides = U.fromListN (snd (Core.columnarCounts result)) [side == Hat | (_, side :< _) <- source]
        restore i (v, _ :< bp) = (v, (if sides U.! i then Hat else Not) :< bp)
        flatRows = concatMap (reverse . Column.foldBatchEntries (\xs h bp v -> (v,h :< bp) : xs) [])
            (Core.columnarBatches flat)
    unless (zipWith restore [0..] flatRows == source &&
            Core.columnarCounts flat == (U.length sides, U.length sides)) $
        die "Flat estimate lost a row, amount or side"
    let fixed = [participant "input" inputs, participant "input" rules]
        sideColumn = Participant "bar" sides (\xs -> [Root "order" xs])
    _ <- ownerSample 1 "flat" Nothing (sideColumn : algParticipant "bar" flat : fixed)
    printf "flat terms %d\n" (U.length sides)

-- | Measure one queried varying axis with the specified number of distinct values.
indexOwners :: String -> String -> IO ()
indexOwners size cardinality = case (readMaybe size, readMaybe cardinality) of
    (Just n, Just width) | width > 1 && width <= n -> do
        requireOwnerRTS
        let values = V.generate width (EA.Exactly :: Int -> EA.Wild Int)
            post i = (1 :: Double) .@ Not :< (values V.! (i `rem` width), Yen)
            result = EA.sigma [0 .. n - 1] post
            q = (EA.Exactly (0 :: Int), Yen)
            balance = EA.balanceBy [Not :< q] [Hat :< q] result
            fields = concatMap (Column.ownerFields False Root) (Core.columnarBatches result)
        unless (Core.columnarCounts result == (n,n)) (die "Expected a packed batch")
        unless (balance == fromIntegral (1 + (n - 1) `quot` width)) (die "Wrong row count")
        _ <- keepingAlive result majorLiveBytes
        _ <- Owners.census 1 "synthetic" (Root "bar" result : fields)
        printf "synthetic rows %d values %d\n" n width
    _ -> die "Expected row and distinct value counts"

-- | Count the result as the sole heap root after netting distinct integer bases.
syntheticOwners :: String -> IO ()
syntheticOwners size = case readMaybe size of
    Just n | n > 1 -> do
        requireOwnerRTS
        let post :: Int -> EA.Alg Double (HatBase (EA.Wild Int, CountUnit))
            post i = 1 .@ Not :< (EA.Exactly i, Yen)
            result = EA.bar (EA.sigma [1 .. n :: Int] post)
            (packed, terms) = Core.columnarCounts result
        unless (terms == n && EA.norm result == fromIntegral n) (die "synthetic residuals")
        _ <- keepingAlive result majorLiveBytes
        let fields = concatMap (Column.ownerFields False Root) (Core.columnarBatches result)
        live <- Owners.census 1 "synthetic" (Root "bar" result : fields)
        printf "synthetic terms %d packed %d bytes %d\n" terms packed live
    _ -> die "Expected a residual base count greater than one"
#endif

data StageGC = StageGC !Word32 !Word32 !Int64

measureStageGC :: IO a -> IO (a, StageGC)
measureStageGC action = do
    before <- getRTSStats
    result <- action
    after <- getRTSStats
    let !delta = StageGC (gcs after - gcs before)
                        (major_gcs after - major_gcs before)
                        (gc_elapsed_ns after - gc_elapsed_ns before)
    pure (result, delta)

data ClosingSplitSample = ClosingSplitSample ![(String, StageGC)] ![(String, Operation)]

runClosingSplitTerm :: Options -> Inputs -> TransferTable HatBase2 -> Term -> Alg
                    -> IO (Alg, ClosingSplitSample)
runClosingSplitTerm options inputs rules term opening = do
    (ledger, buildGC) <- keepingAlive (inputs, opening) $ do
        -- Match the timed run's two collections and its retention of the
        -- opening and new ledger. The build interval excludes both collections.
        performMajorGC
        (built, collections) <- measureStageGC (constructLedger options inputs term opening)
        keepingAlive built performMajorGC
        pure (built, collections)
    (observedNorm, normGC) <- measureStageGC $ evaluate $ unwrap $ EA.norm ledger
    (transfer, transferGC) <- measureStageGC (constructTransfer rules ledger)
    (balances, queryGC) <- measureStageGC $ evaluate $ force $
        queryBalances options (companies inputs) ledger transfer
    ((carry, intervals), closingGC) <- measureStageGC (constructSplitCarry options ledger)

    validate inputs term (openingNormAt inputs term opening) observedNorm balances
    pure (carry, ClosingSplitSample
        [ ("build", buildGC)
        , ("norm", normGC)
        , ("transfer", transferGC)
        , ("query", queryGC)
        , ("closing", closingGC)
        ] intervals)

-- | Collect the five GC deltas and closing intervals per term, then print
-- after all four terms validate, outside the measured stages.
runClosingSplit :: [String] -> IO ()
runClosingSplit arguments = do
    (count, options) <- either die pure (parseArguments arguments)
    statsEnabled <- getRTSStatsEnabled
    unless statsEnabled (die "Enable RTS statistics with +RTS -N1 -T")
    inputs <- prepareInputs count
    rules <- checked grossProfitRules
    let opening = initialOpening (companies inputs)
        measuredTerm = runClosingSplitTerm options inputs rules
    evaluate (forceAlg opening)
    (carry1, first)  <- measuredTerm 1 opening
    (carry2, second) <- measuredTerm 2 carry1
    (carry3, third)  <- measuredTerm 3 carry2
    (_, fourth)     <- measuredTerm 4 carry3
    printf "validated sparse-trade-model N=%d E=%d T=4 options=%s\n"
        count (Network.edgeCount (network inputs)) (optionLabel options)
    forM_ (zip [1..] [first, second, third, fourth]) $ \(term, ClosingSplitSample collections intervals) -> do
        forM_ collections $ \(label, StageGC total major elapsed) ->
            printf "term %d gc_%s %d %d %d\n" term label total major elapsed
        forM_ intervals (printOperation term)

-- | Run the original timed benchmark unless an inspection mode is selected.
main :: IO ()
main = do
    arguments <- getArgs
    case arguments of
#ifdef COLUMNAR
        ["--index-compare-base", dir, "synthetic"] ->
            IndexCases.checkReverseIndexes (BarResult.compareIndexGroups dir)
        "--index-record" : dir : rest -> indexCheck (BarResult.Record dir) rest
        "--index-compare" : dir : rest -> indexCheck (BarResult.Compare dir) rest
        "--bar-record" : dir : rest -> barCheck (BarResult.Record dir) rest
        "--bar-compare" : dir : rest -> barCheck (BarResult.Compare dir) rest
#ifdef EA_COUNT_OWNERS
        ["--index-owners", n, width] -> indexOwners n width
        ["--bar-synthetic-owners", n] -> syntheticOwners n
        "--bar-flat-estimate" : rest -> flatEstimate rest
#endif
#endif
        _ -> dispatch arguments
  where
#ifdef COLUMNAR
    indexCheck reference ["synthetic"] =
        IndexCases.checkReverseIndexes (BarResult.bytes reference "index")
    indexCheck reference rest = runInspection (IndexResult reference) rest

    barCheck :: BarResult.Reference -> [String] -> IO ()
    barCheck reference ["synthetic"] = BarResult.synthetic reference
    barCheck reference rest = runInspection (BarResult reference) rest
#endif
    dispatch :: [String] -> IO ()
    dispatch args = case partition (`elem` specialModes) args of
        ([], rest)                -> runTimed False rest
        (["--index-time"], rest)   -> runTimed True rest
        (["--digest"], rest)      -> runInspection (Digest Nothing) rest
        (["--digest-both"], rest) -> runCombinedDigest rest
        (["--observe"], rest)     -> runInspection Observations rest
#ifdef EA_COUNT_OWNERS
        (["--owners"], rest)      -> runOwners rest
#endif
        (["--residency"], rest)   -> runDiagnostic Residency rest
        (["--peak"], rest)        -> runDiagnostic Peak rest
        (["--closing-split"], rest) -> runClosingSplit rest
        (["--materialize-counts"], rest) -> runDiagnostic Materialization rest
        (["--bar-work"], rest)    -> runDiagnostic BarWork rest
        _                         -> die "Choose at most one inspection flag"
    specialModes :: [String]
    specialModes =
        [ "--index-time", "--digest", "--digest-both", "--observe", "--residency", "--peak"
        , "--closing-split"
#ifdef EA_COUNT_OWNERS
        , "--owners"
#endif
        , "--materialize-counts", "--bar-work"
        ]

-- | Run four validated terms for a network of at least eleven companies.
-- Print measurements only after every term passes validation.
runTimed :: Bool -> [String] -> IO ()
runTimed indexTimings arguments = do
    (count, options) <- either die pure (parseArguments arguments)

    statsEnabled <- getRTSStatsEnabled
    unless statsEnabled (die "Enable RTS statistics with +RTS -N1 -T")
    inputs <- prepareInputs count
    rules  <- checked grossProfitRules

    let opening = initialOpening (companies inputs)
    evaluate (forceAlg opening)

    (carry1, first)  <- runTerm indexTimings options inputs rules 1 opening
    (carry2, second) <- runTerm indexTimings options inputs rules 2 carry1
    (carry3, third)  <- runTerm indexTimings options inputs rules 3 carry2
    (_, fourth)     <- runTerm indexTimings options inputs rules 4 carry3

    printf "validated sparse-trade-model N=%d E=%d T=4 options=%s\n"
        count (Network.edgeCount (network inputs)) (optionLabel options)
    mapM_ (uncurry printTerm) [(1, first), (2, second), (3, third), (4, fourth)]
    printMedians second third fourth
