{-# LANGUAGE CPP #-}
{-# LANGUAGE TypeApplications #-}

-- | Indexed ledger workloads, model runs, and final journal comparisons.
module SimBench (defaultMain, simBenchmarks) where

import Criterion.Main (Benchmark)
import qualified Criterion.Main as Criterion

#ifdef MIN_VERSION_exchangealgebra_simulation
import Control.DeepSeq (NFData(rnf), force)
import Control.Exception (evaluate)
import Control.Monad ( filterM
                     , foldM
                     , forM
                     , forM_
                     , unless )
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.Foldable as Foldable
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing, doesFileExist, listDirectory)
import System.Environment (lookupEnv)
import System.Exit (die, exitFailure)
import System.FilePath (takeExtension, (</>))

import ContractEconomy ( ContractEconomy
                       , Event(Order, Sell)
                       , Input(..)
                       , closedInput
                       , firmSeries
                       , openInput )
import ExchangeAlgebra.Accounting.Account
  (AccountTitles(Cash, Products, RawMaterials, Sales, SalesCost))
import ExchangeAlgebra.Algebra (foldEntries)
import ExchangeAlgebra.Algebra.Base ( CountUnit(Amount, Dollar)
                                   , Element(wildcard)
                                   , Hat(Not)
                                   , HatBase((:<))
                                   , HatBaseClass(BasePart, base) )
import qualified ExchangeAlgebra.Algebra.Posting as Posting
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context (entriesPosting)
import ExchangeAlgebra.Simulation.Eval (Run(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..), entries)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Model ( Journals(..)
                                        , Obs(..)
                                        , Report(..)
                                        , RunError
                                        , When(..)
                                        , finalJournals
                                        , runModelWith
                                        , withRetention )
import ExchangeAlgebra.Simulation.Template.FixedPriceIO
  ( FinalDemand(..)
  , ForeignSupply(..)
  , Trade(..)
  , mkRoles
  , sale )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys (located)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (identityProducts)
import ExchangeAlgebra.Simulation.Template.Trade.Contract
  (ContractBase, ContractKey, Purpose(Material), ckDue, fulfil, issue, mkContractKey)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  (AccountBase, AccountKey, Good(..), Owner(..), SectorId(..))
import ExchangeAlgebra.Simulation.Types ( KitEvent(..)
                                        , Term
                                        , singleTermWindow
                                        , toTerm )
#endif

-- | Run the comparison or dump mode when requested, or pass the groups to Criterion.
defaultMain :: [Benchmark] -> IO ()
#ifdef MIN_VERSION_exchangealgebra_simulation
defaultMain benchmarks = do
  dump <- lookupEnv "EA_SIM_DUMP"
  comparison <- lookupEnv "EA_SIM_COMPARE"
  case (dump, comparison) of
    (Nothing, Nothing) -> Criterion.defaultMain benchmarks
    (Just path, Nothing) -> dumpJournals path
    (Nothing, Just paths) -> case break (== ':') paths of
      (left@(_:_), ':':right@(_:_)) | ':' `notElem` right -> compareDumps left right
      _ -> die "EA_SIM_COMPARE requires <dir-a>:<dir-b>"
    (Just _, Just _) -> die "Set only one of EA_SIM_DUMP and EA_SIM_COMPARE"
#else
defaultMain = Criterion.defaultMain
#endif

-- | Simulation cases are available with the separate simulation package.
simBenchmarks :: [Benchmark]
#ifdef MIN_VERSION_exchangealgebra_simulation
simBenchmarks =
  [Criterion.bgroup "Sim"
    [ Criterion.bgroup "ledger" (map ledgerBenchmarks [8, 64, 512])
    , Criterion.bgroup "carry"
        [ carryBenchmark count percent amounts
        | count <- [64, 512]
        , percent <- [0, 50, 90]
        , amounts <- [("integer", [1]), ("decimal", [0.1, 0.9])]
        ]
    , Criterion.bgroup "carry-term" (map carryTermBenchmark [8, 32, 128])
    , Criterion.bgroup "post" (map postBenchmark [8, 32, 128])
    , Criterion.bgroup "model"
        [modelBenchmarks count terms | count <- [8, 32, 128], terms <- [10, 30]]
    ]]
#else
simBenchmarks = []
#endif

#ifdef MIN_VERSION_exchangealgebra_simulation
type AccountLedger = Indexed.Ledger Int AccountBase

-- | All bases share one owner and have distinct goods, with one Not entry per base.
ledgerBenchmarks :: Int -> Benchmark
ledgerBenchmarks count = Criterion.env fixture $ \ledger ->
  Criterion.bgroup ("m=" ++ show count)
    [ Criterion.bench "queryIn-hit" $ Criterion.nf (\book -> query book (Good count)) ledger
    , Criterion.bench "queryIn-miss" $ Criterion.nf (\book -> query book (Good (count + 1))) ledger
    , Criterion.bench "queryIn-wildcard" $ Criterion.nf (\book -> query book wildcard) ledger
    , Criterion.bench "flowIn-hit" $ Criterion.nf (\book ->
        Indexed.flowIn book note owner Posting.NotSide (patternFor (Good count))) ledger
    , Criterion.bench "component" $ Criterion.nf (\book -> Indexed.component book owner) ledger
    ]
  where
    note = 1
    owner = Owner 1
    patternFor good = Not :< (Products, good, owner, Amount)

    query :: AccountLedger -> Good -> [(AccountKey, Indexed.Signed)]
    query book good = Indexed.queryIn book owner (patternFor good)

    fixture = do
      quantity <- requireRight (Posting.posted 1)
      let posting good = Posting.entry Posting.NotSide quantity (Products, Good good, owner, Amount)
          ledger = Foldable.foldl' (\book good -> Indexed.post note (posting good) book)
                                   (Indexed.emptyLedger :: AccountLedger)
                                   [1 .. count]
      evaluate (force ledger)

type ContractLedger = Indexed.Ledger (KitEvent (), Term) ContractBase

-- | Keep two of four posting terms. Closing fractions use nearest whole-contract counts.
carryBenchmark :: Int -> Int -> (String, [Double]) -> Benchmark
carryBenchmark count percent (values, quantities) = Criterion.env fixture $ \ledger ->
  Criterion.bench name $ Criterion.nf carry ledger
  where
    name = values ++ "/N=" ++ show count ++ "/closed=" ++ show percent ++ "%"
    closedCount = (count * percent + 50) `div` 100
    cutoff = toTerm 2

    fixture = do
      keys <- forM [1 .. count] $ \index ->
        requireRight $ mkContractKey (SectorId 1)
                                     (SectorId 2)
                                     (Good index)
                                     Material
                                     (toTerm (fromIntegral ((index - 1) `mod` 4)))
                                     ()
      ledger <- foldM record Indexed.emptyLedger (zip [1 ..] keys)
      let closed = length [key | key <- keys, Indexed.netAt ledger key == 0]
          indexed = HashMap.size (Indexed.component ledger (SectorId 1, SectorId 2))
          actual = (indexed, closed)
          expected = (count, closedCount)
      unless (actual == expected) $
        die (name ++ " expected " ++ show expected ++ " indexed and closed contracts, found "
             ++ show actual)
      evaluate (force ledger)

    record :: ContractLedger -> (Int, ContractKey) -> IO ContractLedger
    record ledger (index, key) = do
      let term = ckDue key
      issued <- requireRight (issue key 1)
      completions <- traverse (requireRight . fulfil key) (completionAmounts index)
      let opened = Indexed.post (Init, term) issued ledger
      pure $ Foldable.foldl' (\book posting -> Indexed.post (Model (), term) posting book)
                             opened
                             completions

    completionAmounts index
      | index <= closedCount = quantities
      | otherwise           = []

    carry :: ContractLedger -> ()
    carry ledger = case Indexed.carryBeforeClosing ((< cutoff) . snd) (Carryover, cutoff) ledger of
      Left reason -> error (name ++ " carry failed: " ++ show reason)
      Right carried -> rnf carried `seq` rnf (entries (Indexed.journal carried))

-- | A sale, order, or opening balance and its period.
type CarryNote = (KitEvent Event, Term)

-- | The account and contract ledgers at the same period boundary.
type CarryBooks = (Indexed.Ledger CarryNote AccountBase, Indexed.Ledger CarryNote ContractBase)

-- | Time both carries at the end of period 29, including evaluation of the two ledgers.
carryTermBenchmark :: Int -> Benchmark
carryTermBenchmark count = Criterion.env fixture $ \books ->
  Criterion.bench ("N=" ++ show count ++ "/T=30")
    $ Criterion.nf timed books
  where
    timed :: CarryBooks -> Either String CarryBooks
    timed = carryTerm (toTerm 29)

    fixture :: IO CarryBooks
    fixture = do
      input <- preparePosts count
      books <- either die (evaluate . force)
             $ prepareCarry input
      checkCarry count False books
      carried <- either die pure
               $ carryTerm (toTerm 29) books
      checkCarry count True carried
      pure books

-- | Keep the current period and carry earlier notes to its opening balance.
carryTerm :: Term -> CarryBooks -> Either String CarryBooks
carryTerm cutoff (accounts, contracts) = do
  booked <- either (Left . show) Right (Indexed.carryBefore expired target accounts)
  open   <- either (Left . show) Right (Indexed.carryBeforeClosing expired target contracts)
  pure (booked, open)
  where
    expired :: CarryNote -> Bool
    expired = (< cutoff) . snd

    target :: CarryNote
    target = (Carryover, cutoff)

-- | Each input row pairs orders with the next period's deliveries. Post those deliveries
-- before the next orders. Leave the last period open and its pending postings unmerged.
prepareCarry :: PostInput -> Either String CarryBooks
prepareCarry = go (Indexed.emptyLedger, Indexed.emptyLedger) []
  where
    go :: CarryBooks
       -> [(Posting.Posting Double AccountBase, Posting.Posting Double ContractBase)]
       -> PostInput
       -> Either String CarryBooks
    go books _ [] = Right books
    go (accounts, contracts) due ((order, orders, _, deliveries) : rest) =
      let current :: Term
          current = snd order

          note :: CarryNote
          note = (Model Sell, current)

          booked :: Indexed.Ledger CarryNote AccountBase
          booked = Foldable.foldl' (\ledger pair -> Indexed.post note (fst pair) ledger)
                                   (Indexed.clearFlows accounts)
                                   due

          closed :: Indexed.Ledger CarryNote ContractBase
          closed = Foldable.foldl' (\ledger pair -> Indexed.post note (snd pair) ledger)
                                   (Indexed.clearFlows contracts)
                                   due

          postOrder :: Posting.Posting Double ContractBase
                    -> Indexed.Ledger CarryNote ContractBase
                    -> Indexed.Ledger CarryNote ContractBase
          postOrder = Indexed.post order

          issued :: Indexed.Ledger CarryNote ContractBase
          issued = Foldable.foldl' (flip postOrder) closed orders

          books :: CarryBooks
          books = (booked, issued)
      in case rest of
           [] -> Right books
           _  -> do
             carried <- carryTerm current books
             go carried deliveries rest

-- | Check both sides of the timed boundary. Each firm makes 29 rounds of sales.
-- Cash nets to zero. Each route has one open order and one newly fulfilled order.
checkCarry :: Int -> Bool -> CarryBooks -> IO ()
checkCarry count carried (accounts, contracts) = do
  let current :: Term
      current = toTerm 29

      prior :: Term
      prior = toTerm 28

      saleCounts :: [(CarryNote, Int)]
      saleCounts = [((Model Sell, current), 24 * count)]

      orderCounts :: [(CarryNote, Int)]
      orderCounts = [((Model event, current), 4 * count) | event <- [Sell, Order]]

      previous :: Event -> Int -> [(CarryNote, Int)]
      previous event size = [((Model event, prior), size * count) | not carried]

      cutoff :: Term
      cutoff
        | carried   = current
        | otherwise = prior

      opening :: Int -> [(CarryNote, Int)]
      opening size = [((Carryover, cutoff), size * count)]

      expectedSales :: [(CarryNote, Int)]
      expectedSales = opening 7 ++ previous Sell 24 ++ saleCounts

      expectedOrders :: [(CarryNote, Int)]
      expectedOrders = opening 4 ++ previous Sell 4 ++ previous Order 4 ++ orderCounts

      counts :: Indexed.Partition b => Indexed.Ledger CarryNote b -> HashMap.HashMap CarryNote Int
      counts ledger = HashMap.map (foldEntries (\n _ _ -> n + 1) 0)
                    $ Journal.toMap
                    $ Indexed.journal ledger

      baseCount :: Indexed.Partition b => Indexed.Ledger CarryNote b -> Int
      baseCount ledger = Set.size
                       $ HashMap.foldl' (foldEntries collect) Set.empty
                       $ Journal.toMap
                       $ Indexed.journal ledger

      collect :: HatBaseClass b => Set.Set (BasePart b) -> Double -> b -> Set.Set (BasePart b)
      collect seen _ term = Set.insert (base term) seen

      contractCount :: Int
      contractCount
        | carried   = 8 * count
        | otherwise = 12 * count

      phase :: String
      phase
        | carried   = " after"
        | otherwise = " before"

      label :: String
      label = "Sim/carry-term N=" ++ show count ++ phase
  unless (baseCount accounts == 8 * count && baseCount contracts == contractCount) $
    die (label ++ " unexpected number of distinct journal bases")
  unless (counts accounts == HashMap.fromList expectedSales
          && counts contracts == HashMap.fromList expectedOrders) $
    die (label ++ " unexpected term counts by note")
  forM_ [1 .. count] $ \seller -> do
    let owner :: Owner
        owner = Owner seller

        balances :: HashMap.HashMap AccountKey Indexed.Signed
        balances = saleBalances count 29 seller

        expected :: HashMap.HashMap AccountKey Indexed.Signed
        expected
          | carried   = HashMap.filter (/= 0) balances
          | otherwise = balances
    unless (Indexed.component accounts owner == expected) $
      die (label ++ " incorrect balances for " ++ show owner)
    forM_ [1 .. 4] $ \distance -> do
      let route :: (SectorId, SectorId)
          route = (SectorId seller, SectorId (1 + (seller - 1 + distance) `mod` count))

          key :: Term -> IO ContractKey
          key due = requireRight
                  $ mkContractKey (fst route) (snd route) (Good seller) Material due ()

      done <- key (toTerm 29)
      open <- key (toTerm 30)

      let remaining :: [(ContractKey, Indexed.Signed)]
          remaining = (open, fromIntegral distance / 8) : [(done, 0) | not carried]
      unless (Indexed.component contracts route == HashMap.fromList remaining) $
        die (label ++ " incorrect contract balances for " ++ show route)

-- | Compute one firm's balances after a given number of deliveries on each route.
saleBalances :: Int -> Int -> Int -> HashMap.HashMap AccountKey Indexed.Signed
saleBalances count periods seller =
  HashMap.fromList
  $ [ ((Products, good, owner, Amount), negate volume)
    , ((Cash, wildcard, owner, Dollar), 0)
    , ((Sales, good, owner, Dollar), volume)
    , ((SalesCost, good, owner, Dollar), volume * (10 / 32))
    ] ++ [ ((RawMaterials, Good (1 + (seller - 1 - d) `mod` count), owner, Amount)
           , fromIntegral periods * fromIntegral d / 8)
         | d <- [1 .. 4] ]
  where
    owner :: Owner
    owner = Owner seller

    good :: Good
    good = Good seller

    volume :: Indexed.Signed
    volume = fromIntegral periods * (10 / 8)

-- | Orders by buyer and paired sales and deliveries by supplier, in period order.
type PostInput = [( (KitEvent Event, Term)
                  , [Posting.Posting Double ContractBase]
                  , (KitEvent Event, Term)
                  , [(Posting.Posting Double AccountBase, Posting.Posting Double ContractBase)] )]

-- | Post all 30 periods to two empty ledgers and force all four indexes of each.
postBenchmark :: Int -> Benchmark
postBenchmark count = Criterion.env (preparePosts count) $ \input ->
  Criterion.bench ("N=" ++ show count ++ "/T=30") $ Criterion.nf forcePosts input

-- | Leave the pending journals unmerged, as in a stage without journal readouts.
forcePosts :: PostInput -> ()
forcePosts input = Indexed.forceIndexes accounts `seq` Indexed.forceIndexes contracts
  where
    (accounts, contracts) = recordPosts input

-- | Keep every note, including flows from earlier periods, until the final readout.
recordPosts :: PostInput
            -> ( Indexed.Ledger (KitEvent Event, Term) AccountBase
               , Indexed.Ledger (KitEvent Event, Term) ContractBase )
recordPosts = Foldable.foldl' period (Indexed.emptyLedger, Indexed.emptyLedger)
  where
    period (accounts, contracts) (order, orders, sell, deliveries) =
      let issued = Foldable.foldl' (flip (Indexed.post order)) contracts orders
      in issued `seq` Foldable.foldl' deliver (accounts, issued) deliveries
      where
        deliver (book, open) (sold, fulfilled) =
          let booked = Indexed.post sell sold book
              closed = Indexed.post sell fulfilled open
          in booked `seq` closed `seq` (booked, closed)

-- | Build four domestic routes per producer using the coefficients in 'scaledInput'.
-- Check every scalar count and final balance before Criterion starts timing.
preparePosts :: Int -> IO PostInput
preparePosts count = do
  products <- requireRight (identityProducts (Set.fromList (map SectorId firms)))
  roles <- requireRight (mkRoles products Set.empty Nothing)
  input <- forM [1 .. periods] $ \period -> do
    let due = toTerm (fromIntegral period)
        order = (Model Order, toTerm (fromIntegral (period - 1)))
        sell = (Model Sell, due)
    orders <- forM firms $ \buyer -> fmap mconcat $ forM distances $ \distance -> do
      key <- contract (shift buyer (-distance)) buyer due
      requireRight (issue key (quantity distance))
    deliveries <- forM firms $ \seller -> do
      pairs <- forM distances $ \distance -> do
        let buyer = shift seller distance
            trade = Trade roles
                          (located (SectorId seller) ())
                          (located (SectorId buyer) ())
                          (Good seller)
                          Material
                          1
        key <- contract seller buyer due
        fulfilled <- requireRight (fulfil key (quantity distance))
        sold <- requireRight (entriesPosting (sale trade cost (quantity distance)))
        pure (sold, fulfilled)
      pure (mconcat (map fst pairs), mconcat (map snd pairs))
    pure (order, orders, sell, deliveries)
  prepared <- evaluate (force input)
  let (accounts, contracts) = recordPosts prepared
      valid (_, orders, _, deliveries) =
        all ((== 4) . scalars) orders
        && all (\(sold, done) -> scalars sold == 24 && scalars done == 4) deliveries
  unless (all valid prepared) $ die "Sim/post expected 4 issues, 24 sale terms and 4 deliveries"
  forM_ firms $ \seller -> do
    let owner = Owner seller
        expected :: HashMap.HashMap AccountKey Indexed.Signed
        expected = saleBalances count periods seller
    unless (Indexed.component accounts owner == expected) $
      die ("Sim/post incorrect balances for " ++ show owner)
    forM_ distances $ \distance -> do
      let buyer = shift seller distance
      keys <- traverse (contract seller buyer . toTerm . fromIntegral) [1 .. periods]
      unless (Indexed.component contracts (SectorId seller, SectorId buyer)
              == HashMap.fromList [(key, 0) | key <- keys]) $
        die ("Sim/post expected 30 closed contracts for " ++ show (seller, buyer))
  pure prepared
  where
    periods = 30 :: Int
    firms = [1 .. count]
    distances = [1 .. 4]
    shift firm distance = 1 + (firm - 1 + distance) `mod` count
    quantity distance = fromIntegral distance / 8
    cost = 10 / 32

    contract :: Int -> Int -> Term -> IO ContractKey
    contract seller buyer due =
      requireRight $ mkContractKey (SectorId seller) (SectorId buyer) (Good seller) Material due ()

    -- The Posting instance alone only forces some nested keys to weak head normal form.
    scalars :: (HatBaseClass b, NFData b) => Posting.Posting Double b -> Int
    scalars = foldEntries (\n value key -> rnf (value, key) `seq` n + 1) 0 . Posting.postingAlg

-- | Use distinct sector IDs for producers, the final user, and the foreign supplier.
scaledInput :: Int -> Input -> Input
scaledInput count example = example
  { producerCount = count
  , domesticRows = [[coefficient good producer | producer <- producers] | good <- producers]
  , finalDemand = FinalDemand
      (Map.fromList [((consumer, Good good), 1) | good <- producers])
      (Set.singleton consumer)
      Map.empty
  , outside = const (ForeignSupply (SectorId foreignId) (Set.singleton foreignGood))
              <$> outside example
  , importRows = [(foreignGood, producer, coefficientValue)
                 | (_, producer, coefficientValue) <- importRows example]
  }
  where
    producers = [1 .. count]
    consumer = SectorId (count + 1)
    foreignId = count + 2
    foreignGood = Good foreignId
    -- Each good has four domestic customers. Every row sums to 10/32.
    coefficient good producer
      | distance >= 1 && distance <= 4 = fromIntegral distance / 32
      | otherwise                     = 0
      where
        distance = (producer - good) `mod` count

retentionPolicies :: [(String, LedgerPolicy)]
retentionPolicies = [("keep-all", KeepAll), ("carryover-after-1", CarryoverAfter singleTermWindow)]

modelRun :: Int -> Run Term
modelRun terms = Run (toTerm 0, toTerm (fromIntegral (terms - 1))) 1729

newtype ModelInput = ModelInput Input

-- Force the generated tables. Input's functions come from the original example.
instance NFData ModelInput where
  rnf (ModelInput input) =
    rnf (domesticRows input, importRows input) `seq`
    rnf (fdBase demand, fdSectors demand, fdAdditions demand) `seq`
    rnf (fmap (\supplier -> (fsSupplier supplier, fsGoods supplier)) (outside input))
    where
      demand = finalDemand input

-- | Run the closed economy and consume every field of every observation row.
modelBenchmarks :: Int -> Int -> Benchmark
modelBenchmarks count terms =
  Criterion.bgroup condition
    [ Criterion.env (prepare name policy) $ \input ->
        Criterion.bench name $ Criterion.nf (runRows policy) input
    | (name, policy) <- retentionPolicies ]
  where
    condition = "N=" ++ show count ++ "/T=" ++ show terms

    prepare name policy = do
      input <- evaluate (force (ModelInput (scaledInput count closedInput)))
      rows <- requireRight (observeRows policy input)
      let actual = length rows
          expected = count * terms
          label = "Sim/model/" ++ condition ++ "/" ++ name
      unless (actual == expected) $
        die (label ++ " expected " ++ show expected ++ " observation rows, found " ++ show actual)
      putStrLn (label ++ " validated " ++ show actual ++ " observation rows")
      pure input

    observeRows :: LedgerPolicy
                -> ModelInput
                -> Either (RunError ContractEconomy) [Obs ContractEconomy]
    observeRows policy (ModelInput input) =
      reportRows <$> runModelWith @ContractEconomy (withRetention policy)
                                                   input
                                                   (modelRun terms)
                                                   firmSeries

    runRows policy input =
      case observeRows policy input of
        Left reason -> error ("ContractEconomy run failed: " ++ show reason)
        Right rows -> foldr (\row rest -> forceRow row `seq` rest) () rows

    forceRow :: Obs ContractEconomy -> ()
    forceRow row = forceWhen (obsWhen row) `seq`
      rnf (obsTerm row, obsAgent row, obsName row, obsValue row)

    forceWhen (After event) = rnf event
    forceWhen TermEnd = ()
    forceWhen NextBoundary = ()

dumpCases :: [(FilePath, Input, LedgerPolicy)]
dumpCases =
  [ (economy ++ "-" ++ retention ++ ".bin", scaledInput 8 input, policy)
  | (economy, input) <- [("closed", closedInput), ("open", openInput)]
  , (retention, policy) <- retentionPolicies ]

dumpJournals :: FilePath -> IO ()
dumpJournals directory = do
  createDirectoryIfMissing True directory
  forM_ dumpCases $ \(file, input, policy) -> do
    report <- requireRight $
      runModelWith @ContractEconomy (withRetention policy) input (modelRun 12) finalJournals
    case reportJournals report of
      Just journals -> Bytes.writeFile (directory </> file) (Binary.encode journals)
      Nothing -> die ("Missing final journals for " ++ file)

compareDumps :: FilePath -> FilePath -> IO ()
compareDumps left right = do
  leftFiles <- binFiles left
  rightFiles <- binFiles right
  let expected = Set.fromList [file | (file, _, _) <- dumpCases]
      unexpected = Set.difference (Set.union leftFiles rightFiles) expected
  matches <- forM dumpCases $ \(file, _, _) -> do
    (status, matches) <- case (Set.member file leftFiles, Set.member file rightFiles) of
      (False, False) -> pure ("missing in both directories", False)
      (False, True)  -> pure ("missing in first directory", False)
      (True, False)  -> pure ("missing in second directory", False)
      (True, True)   -> compareFiles file
    putStrLn (file ++ " " ++ status)
    pure matches
  forM_ (Set.toAscList unexpected) $ \file -> putStrLn (file ++ " unexpected")
  unless (and matches && Set.null unexpected) exitFailure
  where
    binFiles directory = do
      names <- listDirectory directory
      files <- filterM (doesFileExist . (directory </>))
                       [name | name <- names, takeExtension name == ".bin"]
      pure (Set.fromList files)

    compareFiles file = do
      a <- Bytes.readFile (left </> file)
      b <- Bytes.readFile (right </> file)
      let result
            | a == b        = ("bytes-equal", True)
            | mapsEqual a b = ("map-equal", True)
            | otherwise     = ("differ", False)
      pure result

mapsEqual :: Bytes.ByteString -> Bytes.ByteString -> Bool
mapsEqual a b = case (decode a, decode b) of
  (Just left, Just right) ->
    Journal.toMap (accountJournal left) == Journal.toMap (accountJournal right)
    && Journal.toMap (contractJournal left) == Journal.toMap (contractJournal right)
  _ -> False
  where
    decode bytes = case Binary.decodeOrFail @(Journals ContractEconomy) bytes of
      Right (remaining, _, journals) | Bytes.null remaining -> Just journals
      _ -> Nothing

requireRight :: Show e => Either e a -> IO a
requireRight = either (die . show) pure
#endif
