-- | CSV round trips, output bytes, and checked input construction.
-- Tests exercise the IO layer using the shared Support fixtures.
-- Start with 'runTests' for the suite's execution order.
module IO.InputOutputSpec (runTests) where

import ExchangeAlgebra.Accounting.Account
import ExchangeAlgebra.Accounting.Exchange
import ExchangeAlgebra.Journal
import qualified ExchangeAlgebra.IO.Input      as EC
import qualified ExchangeAlgebra.IO.Input as ECC
import qualified ExchangeAlgebra.Accounting.Account as PP
import qualified ExchangeAlgebra.IO.Input.Csv  as ECsv
import qualified ExchangeAlgebra.Accounting.Account as Registry
import qualified ExchangeAlgebra.Algebra  as EA
import qualified ExchangeAlgebra.Journal  as EJ
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import qualified ExchangeAlgebra.IO.Output.Statements    as EW
import qualified ExchangeAlgebra.IO.Output.Csv as EW
import qualified Data.List           as L
import qualified Data.List.NonEmpty  as NE
import qualified Data.Map.Strict     as Map
import qualified Data.Text           as T
import Control.Exception (ErrorCall, displayException, try)
import Control.Monad (forM_)
import System.Directory (getFileSize)
import System.Exit (exitFailure)
import Data.Time (Day, TimeOfDay(..), fromGregorian)
import Test.QuickCheck hiding (Fixed)
import Support (assertEqual
               , readFileStrict
               , quickProp
               , CheckedAlgM
               , exactBalancedForTest
               , withTestTemporaryFile
               )

-- ================================================================
-- CSV Write tests
-- ================================================================

testCsvTranspose :: IO ()
testCsvTranspose = do
    quickProp "csvTranspose: indexed cells and padding" $
        forAll (listOf (listOf (T.pack <$> arbitrary))) $ \rows ->
            EW.csvTranspose rows === indexedTranspose rows

    -- Square matrix
    let input1 = [ [T.pack "a", T.pack "b"]
                 , [T.pack "c", T.pack "d"] ]
        expected1 = [ [T.pack "a", T.pack "c"]
                    , [T.pack "b", T.pack "d"] ]
    assertEqual "CSV.transpose square matrix" expected1 (EW.csvTranspose input1)

    -- Ragged matrix (shorter rows padded with empty)
    let input2 = [ [T.pack "a", T.pack "b", T.pack "c"]
                 , [T.pack "d"] ]
        expected2 = [ [T.pack "a", T.pack "d"]
                    , [T.pack "b", T.empty]
                    , [T.pack "c", T.empty] ]
    assertEqual "CSV.transpose ragged matrix" expected2 (EW.csvTranspose input2)

    -- Single row
    let input3 = [[T.pack "x", T.pack "y", T.pack "z"]]
        expected3 = [[T.pack "x"], [T.pack "y"], [T.pack "z"]]
    assertEqual "CSV.transpose single row" expected3 (EW.csvTranspose input3)

    -- Empty
    assertEqual "CSV.transpose empty" ([] :: [[T.Text]]) (EW.csvTranspose [])
    assertEqual "CSV.transpose empty rows" [] (EW.csvTranspose [[], []])

-- | Read the source cell at (row, column) for each output position.
indexedTranspose :: [[T.Text]] -> [[T.Text]]
indexedTranspose rows =
    [ [Map.findWithDefault T.empty (row, column) cells | row <- [1 .. length rows]]
    | column <- [1 .. maximum (0 : L.map length rows)] ]
  where
    cells :: Map.Map (Int, Int) T.Text
    cells = Map.fromList
        [ ((row, column), value)
        | (row, values)    <- zip [1 ..] rows
        , (column, value)  <- zip [1 ..] values ]

-- | Use a separate time element so a wildcard can coexist with a concrete date.
type JournalBase = HatBase (AccountTitles, Name, CountUnit, Subject, Wild Day, Wild TimeOfDay)

-- | Generate a mixed day and reserve two days for single-sided entries.
genJournalBases :: Gen [JournalBase]
genJournalBases = do
    extra <- listOf $ do
        direction <- elements [Hat, Not]
        title     <- genAccountTitle
        time      <- elements [Wild, Exactly (TimeOfDay 9 0 0)]
        day       <- elements [3, 4, 5]
        pure (base direction title day time)
    mixed <- shuffle $
        [ base Not Cash 3 Wild
        , base Hat Cash 3 Wild
        , base Not Cash 3 (Exactly (TimeOfDay 9 0 0))
        ] ++ extra
    pure (base Not Cash 3 Wild : base Not Cash 1 Wild : base Not Sales 2 Wild : mixed)
  where
    base :: Hat -> AccountTitles -> Int -> Wild TimeOfDay -> JournalBase
    base direction title day time =
        direction :< (title, T.empty, Yen, T.empty, Exactly (fromGregorian 2024 4 day), time)

-- | Every generated base has a concrete date.
journalDay :: JournalBase -> Day
journalDay (_ :< (_, _, _, _, Exactly day, _)) = day
journalDay (_ :< (_, _, _, _, Wild, _))        = error "journal fixture requires a date"

-- | Derive the side from the normal balance, contra status, and direction.
journalSide :: JournalBase -> Side
journalSide (direction :< (title, _, _, _, _, _))
    | (direction == Hat) /= classifyAccountContra title = switchSide normal
    | otherwise                                         = normal
  where
    normal :: Side
    normal = defaultSide (classifyAccountDivision title)

-- | Check the generated input before comparing either value type.
checkJournalBases :: [JournalBase] -> Property
checkJournalBases bases = conjoin
    [ counterexample "multiple days" (length days > 1)
    , counterexample "out of date order" (dates /= L.sort dates)
    , counterexample "debit only" (any (only Debit) days)
    , counterexample "credit only" (any (only Credit) days)
    , counterexample "repeated base" (length (L.nub bases) < length bases)
    , counterexample "both directions" (any hasBothDirections bases)
    , counterexample "wildcard time" (any hasWildTime bases)
    ]
  where
    dates :: [Day]
    dates = L.map journalDay bases

    days :: [Day]
    days = L.nub dates

    only :: Side -> Day -> Bool
    only side day = all (\b -> journalSide b == side) (L.filter ((== day) . journalDay) bases)

    hasBothDirections :: JournalBase -> Bool
    hasBothDirections (Hat :< b) = (Not :< b) `elem` bases
    hasBothDirections _          = False

    hasWildTime :: JournalBase -> Bool
    hasWildTime (_ :< (_, _, _, _, _, time)) = time == Wild

-- | Sort the input list stably and pair the two sides by position within a day.
expectedJournal :: Show v => [(JournalBase, v)] -> [[T.Text]]
expectedJournal entries =
    L.map T.pack ["Day", "Debit", "Amount", "Credit", "Amount"] : concatMap renderDay groups
  where
    key :: (JournalBase, a) -> (Day, Side, AccountTitles, JournalBase)
    key (b@(_ :< (title, _, _, _, _, _)), _) = (journalDay b, journalSide b, title, b)

    groups = L.groupBy (\x y -> journalDay (fst x) == journalDay (fst y)) (L.sortOn key entries)

    renderDay :: Show a => [(JournalBase, a)] -> [[T.Text]]
    renderDay [] = []
    renderDay group@((b, _) : _) =
        let (debits, credits) = L.partition ((== Debit) . journalSide . fst) group
        in pairRows (T.pack (show (journalDay b))) debits credits

    pairRows :: Show a => T.Text -> [(JournalBase, a)] -> [(JournalBase, a)] -> [[T.Text]]
    pairRows _ [] [] = []
    pairRows date debits credits =
        let (left,  moreDebits)  = cells debits
            (right, moreCredits) = cells credits
        in (date : left ++ right) : pairRows T.empty moreDebits moreCredits

    cells :: Show a => [(JournalBase, a)] -> ([T.Text], [(JournalBase, a)])
    cells [] = ([T.empty, T.empty], [])
    cells ((_ :< (title, _, _, _, _, _), value) : rest) =
        ([T.pack (show title), T.pack (show value)], rest)

-- | Distinct positive amounts expose any reversal or aggregation of repeated terms.
checkJournalRows :: EA.HatVal v => (Int -> v) -> [JournalBase] -> Property
checkJournalRows amount bases =
    let entries = zip bases (L.map amount [1 ..])
        alg     = EA.fromList [value .@ b | (b, value) <- entries]
    in EW.journalRows alg journalDay === expectedJournal entries

-- | A failed date lookup must precede even the CSV header write.
testWriteJournalDateError :: IO ()
testWriteJournalDateError = withTestTemporaryFile $ \path -> do
    let day = Exactly (fromGregorian 2024 4 1)
        alg = (1 .@ Not :< (Cash, day))
           .+ (2 .@ Not :< (Sales, day))
           :: EA.Alg Double (HatBase (AccountTitles, Wild Day))
        getDay :: HatBase (AccountTitles, Wild Day) -> Day
        getDay (_ :< (Sales, _))       = error "invalid journal date"
        getDay (_ :< (_, Exactly d))   = d
        getDay (_ :< (_, Wild))        = error "unexpected wildcard date"
    result <- try (EW.writeJournal path alg getDay) :: IO (Either ErrorCall ())
    bytes  <- getFileSize path
    assertEqual "writeJournal: date exception" True $
        case result of
            Left ex  -> "invalid journal date" `L.isPrefixOf` displayException ex
            Right () -> False
    assertEqual "writeJournal: no bytes before date exception" 0 bytes

testWriteJournalPinned :: IO ()
testWriteJournalPinned = withTestTemporaryFile $ \path -> do
    let d1 = Exactly (fromGregorian 2024 4 1)
        d2 = Exactly (fromGregorian 2024 4 2)
        d3 = Exactly (fromGregorian 2024 4 3)

        -- Invariant: Every entry in alg has a date.
        getDay' :: HatBase (AccountTitles, Wild Day) -> Day
        getDay' (_ :< (_, Exactly day)) = day
        getDay' (_ :< (_, Wild))        = error "writeJournal fixture requires a date on every entry"

        alg = (100 .@ Not :< (Cash, d1))
            .+ (100 .@ Not :< (CapitalStock, d1))
            .+ (50  .@ Not :< (Cash, d2))
            .+ (50  .@ Not :< (Sales, d2))
            .+ (30  .@ Not :< (Cash, d3))
            .+ (10  .@ Not :< (AccountsReceivable, d3))
            .+ (40  .@ Not :< (Sales, d3))
            :: EA.Alg Double (HatBase (AccountTitles, Wild Day))
    EW.writeJournal path alg getDay'
    raw <- readFileStrict path
    let lns = lines raw
    assertEqual "writeJournal pinned: line count" 5 (length lns)
    assertEqual "writeJournal pinned: header"
        "\"Day\",\"Debit\",\"Amount\",\"Credit\",\"Amount\"" (lns !! 0)
    assertEqual "writeJournal pinned: day1"
        "\"2024-04-01\",\"Cash\",\"100.0\",\"CapitalStock\",\"100.0\"" (lns !! 1)
    assertEqual "writeJournal pinned: day2"
        "\"2024-04-02\",\"Cash\",\"50.0\",\"Sales\",\"50.0\"" (lns !! 2)
    assertEqual "writeJournal pinned: day3 debit order, credit, and padding"
        [ "\"2024-04-03\",\"Cash\",\"30.0\",\"Sales\",\"40.0\""
        , "\"\",\"AccountsReceivable\",\"10.0\",\"\",\"\""
        ]
        (drop 3 lns)

-- ================================================================
-- ExchangeAlgebra.IO.Input.Csv: generic journal CSV reader.
-- Read-only round-trip property: a generated list of postings rendered to a
-- fixed-schema CSV string parses back to exactly the term built directly by
-- journalFromSides (MoneyDecimal = exact, so strict equality, no tolerance).
-- ================================================================

-- concrete account titles only (no wildcard); use canonical Show names so the
-- CSV round-trip does not exercise the ambiguous-alias path.
genAccountTitle :: Gen AccountTitles
genAccountTitle = elements PP.concreteAccountTitles

genSideCsv :: Gen Side
genSideCsv = elements [Debit, Credit]

-- non-negative MoneyDecimal with up to 2 decimal places, written exactly as a
-- decimal literal (terminating) so scientificAmount parses it back exactly.
genAmountMD :: Gen (MoneyDecimal, T.Text)
genAmountMD = do
    whole  <- choose (0, 99999) :: Gen Integer
    cents  <- choose (0, 99)    :: Gen Integer
    let txt = T.pack (show whole) <> T.pack "." <>
              T.pack (let s = show cents in if length s == 1 then '0':s else s)
        val = fromRational (toRational whole + toRational cents / 100) :: MoneyDecimal
    pure (val, txt)

genPostingCsv :: Gen (Side, AccountTitles, MoneyDecimal, T.Text)
genPostingCsv = do
    s        <- genSideCsv
    a        <- genAccountTitle
    (v, vtx) <- genAmountMD
    pure (s, a, v, vtx)

renderCsv :: [(Side, AccountTitles, MoneyDecimal, T.Text)] -> T.Text
renderCsv rows =
    T.unlines (header : L.map line rows)
  where
    header = T.pack "side,account,amount"
    line (s, a, _, vtx) =
        T.intercalate (T.pack ",")
            [ sideText s, T.pack (show a), vtx ]
    sideText Debit  = T.pack "debit"
    sideText Credit = T.pack "credit"
    sideText Side   = T.pack "debit"   -- unused (generator never yields wildcard)

testConvertCsvRoundTrip :: IO ()
testConvertCsvRoundTrip = do
    quickProp "convert-csv: render -> parse is exact (MoneyDecimal)" $
        forAll (resize 30 (listOf genPostingCsv)) $ \rows ->
            let csv      = renderCsv rows
                expected = EC.journalFromSides
                             [ (s, a, v) | (s, a, v, _) <- rows ]
                           :: EA.Alg MoneyDecimal (HatBase AccountTitles)
                parsed   = ECsv.parseJournalCsv csv
                           :: Either EC.ConvError
                                     (EA.Alg MoneyDecimal (HatBase AccountTitles))
            in parsed == Right expected

    -- structural guards: bad header, unknown account, negative amount, bad arity.
    let badHeader = T.pack "s,a,amt\ndebit,Cash,1\n"
        badAcct   = T.pack "side,account,amount\ndebit,Goodwill_X,1\n"
        badAmt    = T.pack "side,account,amount\ndebit,Cash,-1\n"
        badArity  = T.pack "side,account,amount\ndebit,Cash\n"
        run t = ECsv.parseJournalCsv t
                  :: Either EC.ConvError
                            (EA.Alg MoneyDecimal (HatBase AccountTitles))
        expectLeft label pat t = case run t of
            Left e | pat e     -> putStrLn ("[PASS] " ++ label)
                   | otherwise -> do putStrLn ("[FAIL] " ++ label ++ ": wrong error " ++ show e); exitFailure
            Right _            -> do putStrLn ("[FAIL] " ++ label ++ ": accepted bad input"); exitFailure
    expectLeft "convert-csv: rejects bad header"
        (\e -> case e of EC.MalformedCsv _ -> True; _ -> False) badHeader
    expectLeft "convert-csv: rejects unknown account"
        (\e -> case e of EC.UnknownAccount _ -> True; _ -> False) badAcct
    expectLeft "convert-csv: rejects negative amount"
        (\e -> case e of EC.BadAmount _ -> True; _ -> False) badAmt
    expectLeft "convert-csv: rejects wrong field count"
        (\e -> case e of EC.MalformedCsv _ -> True; _ -> False) badArity

type CheckedJournalM = EJ.Journal Int MoneyDecimal (HatBase AccountTitles)

checkedEntryM :: [(Side, AccountTitles, MoneyDecimal)]
              -> Either (NE.NonEmpty (ECC.EntryError MoneyDecimal)) CheckedAlgM
checkedEntryM = ECC.checkedEntry

checkedJournalM :: [(Int, [(Side, AccountTitles, MoneyDecimal)])]
                -> Either (NE.NonEmpty (ECC.JournalError Int MoneyDecimal)) CheckedJournalM
checkedJournalM = ECC.checkedJournal

genPositiveAmountMD :: Gen MoneyDecimal
genPositiveAmountMD = fromInteger <$> choose (1, 9999)

genCheckedAmountMD :: Gen MoneyDecimal
genCheckedAmountMD = fromInteger <$> choose (-5, 20)

genCheckedSide :: Gen Side
genCheckedSide = frequency
    [ (8, elements [Debit, Credit])
    , (1, pure Side)
    ]

genCheckedAccountTitle :: Gen AccountTitles
genCheckedAccountTitle = frequency
    [ (12, genAccountTitle)
    , (1, pure AccountTitle)
    ]

genCheckedPosting :: Gen (Side, AccountTitles, MoneyDecimal)
genCheckedPosting =
    (,,) <$> genCheckedSide <*> genCheckedAccountTitle <*> genCheckedAmountMD

genAcceptedEntryRows :: Gen [(Side, AccountTitles, MoneyDecimal)]
genAcceptedEntryRows = do
    amount <- genPositiveAmountMD
    debitAccount <- genOrdinaryPostingTitle
    creditAccount <- genOrdinaryPostingTitle
    pure [ (Debit, debitAccount, amount)
         , (Credit, creditAccount, amount)
         ]

genOrdinaryPostingTitle :: Gen AccountTitles
genOrdinaryPostingTitle = elements
    [ title
    | title <- Registry.concreteAccountTitles
    , Just semantics <- [Registry.accountSemantics title]
    , Registry.asemPostingCapability semantics == OrdinaryPosting
    ]

genCheckedEntryRows :: Gen [(Side, AccountTitles, MoneyDecimal)]
genCheckedEntryRows = frequency
    [ (5, resize 8 (listOf genCheckedPosting))
    , (3, genAcceptedEntryRows)
    , (1, pure [])
    ]

genKnownCertPosting :: Gen (Side, AccountTitles, MoneyDecimal)
genKnownCertPosting =
    (,,) <$> elements [Debit, Credit] <*> genAccountTitle <*> genCheckedAmountMD

genKnownCertJournal :: Gen [(Int, [(Side, AccountTitles, MoneyDecimal)])]
genKnownCertJournal = do
    rows <- resize 6 (listOf (resize 6 (listOf genKnownCertPosting)))
    pure (zip [1..] rows)

sideTextForCert :: Side -> T.Text
sideTextForCert Debit  = T.pack "debit"
sideTextForCert Credit = T.pack "credit"
sideTextForCert Side   = T.pack "Side"

textJournalForCert
    :: [(Int, [(Side, AccountTitles, MoneyDecimal)])]
    -> [(Int, [(T.Text, T.Text, MoneyDecimal)])]
textJournalForCert = L.map renderEntry
  where
    renderEntry (txid, rows) = (txid, L.map renderPosting rows)
    renderPosting (side, account, amount) =
        (sideTextForCert side, T.pack (show account), amount)

checkedJournalTextReference
    :: [(Int, [(T.Text, T.Text, MoneyDecimal)])]
    -> Either (NE.NonEmpty (ECC.JournalError Int MoneyDecimal)) CheckedJournalM
checkedJournalTextReference entries =
    case errors of
        []     -> Right (L.foldl' (.+) mempty journals)
        e : es -> Left (e NE.:| es)
  where
    checked =
        [ (txid, ECC.checkedEntryText rows)
        | (txid, rows) <- entries
        ]
    errors =
        [ ECC.EntryErrors txid errs
        | (txid, Left errs) <- checked
        ]
    journals =
        [ alg .| txid
        | (txid, Right alg) <- checked
        ]

prop_certifyKnownAccountsMatchesCheckedJournal :: Property
prop_certifyKnownAccountsMatchesCheckedJournal =
    forAll genKnownCertJournal $ \entries ->
        let textEntries = textJournalForCert entries
        in case ( ECC.certifyJournalText textEntries
             , checkedJournalTextReference textEntries
             , checkedJournalM entries
             ) of
            (ECC.FullyResolved actual, Right textExpected, Right expected) ->
                EJ.toMap actual == EJ.toMap textExpected
                && EJ.toMap actual == EJ.toMap expected
            (ECC.Rejected _, Left _, Left _) -> True
            _                                  -> False

prop_certifyUnknownAccountPreservesBalance :: Property
prop_certifyUnknownAccountPreservesBalance =
    forAll genAcceptedEntryRows $ \rows ->
        let replaceAccount (side, _, amount) =
                (sideTextForCert side, T.pack "NoSuchAccount_XYZ", amount)
        in case ECC.certifyJournalText [(1 :: Int, L.map replaceAccount rows)] of
            ECC.BalancedUnresolved {} -> True
            _                         -> False

prop_certifyImbalancePrecedesUnknownAccount :: Property
prop_certifyImbalancePrecedesUnknownAccount =
    forAll genPositiveAmountMD $ \amount ->
        let input =
                [ (1 :: Int,
                    [ (T.pack "debit", T.pack "NoSuchAccount_XYZ", amount)
                    , (T.pack "credit", T.pack "Cash", amount + 1)
                    ])
                ]
        in case ECC.certifyJournalText input of
            ECC.Rejected errs -> any journalHasImbalance (NE.toList errs)
            _                 -> False
  where
    journalHasImbalance (ECC.EntryErrors _ errs) =
        any isImbalanced (NE.toList errs)
    journalHasImbalance _ = False

    isImbalanced ECC.Imbalanced {} = True
    isImbalanced _                 = False

prop_certifyDuplicateTxIdAlwaysRejected :: Property
prop_certifyDuplicateTxIdAlwaysRejected =
    forAll genAcceptedEntryRows $ \rows ->
        let input = textJournalForCert [(1, rows), (1, rows)]
        in case ECC.certifyJournalText input of
            ECC.Rejected errs -> ECC.DuplicateTxId 1 `elem` NE.toList errs
            _                 -> False

prop_certifyBalancedUnresolvedTotals :: Property
prop_certifyBalancedUnresolvedTotals =
    forAll genPositiveAmountMD $ \amount ->
        let input =
                [ (1 :: Int,
                    [ (T.pack "debit", T.pack "NoSuchAccount_XYZ", amount)
                    , (T.pack "credit", T.pack "Sales", amount)
                    ])
                ]
        in case ECC.certifyJournalText input of
            ECC.BalancedUnresolved
                { ECC._certDebitTotal = debitTotal
                , ECC._certCreditTotal = creditTotal
                } -> debitTotal == creditTotal
                     && debitTotal == amount
                     && creditTotal == amount
            _ -> False

checkedEntryAcceptsSpec :: [(Side, AccountTitles, MoneyDecimal)] -> Bool
checkedEntryAcceptsSpec rows =
    not (null rows)
    && all validPosting rows
    && exactBalancedForTest (EC.journalFromSides rows :: CheckedAlgM)
  where
    validPosting (side, account, amount) =
        side /= Side
        && account /= AccountTitle
        && maybe False
            (PP.postingAllowedIn PP.OrdinaryJournal
                . Registry.asemPostingCapability)
            (Registry.accountSemantics account)
        && amount > 0
        && not (EA.isErrorValue amount)


-- | Check the closed posting policy and every checked-conversion entry point.
testPostingCapabilityGate :: IO ()
testPostingCapabilityGate = do
    let contexts =
            [ PP.OrdinaryJournal
            , PP.ClosingProcess
            , PP.ConsolidationWorksheet
            , PP.EngineComputation
            ]
        capabilities =
            [ OrdinaryPosting
            , ClosingOnly
            , ConsolidationOnly
            , EngineGeneratedOnly
            , NotPostable
            ]
        truthTable =
            [ (PP.OrdinaryJournal,        OrdinaryPosting,     True)
            , (PP.OrdinaryJournal,        ClosingOnly,         False)
            , (PP.OrdinaryJournal,        ConsolidationOnly,   False)
            , (PP.OrdinaryJournal,        EngineGeneratedOnly, False)
            , (PP.OrdinaryJournal,        NotPostable,         False)
            , (PP.ClosingProcess,         OrdinaryPosting,     True)
            , (PP.ClosingProcess,         ClosingOnly,         True)
            , (PP.ClosingProcess,         ConsolidationOnly,   False)
            , (PP.ClosingProcess,         EngineGeneratedOnly, False)
            , (PP.ClosingProcess,         NotPostable,         False)
            , (PP.ConsolidationWorksheet, OrdinaryPosting,     True)
            , (PP.ConsolidationWorksheet, ClosingOnly,         False)
            , (PP.ConsolidationWorksheet, ConsolidationOnly,   True)
            , (PP.ConsolidationWorksheet, EngineGeneratedOnly, False)
            , (PP.ConsolidationWorksheet, NotPostable,         False)
            , (PP.EngineComputation,      OrdinaryPosting,     True)
            , (PP.EngineComputation,      ClosingOnly,         False)
            , (PP.EngineComputation,      ConsolidationOnly,   False)
            , (PP.EngineComputation,      EngineGeneratedOnly, True)
            , (PP.EngineComputation,      NotPostable,         False)
            ]
    assertEqual "posting policy: truth table enumerates every context/capability pair"
        [ (context, capability)
        | context <- contexts
        , capability <- capabilities
        ]
        [ (context, capability) | (context, capability, _) <- truthTable ]
    assertEqual "posting policy: 4 x 5 truth table of postingAllowedIn"
        [ (context, capability, expected)
        | (context, capability, expected) <- truthTable
        ]
        [ (context, capability, PP.postingAllowedIn context capability)
        | (context, capability, _) <- truthTable
        ]
    assertEqual "posting policy: wildcard title is NotPostable"
        NotPostable (PP.postingCapabilityFor AccountTitle)
    assertEqual "posting policy: concrete titles report registry capability"
        [ Registry.asemPostingCapability <$> Registry.accountSemantics title
        | title <- Registry.concreteAccountTitles
        ]
        [ Just (PP.postingCapabilityFor title)
        | title <- Registry.concreteAccountTitles
        ]
    assertEqual "posting gate: all concrete titles follow the closed matrix"
        [ (context, title, PP.postingAllowedIn context capability)
        | context <- contexts
        , title <- Registry.concreteAccountTitles
        , Just semantics <- [Registry.accountSemantics title]
        , let capability = Registry.asemPostingCapability semantics
        ]
        [ (context, title, accepted context title)
        | context <- contexts
        , title <- Registry.concreteAccountTitles
        ]
    assertEqual "posting gate: derived profit coordinates stay engine-only"
        (replicate 4 (Just EngineGeneratedOnly))
        [ Registry.asemPostingCapability <$> Registry.accountSemantics title
        | title <- [GrossProfit, OrdinaryProfit, NetIncome, NetLoss]
        ]
    assertEqual "posting gate: consolidation-only set is closed"
        [ EquityInEarningsOfInvestee
        , CumulativeTranslationAdjustment
        , NonControllingInterests
        , NetIncomeAttributableToNCI
        , NetLossAttributableToNCI
        ]
        [ title
        | title <- Registry.concreteAccountTitles
        , Just semantics <- [Registry.accountSemantics title]
        , Registry.asemPostingCapability semantics == ConsolidationOnly
        ]

    assertEqual "posting gate: ordinary wrapper rejects engine-generated result"
        (Left (ECC.PostingNotAllowed 0 NetIncome EngineGeneratedOnly
            PP.OrdinaryJournal NE.:| []))
        (checkedEntryM
            [ (Debit, NetIncome, 10)
            , (Credit, RetainedEarnings, 10)
            ])

    assertEqual "posting gate: closing admits IncomeSummary"
        True
        (case ECC.checkedEntryIn PP.ClosingProcess
            [ (Debit, Sales, 10 :: MoneyDecimal)
            , (Credit, IncomeSummary, 10)
            ] of
            Right _ -> True
            Left _  -> False)
    assertEqual "posting gate: closing rejects engine-generated result"
        True
        (case ECC.checkedEntryIn PP.ClosingProcess
            [ (Debit, NetIncome, 10 :: MoneyDecimal)
            , (Credit, RetainedEarnings, 10)
            ] of
            Left (ECC.PostingNotAllowed 0 NetIncome EngineGeneratedOnly
                    PP.ClosingProcess NE.:| []) -> True
            _ -> False)

    assertEqual "posting gate: consolidation admits NCI attribution"
        True
        (case ECC.checkedEntryIn PP.ConsolidationWorksheet
            [ (Debit, NetIncomeAttributableToNCI, 10 :: MoneyDecimal)
            , (Credit, NonControllingInterests, 10)
            ] of
            Right _ -> True
            Left _  -> False)
    assertEqual "posting gate: ordinary journal rejects NCI equity"
        True
        (case ECC.checkedEntry
            [ (Debit, Cash, 10 :: MoneyDecimal)
            , (Credit, NonControllingInterests, 10)
            ] of
            Left (ECC.PostingNotAllowed 1 NonControllingInterests
                    ConsolidationOnly PP.OrdinaryJournal NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: engine admits period result"
        True
        (case ECC.checkedEntryIn PP.EngineComputation
            [ (Debit, NetIncome, 10 :: MoneyDecimal)
            , (Credit, RetainedEarnings, 10)
            ] of
            Right _ -> True
            Left _  -> False)

    assertEqual "posting gate: text path uses ordinary context"
        True
        (case ECC.checkedEntryText
            [ (T.pack "debit", T.pack "NetIncome", 10 :: MoneyDecimal)
            , (T.pack "credit", T.pack "RetainedEarnings", 10)
            ] of
            Left (ECC.PostingNotAllowed 0 NetIncome EngineGeneratedOnly
                    PP.OrdinaryJournal NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: unknown account does not create false imbalance"
        True
        (case ECC.checkedEntryText
            [ (T.pack "debit", T.pack "UnknownAccount_X", 10 :: MoneyDecimal)
            , (T.pack "credit", T.pack "Cash", 10)
            ] of
            Left (ECC.EntryParse 0 _ NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: consolidation text path admits NCI loss"
        True
        (case ECC.checkedEntryTextIn PP.ConsolidationWorksheet
            [ (T.pack "debit", T.pack "NonControllingInterests", 10 :: MoneyDecimal)
            , (T.pack "credit", T.pack "NetLossAttributableToNCI", 10)
            ] of
            Right _ -> True
            Left _  -> False)
    assertEqual "posting gate: journal error retains txid"
        True
        (case checkedJournalM
            [ (7,
                [ (Debit, IncomeSummary, 10)
                , (Credit, RetainedEarnings, 10)
                ])
            ] of
            Left (ECC.EntryErrors 7
                    (ECC.PostingNotAllowed 0 IncomeSummary ClosingOnly
                        PP.OrdinaryJournal NE.:| []) NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: certification rejects known disallowed title"
        True
        (case ECC.certifyJournalText
            [ (9 :: Int,
                [ (T.pack "debit", T.pack "NetIncome", 10 :: MoneyDecimal)
                , (T.pack "credit", T.pack "RetainedEarnings", 10)
                ])
            ] of
            ECC.Rejected
                (ECC.EntryErrors 9
                    (ECC.PostingNotAllowed 0 NetIncome EngineGeneratedOnly
                        PP.OrdinaryJournal NE.:| []) NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: disallowed known title outranks unresolved title"
        True
        (case ECC.certifyJournalText
            [ (11 :: Int,
                [ (T.pack "debit", T.pack "NetIncome", 10 :: MoneyDecimal)
                , (T.pack "credit", T.pack "UnknownAccount_X", 10)
                ])
            ] of
            ECC.Rejected
                (ECC.EntryErrors 11
                    (ECC.PostingNotAllowed 0 NetIncome EngineGeneratedOnly
                        PP.OrdinaryJournal NE.:| []) NE.:| []) -> True
            _ -> False)
    assertEqual "posting gate: certification honors closing context"
        True
        (case ECC.certifyJournalTextIn PP.ClosingProcess
            [ (10 :: Int,
                [ (T.pack "debit", T.pack "Sales", 10 :: MoneyDecimal)
                , (T.pack "credit", T.pack "IncomeSummary", 10)
                ])
            ] of
            ECC.FullyResolved _ -> True
            _                   -> False)
    assertEqual "posting gate: certification honors engine context"
        True
        (case ECC.certifyJournalTextIn PP.EngineComputation
            [ (12 :: Int,
                [ (T.pack "debit", T.pack "NetLoss", 10 :: MoneyDecimal)
                , (T.pack "credit", T.pack "RetainedEarnings", 10)
                ])
            ] of
            ECC.FullyResolved _ -> True
            _                   -> False)
  where
    accepted context title =
        case ECC.checkedEntryIn context
            [ (Debit, title, 1 :: MoneyDecimal)
            , (Credit, Cash, 1)
            ] of
            Right _ -> True
            Left _  -> False

checkedConvertProperties :: IO ()
checkedConvertProperties = do
    testPostingCapabilityGate

    quickProp "convert-checked: certify known accounts matches checkedJournal" $
        prop_certifyKnownAccountsMatchesCheckedJournal

    quickProp "convert-checked: unresolved vocabulary preserves balance" $
        prop_certifyUnknownAccountPreservesBalance

    quickProp "convert-checked: imbalance precedes unresolved vocabulary" $
        prop_certifyImbalancePrecedesUnknownAccount

    quickProp "convert-checked: certify duplicate txid always rejected" $
        prop_certifyDuplicateTxIdAlwaysRejected

    quickProp "convert-checked: balanced unresolved totals match input" $
        prop_certifyBalancedUnresolvedTotals

    quickProp "convert-checked: checkedEntry accepts iff checked predicate" $
        forAll genCheckedEntryRows $ \rows ->
            let expected = checkedEntryAcceptsSpec rows
                actual = case checkedEntryM rows of
                    Right _ -> True
                    Left _  -> False
            in actual == expected

    quickProp "convert-checked: checkedEntry equals journalFromSides on accept" $
        forAll genCheckedEntryRows $ \rows ->
            case checkedEntryM rows of
                Right alg -> alg == (EC.journalFromSides rows :: CheckedAlgM)
                Left _    -> True

    quickProp "convert-checked: accepted entries form exact-balanced submonoid" $
        forAll genAcceptedEntryRows $ \rows1 ->
        forAll genAcceptedEntryRows $ \rows2 ->
            case (checkedEntryM rows1, checkedEntryM rows2) of
                (Right alg1, Right alg2) -> exactBalancedForTest (alg1 .+ alg2)
                _                        -> False

    quickProp "convert-checked: checkedJournal duplicate txid only DuplicateTxId" $
        forAll genAcceptedEntryRows $ \rows1 ->
        forAll genAcceptedEntryRows $ \rows2 ->
            case checkedJournalM [(1, rows1), (1, rows2)] of
                Left errs -> NE.toList errs == [ECC.DuplicateTxId 1]
                Right _   -> False

    quickProp "convert-checked: reconcileSources coverage and amount checks" $
        forAll genPositiveAmountMD $ \amount ->
            let entry amt = [(Debit, Cash, amt), (Credit, Sales, amt)]
                shifted = amount + 1
                journalResult = checkedJournalM [(1, entry amount)]
                unknownResult = checkedJournalM [(1, entry amount), (2, entry 5)]
            in case (journalResult, unknownResult) of
                (Right journal, Right journalWithUnknown) ->
                    ECC.reconcileSources [(1, amount)] journal == []
                    && ECC.reconcileSources [(1, amount), (2, 5)] journal
                        == [ECC.MissingSource 2]
                    && ECC.reconcileSources [(1, amount)] journalWithUnknown
                        == [ECC.UnknownSource 2]
                    && ECC.reconcileSources [(1, shifted)] journal
                        == [ECC.AmountMismatch 1 shifted amount]
                _ -> False


-- | Check CSV quoting and statement-writer wiring using the original input and output rows.
testCsvWriteCases :: IO ()
testCsvWriteCases = do
    let cases =
            [ let
                  input = [ [T.pack "Name", T.pack "Value"]
                          , [T.pack "Alice", T.pack "100"]
                          , [T.pack "Bob", T.pack "200"] ]
              in
                  ( \path -> EW.writeCSV path input
                  , Just ("CSV writeCSV line count", 3)
                  , [ ("CSV writeCSV header", "\"Name\",\"Value\"", 0)
                    , ("CSV writeCSV row 1", "\"Alice\",\"100\"", 1)
                    , ("CSV writeCSV row 2", "\"Bob\",\"200\"", 2)
                    ]
                  )
            , let
                  input = [[T.pack "say \"hello\"", T.pack "a,b"]]
              in
                  ( \path -> EW.writeCSV path input
                  , Nothing
                  , [ ("CSV writeCSV escapes quotes", "\"say \"\"hello\"\"\",\"a,b\"", 0)
                    ]
                  )
            , let
                  input = [[T.pack "", T.pack "x"]]
              in
                  ( \path -> EW.writeCSV path input
                  , Nothing
                  , [ ("CSV writeCSV empty cell", "\"\",\"x\"", 0)
                    ]
                  )
            , let
                  alg = (100 .@ Not :< Cash)
                      .+ (60  .@ Not :< LoansPayable)
                      .+ (40  .@ Not :< CapitalStock)
                      :: EA.Alg Double (HatBase AccountTitles)
              in
                  ( \path -> EW.writeCompoundTrialBalance path alg
                  , Just ("writeCompoundTrialBalance pinned: line count", 5)
                  , [ ("writeCompoundTrialBalance pinned: header", "\"Debit Balance\",\"Debit Total\",\"Account Title\",\"Credit Total\",\"Credit Balance\"", 0)
                    , ("writeCompoundTrialBalance pinned: Cash (debit-heavy -> Debit Balance col)", "\"100.0\",\"100.0\",\"Cash\",\"0.0\",\"\"", 1)
                    , ("writeCompoundTrialBalance pinned: CapitalStock (credit-heavy -> Credit Balance col)", "\"\",\"0.0\",\"CapitalStock\",\"40.0\",\"40.0\"", 2)
                    , ("writeCompoundTrialBalance pinned: LoansPayable (credit-heavy -> Credit Balance col)", "\"\",\"0.0\",\"LoansPayable\",\"60.0\",\"60.0\"", 3)
                    , ("writeCompoundTrialBalance pinned: totals", "\"100.0\",\"100.0\",\"Total\",\"100.0\",\"100.0\"", 4)
                    ]
                  )
            , let
                  jrn = ((100 .@ Not :< Cash) .| "sale")
                     .+ ((40  .@ Hat :< Cash) .| "pay")
                      :: Journal String Double (HatBase AccountTitles)
              in
                  ( \path -> EW.writeAccountOfJournal [Cash] path jrn
                  , Just ("writeAccountOfJournal pinned: line count", 4)
                  , [ ("writeAccountOfJournal pinned: title header", "\"Cash\",\"\",\"\"", 0)
                    , ("writeAccountOfJournal pinned: sub header", "\"Note\",\"Debit\",\"Credit\"", 1)
                    , ("writeAccountOfJournal pinned: note order (\"pay\" < \"sale\")", "\"\"\"pay\"\"\",\"\",\"40.0\"", 2)
                    , ("writeAccountOfJournal pinned: sale posting", "\"\"\"sale\"\"\",\"100.0\",\"\"", 3)
                    ]
                  )
            ]
    forM_ cases $ \(writeRows, expectedCount, expectedRows) ->
        withTestTemporaryFile $ \path -> do
            writeRows path
            observed <- lines <$> readFileStrict path
            case expectedCount of
                Just (label, count) -> assertEqual label count (length observed)
                Nothing -> pure ()
            forM_ expectedRows $ \(label, expected, index) ->
                case drop index observed of
                    actual : _ -> assertEqual label expected actual
                    [] -> do
                        putStrLn ("[FAIL] " ++ label ++ ": missing output row")
                        exitFailure

-- | Check the arithmetic boundary before account resolution or row rounding.
testAccumulatorAcceptance :: IO ()
testAccumulatorAcceptance = do
    let large = 9007199254740992 :: Double
        accepted = [(Debit, Cash, large), (Debit, Cash, 1),
                    (Debit, Cash, 1), (Credit, Sales, large + 2)]
        rejected = [(Debit, Cash, large), (Debit, Cash, 1), (Credit, Sales, large)]
        isRight (Right _) = True
        isRight _ = False
        textRows rows = [(T.pack (if side == Debit then "debit" else "credit"),
                          T.pack (show title), value) | (side, title, value) <- rows]
        unresolved rows = [(side, T.pack "UnknownAccumulatorAccount", value)
                         | (side, _, value) <- textRows rows]
    forM_ [(accepted, True), (rejected, False)] $ \(rows, expected) -> do
        assertEqual "checked entry compares exact postings in both directions"
            expected (isRight (ECC.checkedEntry rows))
        assertEqual "checked text compares exact postings in both directions"
            expected (isRight (ECC.checkedEntryText (textRows rows)))
        assertEqual "unresolved text compares all exact amounts"
            expected (case ECC.certifyJournalText [("entry", unresolved rows)] of
                ECC.BalancedUnresolved{} -> True
                _ -> False)
        assertEqual "resolved journal certification compares exact postings"
            expected (case ECC.certifyJournalText [("entry", textRows rows)] of
                ECC.FullyResolved{} -> True
                _ -> False)

-- | Run this domain in its original relative test order.
runTests :: IO ()
runTests = do
    testAccumulatorAcceptance
    testCsvWriteCases
    testCsvTranspose
    quickProp "journalRows: input coverage and stable order (MoneyDecimal, Double)" $
        forAll genJournalBases $ \bases -> conjoin
            [ checkJournalBases bases
            , counterexample "MoneyDecimal" $
                checkJournalRows (fromIntegral :: Int -> MoneyDecimal) bases
            , counterexample "Double" (checkJournalRows (fromIntegral :: Int -> Double) bases)
            ]
    testWriteJournalDateError
    testWriteJournalPinned
    testConvertCsvRoundTrip
    checkedConvertProperties
