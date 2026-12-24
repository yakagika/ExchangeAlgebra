{-# LANGUAGE OverloadedStrings #-}

-- | Check the additional grade 1 accounts and their compatibility with the JCCI chart.
module Accounting.JcciGrade1Spec (runTests) where

import Control.Monad (forM_)
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.Hashable (hashWithSalt)
import Data.List (isPrefixOf, sort)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word16)
import ExchangeAlgebra.Accounting.Account
    ( AccountDivision(Revenue)
    , AccountSemantics(..)
    , AccountSpec(..)
    , AccountTitles(..)
    , AccountVocabulary(..)
    , DivisionSemantics(StatementDivision)
    , HomeSideSemantics(FixedHomeSide)
    , PostingCapability(ConsolidationOnly)
    , ProcessingContext(..)
    , Side(..)
    )
import qualified ExchangeAlgebra.Accounting.Account.Jcci as J
import qualified ExchangeAlgebra.Accounting.Account.JcciGrade1 as G
import qualified ExchangeAlgebra.Accounting.Audit as Audit
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (whichSide)
import ExchangeAlgebra.Accounting.Statements.Metric (PeriodResult(PeriodProfit), periodResultOfAlg)
import ExchangeAlgebra.Accounting.TrialBalance (AccountBalance(..), accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase(..))
import ExchangeAlgebra.Algebra.Core (Alg, mapBasePart, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import ExchangeAlgebra.IO.Input
    ( EntryErrorOf(PostingNotAllowed)
    , checkedEntryTextBy
    , resolveWith
    , vocabularyNames
    )
import Support (assertEqual, exactBalancedForTest, readFileStrict)
import Text.Read (readMaybe)

-- | A ledger with exact decimal amounts and the additional vocabulary.
type Ledger = Alg MoneyDecimal (HatBase G.JcciGrade1Titles)

-- | Independent expectations read from the account fixture.
data FixtureRow = FixtureRow
    { fixtureConstructor :: String
    , fixtureCode        :: Word16
    , fixtureColumns     :: [String]
    , fixtureNameEn      :: Text
    , fixtureLabelJa     :: Text
    , fixtureDescription :: Text
    }

-- | Exercise the declared accounts, wire format, and bookkeeping procedures.
runTests :: IO ()
runTests = do
    contents <- readFileStrict "test/fixtures/jcci-grade1-titles.tsv"
    rows <- traverse parseFixtureRow (drop 1 (lines contents))
    assertEqual "JCCI grade 1 fixture has 47 titles" 47 (length rows)
    titles <- traverse (either fail pure . decodeTitle . fixtureBytes) rows
    testDeclarations rows titles
    testMetadata rows titles
    testSharedTitles titles
    testBinaryAndHash rows titles
    testSharedLedger
    testIndustrialClosing
    testNamesAndAdmission rows titles
    testSalesDiscount
    testDeferredCostVariance
    testDeficitClosing

-- | Read the 14 metadata columns and the two-byte code, skipping source references.
parseFixtureRow :: String -> IO FixtureRow
parseFixtureRow line = case map Text.unpack (Text.splitOn "\t" (Text.pack line)) of
    [ constructor, "new", division, closing, contra, maturity, nameEn, nameJa, labelJa
        , description, aliases, roles, capability, classification, homeSide, eligibility
        , _, _, _, _, code
        ] -> case (readMaybe nameEn, readMaybe nameJa, readMaybe labelJa,
                   readMaybe description, readMaybe aliases, readMaybe code) of
            (Just english, Just japanese, Just label, Just detail, Just names, Just wireCode) ->
                pure FixtureRow
                    { fixtureConstructor = constructor
                    , fixtureCode        = wireCode
                    , fixtureColumns     =
                        [ division, closing, contra, maturity, show english, show (japanese :: Text)
                        , show label, show (names :: [Text]), roles, capability, classification
                        , homeSide, eligibility
                        ]
                    , fixtureNameEn      = english
                    , fixtureLabelJa     = label
                    , fixtureDescription = detail
                    }
            _ -> fail ("Invalid JCCI grade 1 fixture fields for " ++ constructor)
    _ -> fail ("Malformed JCCI grade 1 fixture row: " ++ line)

-- | Encode the fixture number independently of the chart's Binary instance.
fixtureBytes :: FixtureRow -> BL.ByteString
fixtureBytes row = BL.pack [fromIntegral (code `div` 256), fromIntegral (code `mod` 256)]
  where
    code = fixtureCode row

-- | Accept a decoded title only if the decoder consumes the entire input.
decodeTitle :: BL.ByteString -> Either String G.JcciGrade1Titles
decodeTitle bytes = case Binary.decodeOrFail bytes of
    Left (_, _, message)   -> Left message
    Right (rest, _, title)
        | BL.null rest     -> Right title
        | otherwise        -> Left "JCCI grade 1 decoder left unread bytes"

-- | Enumerate every concrete JCCI title from the full chart.
sharedTitles :: [J.JcciTitles]
sharedTitles = mapMaybe J.narrow [title | title <- [minBound .. maxBound], title /= AccountTitle]

-- | Compare constructor order and all shared pattern declarations with their sources.
testDeclarations :: [FixtureRow] -> [G.JcciGrade1Titles] -> IO ()
testDeclarations rows titles = do
    source <- lines <$> readFileStrict "src/ExchangeAlgebra/Accounting/Account/JcciGrade1.hs"
    let expectedNew = map fixtureConstructor rows
        expectedShared = map (show . J.widen) sharedTitles
        expectedExports = "AnyJcciGrade1" : expectedShared
        expectedDefinitions = ("AnyJcciGrade1", ["Shared", "J.AnyJcci"])
            : [(name, ["Shared", "J." ++ name]) | name <- expectedShared]
        constructors = takeWhile (not . isPrefixOf "    deriving")
            (dropWhile (not . isPrefixOf "data JcciGrade1Titles") source)
        newNames = [name | "|" : name : _ <- map words constructors]
        exports = [name | [",", "pattern", name] <- map words source]
        definitions = [(name, rhs) | "pattern" : name : "=" : rhs <- map words source]
        signature = takeWhile (not . elem "::" . words)
            (dropWhile (not . isPrefixOf "pattern Cash") source)
        signatureNames = [name | [_, name] <- map words signature]
        pragma = takeWhile (not . isPrefixOf "    #-}")
            (dropWhile (not . isPrefixOf "{-# COMPLETE") source)
        pragmaText = Text.replace "," " " (Text.pack (unwords pragma))
        pragmaTokens = map Text.unpack (Text.words pragmaText)
        completeNames = takeWhile (/= "::") (drop 2 pragmaTokens)
    assertEqual "JCCI grade 1 has 47 additional constructors" 47 (length newNames)
    assertEqual "JCCI grade 1 constructor declaration order" expectedNew newNames
    assertEqual "JCCI grade 1 Ord and Show follow the fixture order"
        expectedNew (map show (sort titles))
    assertEqual "JCCI grade 1 shared pattern exports" expectedExports exports
    assertEqual "JCCI grade 1 shared pattern definitions and wiring" expectedDefinitions definitions
    assertEqual "JCCI grade 1 shared pattern signature" expectedShared signatureNames
    assertEqual "JCCI grade 1 COMPLETE members"
        (sort (expectedExports ++ expectedNew)) (sort completeNames)

-- | Compare all specification and semantics fields with the independent fixture.
testMetadata :: [FixtureRow] -> [G.JcciGrade1Titles] -> IO ()
testMetadata rows titles = forM_ (zip rows titles) $ \(row, title) -> do
    let label = "JCCI grade 1 metadata for " ++ fixtureConstructor row
    case (vocabSpec title, vocabSemantics title) of
        (Just spec, Just semantics) -> do
            assertEqual label (fixtureColumns row)
                [ show (asDivision spec), show (asClosing spec), show (asIsContra spec)
                , show (asFixedCurrent spec), show (asNameEn spec), show (asNameJa spec)
                , show (asLabelJa spec), show (asAliases spec), show (asemRoles semantics)
                , show (asemPostingCapability semantics), show (asemDivisionSemantics semantics)
                , show (asemHomeSideSemantics semantics), show (asemReportingEligibility semantics)
                ]
            checkDescription row title (asDescription spec)
        _ -> fail (label ++ " is missing")

-- | Check full descriptions, allowing an explanatory suffix for seven titles.
checkDescription :: FixtureRow -> G.JcciGrade1Titles -> Text -> IO ()
checkDescription row title actual
    | title `elem` explained =
        assertEqual (label ++ " has fixture prefix and added guidance") True
            (expected `Text.isPrefixOf` actual && Text.length actual > Text.length expected)
    | otherwise = assertEqual label expected actual
  where
    label = "JCCI grade 1 description for " ++ fixtureConstructor row
    expected = fixtureDescription row
    explained =
        [ G.LeaseReceivables, G.NetInvestmentInLeases, G.AssetRetirementObligations
        , G.BondsPayable, G.LeaseLiabilities, G.DeferredCostVariance, G.SalesDiscounts
        ]

-- | Check the embedding, metadata, and posting directions for both charts.
testSharedTitles :: [G.JcciGrade1Titles] -> IO ()
testSharedTitles titles = do
    let originals = sharedTitles ++ [J.AnyJcci]
        embedded = map G.fromJcci originals
    assertEqual "JCCI grade 1 shares 230 concrete titles" 230 (length sharedTitles)
    assertEqual "JCCI grade 1 embedding round trip including wildcard"
        (map Just originals) (map G.toJcci embedded)
    assertEqual "JCCI grade 1 additional titles do not narrow to JCCI"
        (replicate 47 Nothing) (map G.toJcci titles)
    assertEqual "JCCI grade 1 shared specifications"
        (map vocabSpec originals) (map vocabSpec embedded)
    assertEqual "JCCI grade 1 shared semantics"
        (map vocabSemantics originals) (map vocabSemantics embedded)
    assertEqual "JCCI grade 1 shared Show" (map show originals) (map show embedded)
    let homeSides = [(title, side) | title <- embedded ++ titles
                    , Just semantics <- [vocabSemantics title]
                    , FixedHomeSide side <- [asemHomeSideSemantics semantics]]
    assertEqual "JCCI grade 1 Not sides match fixed home sides"
        (map snd homeSides) [whichSide (Not :< title) | (title, _) <- homeSides]
    assertEqual "JCCI grade 1 Hat sides oppose fixed home sides"
        (map (opposite . snd) homeSides) [whichSide (Hat :< title) | (title, _) <- homeSides]
  where
    opposite :: Side -> Side
    opposite Debit  = Credit
    opposite Credit = Debit
    opposite Side   = Side

-- | Pin wire bytes and hashes and check the decoder on complete and malformed input.
testBinaryAndHash :: [FixtureRow] -> [G.JcciGrade1Titles] -> IO ()
testBinaryAndHash rows titles = do
    let originals = sharedTitles ++ [J.AnyJcci]
        embedded = map G.fromJcci originals
        literals =
            [ (G.Cash, [0x80, 0x00])
            , (G.AnyJcciGrade1, [0xFF, 0xFF])
            , (G.RepurchaseRights, [0xC0, 0x01])
            , (G.AccumulatedDepreciationOfRightOfUseAssets, [0xC0, 0x2F])
            ]
        invalid =
            [[], [0x80], [0xC0], [0xFF], [0xC0, 0x30], [0x80, 0x13], [0x80, 0x23]]
    assertEqual "JCCI grade 1 literal wire codes"
        (map (BL.pack . snd) literals) (map (Binary.encode . fst) literals)
    assertEqual "JCCI grade 1 shared wire codes"
        (map Binary.encode originals) (map Binary.encode embedded)
    assertEqual "JCCI grade 1 additional wire codes"
        (map fixtureBytes rows) (map Binary.encode titles)
    assertEqual "JCCI grade 1 wire round trips"
        (map Right (embedded ++ titles)) (map (decodeTitle . Binary.encode) (embedded ++ titles))
    assertEqual "JCCI grade 1 rejects truncated, unknown and macroeconomic codes"
        (replicate (length invalid) True) (map (isLeft . decodeTitle . BL.pack) invalid)
    forM_ [0, 42] $ \salt -> do
        assertEqual "JCCI grade 1 shared salted hashes"
            (map (hashWithSalt salt) originals) (map (hashWithSalt salt) embedded)
        assertEqual "JCCI grade 1 additional hashes use fixture codes"
            (map (hashWithSalt salt . (fromIntegral :: Word16 -> Int) . fixtureCode) rows)
            (map (hashWithSalt salt) titles)

-- | Run trial balance, closing, and all four balance audits on the same shared entries.
testSharedLedger :: IO ()
testSharedLedger = do
    let ledger :: Alg MoneyDecimal (HatBase J.JcciTitles)
        ledger = 100 .@ Not :< J.Cash
              .+ 100 .@ Not :< J.Sales
              .+ 120 .@ Hat :< J.Cash
              .+ 120 .@ Not :< J.SuspensePayments
        embedded = mapBasePart G.fromJcci ledger
    assertEqual "JCCI grade 1 shared ledger balances"
        (Map.mapKeys G.fromJcci (accountBalances ledger)) (accountBalances embedded)
    entries <- either (fail . show) pure (closingEntries ledger)
    embeddedEntries <- either (fail . show) pure (closingEntries embedded)
    assertEqual "JCCI grade 1 shared ledger closing entries"
        (mapBasePart G.fromJcci entries) embeddedEntries
    -- The audit results have different title types. Shared titles have identical Show output.
    assertEqual "JCCI grade 1 shared ledger impossible-balance audit"
        (show (Audit.impossibleBalances ledger)) (show (Audit.impossibleBalances embedded))
    assertEqual "JCCI grade 1 shared ledger abnormal-balance audit"
        (show (Audit.abnormalBalances ledger)) (show (Audit.abnormalBalances embedded))
    assertEqual "JCCI grade 1 shared ledger temporary-account audit"
        (show (Audit.temporaryAccountBalances ledger))
        (show (Audit.temporaryAccountBalances embedded))
    assertEqual "JCCI grade 1 shared ledger closing-residual audit"
        (show (Audit.closingResiduals ledger)) (show (Audit.closingResiduals embedded))

-- | Industrial control balances require a settlement outside automatic closing.
testIndustrialClosing :: IO ()
testIndustrialClosing = forM_ controlTitles $ \title -> do
    let ledger :: Ledger
        ledger = 20 .@ Not :< title .+ 20 .@ Hat :< G.Cash
        settled = ledger .+ 20 .@ Hat :< title .+ 20 .@ Not :< G.WorkInProcess
        finding = Audit.AccountingFinding (Audit.ClosingResidual title (DebitBalance 20))
    entries <- either (fail . show) pure (closingEntries ledger)
    assertEqual (show title ++ " is left out of automatic closing") mempty entries
    assertEqual (show title ++ " is an error when left unsettled")
        (Audit.Error (finding :| []))
        (Audit.closingResiduals ledger)
    assertEqual (show title ++ " has no residual after settlement")
        Audit.NoProblem (Audit.closingResiduals settled)
  where
    controlTitles = [G.ManufacturingOverhead, G.MaterialsAcquisitionOverhead, G.CostVariance]

-- | Resolve each fixture name in the full chart and exercise the checked input boundary.
testNamesAndAdmission :: [FixtureRow] -> [G.JcciGrade1Titles] -> IO ()
testNamesAndAdmission rows titles = do
    let resolve = resolveWith (vocabularyNames (map G.fromJcci sharedTitles ++ titles))
    forM_ (zip rows titles) $ \(row, title) -> do
        assertEqual ("JCCI grade 1 English name for " ++ fixtureConstructor row)
            (Right title) (resolve (fixtureNameEn row))
        assertEqual ("JCCI grade 1 Japanese label for " ++ fixtureConstructor row)
            (Right title) (resolve (fixtureLabelJa row))
    forM_ consolidationTitles $ \(title, label) -> do
        let entry = [("debit", "Cash", 12 :: MoneyDecimal), ("credit", label, 12)]
            worksheet = checkedEntryTextBy resolve ConsolidationWorksheet entry
        assertEqual (show title ++ " is refused in an ordinary journal")
            (Left (PostingNotAllowed 1 title ConsolidationOnly OrdinaryJournal :| []))
            (checkedEntryTextBy resolve OrdinaryJournal entry)
        assertEqual (show title ++ " is allowed in a consolidation worksheet")
            (Right (CreditBalance 12))
            (balanceFor title . accountBalances <$> worksheet)
  where
    consolidationTitles :: [(G.JcciGrade1Titles, Text)]
    consolidationTitles =
        [ (G.GainOnStepAcquisition, "段階取得に係る差益")
        , (G.LossOnStepAcquisition, "段階取得に係る差損")
        , (G.EquityInLossesOfInvestee, "持分法による投資損失")
        , (G.AccumulatedRemeasurementsOfDefinedBenefitPlans, "退職給付に係る調整累計額")
        ]

-- | A debit in the contra-revenue account reduces the period profit and closes out.
testSalesDiscount :: IO ()
testSalesDiscount = do
    let ledger :: Ledger
        ledger = 100 .@ Not :< G.Cash
              .+ 100 .@ Not :< G.Sales
              .+   2 .@ Not :< G.SalesDiscounts
              .+   2 .@ Hat :< G.Cash
    assertEqual "JCCI grade 1 sales discounts belong to revenue"
        (Just (StatementDivision Revenue))
        (asemDivisionSemantics <$> vocabSemantics G.SalesDiscounts)
    assertEqual "JCCI grade 1 sales discounts reduce the period result"
        (Right (PeriodProfit 98)) (periodResultOfAlg ledger)
    entries <- either (fail . show) pure (closingEntries ledger)
    let closed = ledger .+ entries
        balances = accountBalances closed
    assertEqual "JCCI grade 1 profit closing balances" True (exactBalancedForTest entries)
    assertEqual "JCCI grade 1 sales discounts close"
        NoBalance (balanceFor G.SalesDiscounts balances)
    assertEqual "JCCI grade 1 sales close" NoBalance (balanceFor G.Sales balances)
    assertEqual "JCCI grade 1 profit increases retained earnings"
        (CreditBalance 98) (balanceFor G.RetainedEarnings balances)
    repeated <- either (fail . show) pure (closingEntries closed)
    assertEqual "JCCI grade 1 profit closing is idempotent" mempty repeated

-- | Debit and credit balances in deferred cost variance both survive closing.
testDeferredCostVariance :: IO ()
testDeferredCostVariance = forM_ cases $ \(direction, offset, expected) -> do
    let ledger :: Ledger
        ledger = 25 .@ direction :< G.DeferredCostVariance
              .+ offset
        label = "JCCI grade 1 deferred cost variance with " ++ show expected
    assertEqual (label ++ " has no abnormal balance")
        Audit.NoProblem (Audit.abnormalBalances ledger)
    entries <- either (fail . show) pure (closingEntries ledger)
    assertEqual (label ++ " survives closing") expected
        (balanceFor G.DeferredCostVariance (accountBalances (ledger .+ entries)))
  where
    cases :: [(Hat, Ledger, AccountBalance MoneyDecimal)]
    cases =
        [ (Not, 25 .@ Not :< G.AccountsPayable, DebitBalance 25)
        , (Hat, 25 .@ Not :< G.Cash, CreditBalance 25)
        ]

-- | Expenses in excess of revenue close into a debit in retained earnings.
testDeficitClosing :: IO ()
testDeficitClosing = do
    let ledger :: Ledger
        ledger = 10 .@ Not :< G.Cash
              .+ 10 .@ Not :< G.Sales
              .+ 18 .@ Not :< G.ImpairmentLoss
              .+ 18 .@ Not :< G.AccumulatedImpairmentLoss
    entries <- either (fail . show) pure (closingEntries ledger)
    let closed = ledger .+ entries
        balances = accountBalances closed
    assertEqual "JCCI grade 1 deficit closing balances" True (exactBalancedForTest entries)
    assertEqual "JCCI grade 1 deficit clears income and expense balances"
        [NoBalance, NoBalance] (map (`balanceFor` balances) [G.Sales, G.ImpairmentLoss])
    assertEqual "JCCI grade 1 deficit reduces retained earnings"
        (DebitBalance 8) (balanceFor G.RetainedEarnings balances)
    repeated <- either (fail . show) pure (closingEntries closed)
    assertEqual "JCCI grade 1 deficit closing is idempotent" mempty repeated
