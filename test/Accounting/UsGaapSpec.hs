{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wall -Werror=incomplete-patterns #-}

-- | Check US GAAP account metadata, wire codes, closing, and trial-balance audits.
module Accounting.UsGaapSpec (runTests) where

import Control.Exception (ErrorCall, evaluate, try)
import Control.Monad (forM_)
import qualified Data.Binary as Binary
import qualified Data.ByteString.Lazy as BL
import Data.Either (isLeft)
import Data.List.NonEmpty (NonEmpty(..))
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Text (Text)
import qualified Data.Text as Text
import Data.Word (Word16)
import ExchangeAlgebra.Accounting.Account
    ( AccountDivision(..)
    , AccountRole(ReciprocalAccount, ContraAccount)
    , AccountSemantics(..)
    , AccountSpec(..)
    , AccountVocabulary(..)
    , HomeSideSemantics(..)
    , Side(..)
    )
import ExchangeAlgebra.Accounting.Account.UsGaap (UsGaapTitles(..))
import qualified ExchangeAlgebra.Accounting.Audit as Audit
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Transfer
    ( TransferShare(Relabel)
    , mkTransferTable
    , transferEntries
    , (.->)
    , (|%)
    )
import ExchangeAlgebra.Accounting.TrialBalance (AccountBalance(..), accountBalances)
import ExchangeAlgebra.Algebra.Base (Element(isWildcard, wildcard), Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (HatVal, MoneyDecimal)
import Support (assertEqual, exactBalancedForTest, readFileStrict)
import Text.Read (readMaybe)

-- | A ledger whose account coordinate belongs to the US GAAP chart.
type Ledger v = Alg v (HatBase UsGaapTitles)

-- | Independent expectations in one row of the title fixture.
data FixtureRow = FixtureRow
    { fixtureCode        :: Word16
    , fixtureConstructor :: Text
    , fixtureDivision    :: Text
    , fixtureMaturity    :: Text
    , fixtureContra      :: Text
    , fixtureHomeSide    :: HomeSideSemantics
    , fixtureClosing     :: Text
    , fixtureNameEn      :: Text
    , fixtureNameJa      :: Text
    }

-- | Exercise all concrete titles, the wildcard, and the closing scenarios.
runTests :: IO ()
runTests = do
    contents <- readFileStrict "test/fixtures/us-gaap-titles.tsv"
    rows     <- traverse parseFixtureRow (drop 1 (Text.lines (Text.pack contents)))
    assertEqual "US GAAP fixture has 24 titles" 24 (length rows)
    titles <- traverse (either fail pure . decodeTitle . codeBytes . fixtureCode) rows
    assertEqual "US GAAP fixture covers 24 distinct concrete constructors"
        24 (Set.size (Set.fromList (filter (/= AnyUsGaap) titles)))
    forM_ (zip rows titles) (uncurry checkMetadata)
    testBinary rows titles
    testVocabularyLaws titles
    testTradingClosing
    testComprehensiveIncome
    testMissingAndMispostedTransfer
    testBalanceAudits
    testIncomeTaxBenefit

-- | Read the wire code and the fixture's normal-balance label.
parseFixtureRow :: Text -> IO FixtureRow
parseFixtureRow line = case Text.splitOn "\t" line of
    [code, constructor, division, maturity, contra, homeSide, closing, nameEn, nameJa] ->
        case (readMaybe (Text.unpack code), parseHomeSide homeSide) of
            (Just wireCode, Just normalSide) -> pure FixtureRow
                { fixtureCode        = wireCode
                , fixtureConstructor = constructor
                , fixtureDivision    = division
                , fixtureMaturity    = maturity
                , fixtureContra      = contra
                , fixtureHomeSide    = normalSide
                , fixtureClosing     = closing
                , fixtureNameEn      = nameEn
                , fixtureNameJa      = nameJa
                }
            _ -> malformed
    _ -> malformed
  where
    malformed :: IO FixtureRow
    malformed = fail ("Invalid US GAAP fixture row: " ++ Text.unpack line)

    parseHomeSide :: Text -> Maybe HomeSideSemantics
    parseHomeSide side = case side of
        "Debit"  -> Just (FixedHomeSide Debit)
        "Credit" -> Just (FixedHomeSide Credit)
        "Both"   -> Just ContextDependentHomeSide
        _        -> Nothing

-- | Name each constructor explicitly so an added constructor requires a fixture review.
constructorName :: UsGaapTitles -> Text
constructorName title = case title of
    AnyUsGaap                               -> "AnyUsGaap"
    Cash                                    -> "Cash"
    AccountsReceivable                      -> "AccountsReceivable"
    AllowanceForDoubtfulAccounts            -> "AllowanceForDoubtfulAccounts"
    Inventory                               -> "Inventory"
    PropertyPlantAndEquipment               -> "PropertyPlantAndEquipment"
    AccumulatedDepreciation                 -> "AccumulatedDepreciation"
    AvailableForSaleDebtSecurities          -> "AvailableForSaleDebtSecurities"
    ShortTermDebt                           -> "ShortTermDebt"
    LongTermDebt                            -> "LongTermDebt"
    AccountsPayable                         -> "AccountsPayable"
    CommonStock                             -> "CommonStock"
    AdditionalPaidInCapital                 -> "AdditionalPaidInCapital"
    RetainedEarnings                        -> "RetainedEarnings"
    TreasuryStock                           -> "TreasuryStock"
    AccumulatedOtherComprehensiveIncome     -> "AccumulatedOtherComprehensiveIncome"
    SalesRevenue                            -> "SalesRevenue"
    CostOfGoodsSold                         -> "CostOfGoodsSold"
    OperatingExpenses                       -> "OperatingExpenses"
    InterestIncome                          -> "InterestIncome"
    InterestExpense                         -> "InterestExpense"
    RealizedGainOrLossOnDebtSecurities      -> "RealizedGainOrLossOnDebtSecurities"
    IncomeTaxExpense                        -> "IncomeTaxExpense"
    UnrealizedGainOrLossOnDebtSecurities    -> "UnrealizedGainOrLossOnDebtSecurities"
    ReclassificationOfRealizedGainOrLoss    -> "ReclassificationOfRealizedGainOrLoss"

-- | Compare the specification and semantic classification with the fixture.
checkMetadata :: FixtureRow -> UsGaapTitles -> IO ()
checkMetadata row title = do
    assertEqual (label ++ " constructor") (fixtureConstructor row) (constructorName title)
    case (vocabSpec title, vocabSemantics title) of
        (Just spec, Just semantics) -> do
            let divisionKind :: Text
                divisionKind = case fixtureClosing row of
                    "NoClose" -> "BookkeepingControlClass "
                    _         -> "StatementDivision "
            assertEqual (label ++ " metadata")
                [ fixtureDivision row
                , fixtureMaturity row
                , fixtureContra row
                , fixtureClosing row
                , fixtureNameEn row
                , fixtureNameJa row
                , fixtureNameJa row
                , divisionKind <> fixtureDivision row
                , fixtureContra row
                ]
                [ Text.pack (show (asDivision spec))
                , Text.pack (show (asFixedCurrent spec))
                , Text.pack (show (asIsContra spec))
                , Text.pack (show (asClosing spec))
                , asNameEn spec
                , asNameJa spec
                , asLabelJa spec
                , Text.pack (show (asemDivisionSemantics semantics))
                , Text.pack (show (ContraAccount `elem` asemRoles semantics))
                ]
            assertEqual (label ++ " normal balance")
                (fixtureHomeSide row) (asemHomeSideSemantics semantics)
        _ -> fail (label ++ " is missing a specification or semantics")
  where
    label :: String
    label = "US GAAP " ++ Text.unpack (fixtureConstructor row)

-- | Encode the expected two-byte big-endian form independently of the account codec.
codeBytes :: Word16 -> BL.ByteString
codeBytes code = BL.pack [fromIntegral (code `div` 256), fromIntegral (code `mod` 256)]

-- | Accept a decoded title only if the decoder consumes both bytes.
decodeTitle :: BL.ByteString -> Either String UsGaapTitles
decodeTitle bytes = case Binary.decodeOrFail bytes of
    Left (_, _, message) -> Left message
    Right (rest, _, title)
        | BL.null rest   -> Right title
        | otherwise      -> Left "US GAAP decoder left unread bytes"

-- | Check every wire code, including the wildcard, and reject invalid inputs.
testBinary :: [FixtureRow] -> [UsGaapTitles] -> IO ()
testBinary rows titles = do
    let cases = (0xD000, AnyUsGaap) : zip (map fixtureCode rows) titles
        invalidCodes :: [Word16]
        invalidCodes = [0x0000, 0x0001, 0x8000, 0xC001, 0xCFFF, 0xD019, 0xFFFF]
    assertEqual "US GAAP wire codes are unique" 25 (Set.size (Set.fromList (map fst cases)))
    forM_ cases $ \(code, title) -> do
        let label = "US GAAP " ++ show title
            bytes = Binary.encode title
        assertEqual (label ++ " wire encoding") (codeBytes code) bytes
        assertEqual (label ++ " wire round trip") (Right title) (decodeTitle bytes)
    forM_ invalidCodes $ \code ->
        assertEqual ("US GAAP rejects wire code " ++ show code)
            True (isLeft (decodeTitle (codeBytes code)))
    assertEqual "US GAAP rejects a one-byte input"
        True (isLeft (decodeTitle (BL.singleton 0xD0)))

-- | Check the vocabulary laws and the documented wildcard behavior.
testVocabularyLaws :: [UsGaapTitles] -> IO ()
testVocabularyLaws titles = do
    assertEqual "US GAAP wildcard" AnyUsGaap wildcard
    assertEqual "US GAAP wildcard recognized" True (isWildcard AnyUsGaap)
    assertEqual "US GAAP wildcard specification" Nothing (vocabSpec AnyUsGaap)
    assertEqual "US GAAP wildcard semantics" Nothing (vocabSemantics AnyUsGaap)
    division <- try (evaluate (vocabDivision AnyUsGaap)) :: IO (Either ErrorCall AccountDivision)
    assertEqual "US GAAP wildcard has no division" True (isLeft division)
    forM_ titles $ \title -> case vocabSpec title of
        Just spec -> assertEqual ("US GAAP vocabulary division for " ++ show title)
            (asDivision spec) (vocabDivision title)
        Nothing -> fail ("US GAAP concrete title has no specification: " ++ show title)
    forM_ (AnyUsGaap : titles) $ \title ->
        assertEqual ("US GAAP vocabulary contra flag for " ++ show title)
            (maybe False asIsContra (vocabSpec title)) (vocabContra title)
    let target = closingTarget :: UsGaapTitles
        pairs = vocabReciprocalPairs :: [(UsGaapTitles, UsGaapTitles)]
        endpoints = concatMap (\(left, right) -> [left, right]) pairs
    assertEqual "US GAAP closing target" RetainedEarnings target
    assertEqual "US GAAP closing target is concrete" False (isWildcard target)
    assertEqual "US GAAP closing target has an equity specification"
        (Just Equity) (asDivision <$> vocabSpec target)
    assertEqual "US GAAP closing target is not a contra account" False (vocabContra target)
    assertEqual "US GAAP has no reciprocal account pairs" [] pairs
    assertEqual "US GAAP reciprocal endpoints are unique"
        (length endpoints) (Set.size (Set.fromList endpoints))
    forM_ endpoints $ \title -> do
        assertEqual "US GAAP reciprocal endpoint is concrete" False (isWildcard title)
        assertEqual "US GAAP reciprocal endpoint has the reciprocal role"
            (Just True) (elem ReciprocalAccount . asemRoles <$> vocabSemantics title)
        assertEqual "US GAAP reciprocal endpoint is outside profit or loss"
            False (vocabDivision title `elem` [Cost, Revenue])
    let restricted = vocabImpossibleBalanceSides :: [(UsGaapTitles, Side)]
        restrictedTitles = map fst restricted
    assertEqual "US GAAP restricted balances have unique accounts"
        (length restrictedTitles) (Set.size (Set.fromList restrictedTitles))
    assertEqual "US GAAP restricted balances have concrete accounts and sides"
        True (all (\(title, side) -> not (isWildcard title) && side `elem` [Debit, Credit])
            restricted)

-- | Issue common shares for 1,500, including 500 of additional paid-in capital.
shareIssue :: HatVal v => Ledger v
shareIssue = 1500 .@ Not :< Cash
          .+ 1000 .@ Not :< CommonStock
          .+  500 .@ Not :< AdditionalPaidInCapital

-- | Record trading, financing, and treasury-stock transactions for the period.
tradingLedger :: HatVal v => Ledger v
tradingLedger = shareIssue
             .+  800 .@ Not :< Inventory
             .+  800 .@ Not :< AccountsPayable
             .+ 1000 .@ Not :< AccountsReceivable
             .+ 1000 .@ Not :< SalesRevenue
             .+  600 .@ Not :< CostOfGoodsSold
             .+  600 .@ Hat :< Inventory
             .+  500 .@ Not :< PropertyPlantAndEquipment
             .+  500 .@ Hat :< Cash
             .+   50 .@ Not :< OperatingExpenses
             .+   50 .@ Not :< AccumulatedDepreciation
             .+   30 .@ Not :< OperatingExpenses
             .+   30 .@ Not :< AllowanceForDoubtfulAccounts
             .+   70 .@ Not :< OperatingExpenses
             .+   70 .@ Hat :< Cash
             .+  400 .@ Not :< Cash
             .+  400 .@ Not :< LongTermDebt
             .+   20 .@ Not :< InterestExpense
             .+   20 .@ Hat :< Cash
             .+   10 .@ Not :< Cash
             .+   10 .@ Not :< InterestIncome
             .+   60 .@ Not :< IncomeTaxExpense
             .+   60 .@ Hat :< Cash
             .+  100 .@ Not :< TreasuryStock
             .+  100 .@ Hat :< Cash

-- | Compare every nonzero balance, so an unlisted account must have no balance.
checkBalances :: HatVal v => String -> [(UsGaapTitles, AccountBalance v)] -> Ledger v -> IO ()
checkBalances label expected ledger =
    assertEqual ("US GAAP " ++ label) (Map.fromList expected)
        (Map.filter (/= NoBalance) (accountBalances ledger))

-- | Add the closing entries and verify that they preserve debit-credit equality.
closeLedger :: HatVal v => String -> Ledger v -> IO (Ledger v)
closeLedger label ledger = do
    assertEqual ("US GAAP " ++ label ++ " ledger balances") True (exactBalancedForTest ledger)
    entries <- either (fail . show) pure (closingEntries ledger)
    assertEqual ("US GAAP " ++ label ++ " closing entries balance")
        True (exactBalancedForTest entries)
    pure (ledger .+ entries)

-- | Close the same period with exact decimal and Double amounts.
testTradingClosing :: IO ()
testTradingClosing = do
    closed <- closeLedger "trading (MoneyDecimal)" (tradingLedger :: Ledger MoneyDecimal)
    checkBalances "trading balances (MoneyDecimal)" expected closed
    assertEqual "US GAAP trading closing residuals" Audit.NoProblem (Audit.closingResiduals closed)
    assertEqual "US GAAP trading impossible balances" Audit.NoProblem
        (Audit.impossibleBalances closed)
    assertEqual "US GAAP trading abnormal balances" Audit.NoProblem (Audit.abnormalBalances closed)
    closedDouble <- closeLedger "trading (Double)" (tradingLedger :: Ledger Double)
    checkBalances "trading balances (Double)" expected closedDouble
  where
    expected :: Num v => [(UsGaapTitles, AccountBalance v)]
    expected =
        [ (Cash, DebitBalance 1160)
        , (AccountsReceivable, DebitBalance 1000)
        , (AllowanceForDoubtfulAccounts, CreditBalance 30)
        , (Inventory, DebitBalance 200)
        , (PropertyPlantAndEquipment, DebitBalance 500)
        , (AccumulatedDepreciation, CreditBalance 50)
        , (LongTermDebt, CreditBalance 400)
        , (AccountsPayable, CreditBalance 800)
        , (CommonStock, CreditBalance 1000)
        , (AdditionalPaidInCapital, CreditBalance 500)
        , (RetainedEarnings, CreditBalance 180)
        , (TreasuryStock, DebitBalance 100)
        ]

-- | Transfer the two period accounts for other comprehensive income to a destination.
transferComprehensiveIncome :: UsGaapTitles -> Ledger MoneyDecimal -> IO (Ledger MoneyDecimal)
transferComprehensiveIncome destination ledger = do
    table <- either (fail . show) pure $ mkTransferTable
        [ UnrealizedGainOrLossOnDebtSecurities .-> destination |% Relabel
        , ReclassificationOfRealizedGainOrLoss .-> destination |% Relabel
        ]
    entries <- either (fail . show) pure (transferEntries table ledger)
    assertEqual "US GAAP other comprehensive income transfer balances"
        True (exactBalancedForTest entries)
    pure (ledger .+ entries)

-- | A 25 holding loss becomes a realized loss on sale and clears both OCI accounts.
testComprehensiveIncome :: IO ()
testComprehensiveIncome = do
    let ledger :: Ledger MoneyDecimal
        ledger = shareIssue
              .+ 300 .@ Not :< AvailableForSaleDebtSecurities
              .+ 300 .@ Hat :< Cash
              .+  25 .@ Hat :< UnrealizedGainOrLossOnDebtSecurities
              .+  25 .@ Hat :< AvailableForSaleDebtSecurities
              .+ 275 .@ Not :< Cash
              .+ 275 .@ Hat :< AvailableForSaleDebtSecurities
              .+  25 .@ Hat :< RealizedGainOrLossOnDebtSecurities
              .+  25 .@ Not :< ReclassificationOfRealizedGainOrLoss
        capitalBalances :: [(UsGaapTitles, AccountBalance MoneyDecimal)]
        capitalBalances =
            [ (Cash, DebitBalance 1475)
            , (CommonStock, CreditBalance 1000)
            , (AdditionalPaidInCapital, CreditBalance 500)
            ]
    checkBalances "bond sale before transfers and closing"
        ( capitalBalances ++
          [ (UnrealizedGainOrLossOnDebtSecurities, DebitBalance 25)
          , (ReclassificationOfRealizedGainOrLoss, CreditBalance 25)
          , (RealizedGainOrLossOnDebtSecurities, DebitBalance 25)
          ]
        ) ledger
    adjusted <- transferComprehensiveIncome AccumulatedOtherComprehensiveIncome ledger
    closed   <- closeLedger "bond sale" adjusted
    checkBalances "bond sale after transfers and closing"
        ((RetainedEarnings, DebitBalance 25) : capitalBalances) closed
    assertEqual "US GAAP bond sale closing residuals" Audit.NoProblem
        (Audit.closingResiduals closed)
    assertEqual "US GAAP bond sale deficit is the only abnormal balance"
        (Audit.Warning (Audit.AbnormalBalance RetainedEarnings Credit (DebitBalance 25) :| []))
        (Audit.abnormalBalances closed)

-- | A closing residual detects an omitted transfer, but cannot validate its destination.
testMissingAndMispostedTransfer :: IO ()
testMissingAndMispostedTransfer = do
    let ledger :: Ledger MoneyDecimal
        ledger = 40 .@ Not :< AvailableForSaleDebtSecurities
              .+ 40 .@ Not :< UnrealizedGainOrLossOnDebtSecurities
    unadjusted <- closeLedger "untransferred holding gain" ledger
    assertEqual "US GAAP skipped transfer leaves one credit closing residual"
        (Audit.Error (Audit.AccountingFinding
            (Audit.ClosingResidual UnrealizedGainOrLossOnDebtSecurities (CreditBalance 40)) :| []))
        (Audit.closingResiduals unadjusted)
    adjusted <- transferComprehensiveIncome RetainedEarnings ledger
    closed   <- closeLedger "holding gain transferred to retained earnings" adjusted
    assertEqual "US GAAP closing residual audit does not detect the wrong destination"
        Audit.NoProblem (Audit.closingResiduals closed)
    checkBalances "wrong destination leaves no accumulated other comprehensive income"
        [(AvailableForSaleDebtSecurities, DebitBalance 40), (RetainedEarnings, CreditBalance 40)]
        closed

-- | Distinguish impossible balances from an abnormal cash credit.
testBalanceAudits :: IO ()
testBalanceAudits = do
    forM_ cases $ \(label, title, balance, entry) ->
        assertEqual ("US GAAP impossible " ++ label)
            (Audit.Error (Audit.AccountingFinding (Audit.ImpossibleBalance title balance) :| []))
            (Audit.impossibleBalances entry)
    let cashCredit = 1 .@ Hat :< Cash :: Ledger MoneyDecimal
    assertEqual "US GAAP a cash credit is not an impossible balance"
        Audit.NoProblem (Audit.impossibleBalances cashCredit)
    assertEqual "US GAAP a cash credit is an abnormal balance"
        (Audit.Warning (Audit.AbnormalBalance Cash Debit (CreditBalance 1) :| []))
        (Audit.abnormalBalances cashCredit)
  where
    cases :: [(String, UsGaapTitles, AccountBalance MoneyDecimal, Ledger MoneyDecimal)]
    cases =
        [ ("common stock debit", CommonStock, DebitBalance 1, 1 .@ Hat :< CommonStock)
        , ( "accumulated depreciation debit"
          , AccumulatedDepreciation
          , DebitBalance 1
          , 1 .@ Hat :< AccumulatedDepreciation
          )
        , ("treasury stock credit", TreasuryStock, CreditBalance 20, 20 .@ Hat :< TreasuryStock)
        ]

-- | Close a credit income-tax balance as a benefit and audit it at both stages.
testIncomeTaxBenefit :: IO ()
testIncomeTaxBenefit = do
    let ledger :: Ledger MoneyDecimal
        ledger = 40 .@ Not :< Cash
              .+ 40 .@ Hat :< IncomeTaxExpense
    assertEqual "US GAAP income tax benefit before closing" Audit.NoProblem
        (Audit.abnormalBalances ledger)
    closed <- closeLedger "income tax benefit" ledger
    checkBalances "income tax benefit increases retained earnings"
        [(Cash, DebitBalance 40), (RetainedEarnings, CreditBalance 40)] closed
    assertEqual "US GAAP income tax benefit after closing" Audit.NoProblem
        (Audit.abnormalBalances closed)
