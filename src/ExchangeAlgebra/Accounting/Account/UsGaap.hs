{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

-- | Account titles for basic bookkeeping under US GAAP.
--
-- The chart has 24 titles. It covers trading, borrowing, share capital,
-- treasury stock, and available-for-sale debt securities, up to closing and
-- the trial balance. It does not define statement presentation, credit losses
-- on debt securities, or tax effects of other comprehensive income. The caller
-- posts other comprehensive income net of tax. The titles are bookkeeping
-- terms and do not stand for elements of the FASB taxonomy.
--
-- Closing transfers revenue and cost balances to 'RetainedEarnings'. It does
-- not transfer 'UnrealizedGainOrLossOnDebtSecurities' and
-- 'ReclassificationOfRealizedGainOrLoss': move them to
-- 'AccumulatedOtherComprehensiveIncome' with
-- 'ExchangeAlgebra.Accounting.Transfer.transferEntries' at the period end.
-- 'ExchangeAlgebra.Accounting.Audit.closingResiduals' reports them if they
-- still have a balance. It cannot detect a transfer to the wrong account.
--
-- Several titles are also names in "ExchangeAlgebra.Accounting.Account".
-- Import one of the two modules qualified when using both.
module ExchangeAlgebra.Accounting.Account.UsGaap
    ( UsGaapTitles(..)
    ) where

import Control.DeepSeq (NFData(..))
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as Get
import qualified Data.Binary.Put as Put
import Data.Hashable (Hashable(..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import Data.Word (Word16)

import ExchangeAlgebra.Accounting.Account.Classification
    ( AccountDivision(..)
    , AccountRole(..)
    , ClosingRule(..)
    , DivisionSemantics(..)
    , FixedCurrent(..)
    , HomeSideSemantics(..)
    , PostingCapability(..)
    , ReportingEligibility(..)
    , Side(..)
    )
import ExchangeAlgebra.Accounting.Account.Spec (AccountSemantics(..), AccountSpec(..))
import ExchangeAlgebra.Accounting.Account.Vocabulary (AccountVocabulary(..))
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Algebra.Base (BaseClass, Element(..), HatBase)

-- | A title of the US GAAP chart, or its wildcard.
data UsGaapTitles
    = AnyUsGaap
      -- ^ The wildcard. It has no specification.
    | Cash
      -- ^ Unrestricted cash on hand and demand deposits, without cash equivalents.
    | AccountsReceivable
      -- ^ Current amounts due from customers before the allowance.
    | AllowanceForDoubtfulAccounts
      -- ^ Expected credit losses on accounts receivable.
    | Inventory
      -- ^ Goods, materials, and work in process at carrying amount.
    | PropertyPlantAndEquipment
      -- ^ Tangible assets held for use, before accumulated depreciation.
    | AccumulatedDepreciation
      -- ^ Depreciation accumulated on property, plant and equipment.
    | AvailableForSaleDebtSecurities
      -- ^ Noncurrent debt securities classified as available for sale.
    | ShortTermDebt
      -- ^ Borrowings classified as current, including the
      -- current portion of long-term debt.
    | LongTermDebt
      -- ^ Borrowings classified as noncurrent.
    | AccountsPayable
      -- ^ Current amounts owed to suppliers.
    | CommonStock
      -- ^ Par or stated value of common shares, or the full proceeds if there is neither.
    | AdditionalPaidInCapital
      -- ^ Paid-in amounts beyond par or stated value, including those from treasury stock.
    | RetainedEarnings
      -- ^ Undistributed earnings. Closing transfers revenue and cost balances here.
    | TreasuryStock
      -- ^ Reacquired shares, recorded by the cost method.
    | AccumulatedOtherComprehensiveIncome
      -- ^ Accumulated balance of other comprehensive income.
    | SalesRevenue
      -- ^ Revenue from contracts with customers.
    | CostOfGoodsSold
      -- ^ Cost of goods and services delivered to customers.
    | OperatingExpenses
      -- ^ Operating expenses other than cost of goods sold.
    | InterestIncome
      -- ^ Interest earned outside the main operations.
    | InterestExpense
      -- ^ Interest incurred on borrowings.
    | RealizedGainOrLossOnDebtSecurities
      -- ^ Gain (credit) or loss (debit) realized on available-for-sale debt securities.
    | IncomeTaxExpense
      -- ^ Income tax expense (debit) or benefit (credit).
    | UnrealizedGainOrLossOnDebtSecurities
      -- ^ Holding gain (credit) or loss (debit) of the period on available-for-sale
      -- debt securities in other comprehensive income. Credit losses are excluded.
    | ReclassificationOfRealizedGainOrLoss
      -- ^ Amount recognized in other comprehensive income for securities sold,
      -- reclassified to earnings as a gain (debit) or loss (credit).
    deriving (Eq, Ord, Show)

instance NFData UsGaapTitles where
    rnf title = title `seq` ()

instance Hashable UsGaapTitles where
    hashWithSalt salt title = hashWithSalt salt (fromIntegral (usGaapCode title) :: Int)

-- | Each title has a fixed two-byte big-endian code: @0xD000@ for the
-- wildcard, and @0xD001@ through @0xD018@ for the others. Decoding an encoded
-- title returns that title. Decoding fails for truncated input and unknown codes.
instance Binary.Binary UsGaapTitles where
    put = Put.putWord16be . usGaapCode
    get = do
        code <- Get.getWord16be
        maybe (fail ("UsGaapTitles: unknown code " ++ show code)) pure
            (Map.lookup code usGaapTitlesByCode)

instance Element UsGaapTitles where
    wildcard = AnyUsGaap

instance BaseClass UsGaapTitles

instance ExBaseClass (HatBase UsGaapTitles) where
    type TitleOf (HatBase UsGaapTitles) = UsGaapTitles

instance AccountVocabulary UsGaapTitles where
    vocabSpec AnyUsGaap = Nothing
    vocabSpec title     = Just (fst (snd (usGaapEntry title)))
    vocabSemantics AnyUsGaap = Nothing
    vocabSemantics title     = Just (snd (snd (usGaapEntry title)))
    vocabImpossibleBalanceSides =
        [(CommonStock, Debit), (AccumulatedDepreciation, Debit), (TreasuryStock, Credit)]
    vocabAdditionalClosingResidualTitles =
        [UnrealizedGainOrLossOnDebtSecurities, ReclassificationOfRealizedGainOrLoss]
    closingTarget = RetainedEarnings

-- | The permanent wire code, including the one of the wildcard.
usGaapCode :: UsGaapTitles -> Word16
usGaapCode AnyUsGaap = 0xD000
usGaapCode title     = fst (usGaapEntry title)

-- | Look up a title's wire code and metadata.
-- Invariant: callers handle the wildcard before calling this partial function,
-- and every other title has an entry.
usGaapEntry :: UsGaapTitles -> (Word16, (AccountSpec, AccountSemantics))
usGaapEntry title = case Map.lookup title usGaapEntries of
    Just entry -> entry
    Nothing    -> error ("UsGaapTitles: no entry for " ++ show title)

-- | The inverse wire-code lookup, including the wildcard.
usGaapTitlesByCode :: Map.Map Word16 UsGaapTitles
usGaapTitlesByCode = Map.fromList
    [(usGaapCode title, title) | title <- AnyUsGaap : Map.keys usGaapEntries]

-- | Every title except the wildcard, with its permanent wire code.
usGaapEntries :: Map.Map UsGaapTitles (Word16, (AccountSpec, AccountSemantics))
usGaapEntries = Map.fromList
    [ (Cash, (0xD001, statementRow Assets Current (FixedHomeSide Debit)
        "Cash" "現金及び要求払預金"
        "Unrestricted cash on hand and demand deposits, without cash equivalents."))
    , (AccountsReceivable, (0xD002, statementRow Assets Current (FixedHomeSide Debit)
        "Accounts Receivable" "売掛金"
        "Current amounts due from customers before the allowance."))
    , (AllowanceForDoubtfulAccounts, (0xD003, contraRow Assets Current (FixedHomeSide Credit)
        "Allowance for Doubtful Accounts" "貸倒引当金"
        "Expected credit losses on accounts receivable."))
    , (Inventory, (0xD004, statementRow Assets Current (FixedHomeSide Debit)
        "Inventory" "棚卸資産"
        "Goods, materials, and work in process at carrying amount."))
    , (PropertyPlantAndEquipment, (0xD005, statementRow Assets Fixed (FixedHomeSide Debit)
        "Property, Plant and Equipment" "有形固定資産"
        "Tangible assets held for use, before accumulated depreciation."))
    , (AccumulatedDepreciation, (0xD006, contraRow Assets Fixed (FixedHomeSide Credit)
        "Accumulated Depreciation" "減価償却累計額"
        "Depreciation accumulated on property, plant and equipment."))
    , (AvailableForSaleDebtSecurities, (0xD007, statementRow Assets Fixed (FixedHomeSide Debit)
        "Available-for-Sale Debt Securities" "売却可能債券"
        "Noncurrent debt securities classified as available for sale."))
    , (ShortTermDebt, (0xD008, statementRow Liability Current (FixedHomeSide Credit)
        "Short-Term Debt" "短期借入債務"
        "Borrowings classified as current, including the current portion of long-term debt."))
    , (LongTermDebt, (0xD009, statementRow Liability Fixed (FixedHomeSide Credit)
        "Long-Term Debt" "長期借入債務"
        "Borrowings classified as noncurrent."))
    , (AccountsPayable, (0xD00A, statementRow Liability Current (FixedHomeSide Credit)
        "Accounts Payable" "買掛金"
        "Current amounts owed to suppliers."))
    , (CommonStock, (0xD00B, statementRow Equity Other (FixedHomeSide Credit)
        "Common Stock" "普通株式資本金"
        "Par or stated value of common shares, or the full proceeds if there is neither."))
    , (AdditionalPaidInCapital, (0xD00C, statementRow Equity Other (FixedHomeSide Credit)
        "Additional Paid-In Capital" "株式払込剰余金"
        "Paid-in amounts beyond par or stated value, including those from treasury stock."))
    , (RetainedEarnings, (0xD00D, statementRow Equity Other (FixedHomeSide Credit)
        "Retained Earnings" "利益剰余金"
        "Undistributed earnings. Closing transfers revenue and cost balances here."))
    , (TreasuryStock, (0xD00E, contraRow Equity Other (FixedHomeSide Debit)
        "Treasury Stock" "自己株式"
        "Reacquired shares, recorded by the cost method."))
    , (AccumulatedOtherComprehensiveIncome, 
        (0xD00F, statementRow Equity Other ContextDependentHomeSide
        "Accumulated Other Comprehensive Income" "その他の包括利益累計額"
        "Accumulated balance of other comprehensive income."))
    , (SalesRevenue, (0xD010, statementRow Revenue Other (FixedHomeSide Credit)
        "Sales Revenue" "売上高"
        "Revenue from contracts with customers."))
    , (CostOfGoodsSold, (0xD011, statementRow Cost Other (FixedHomeSide Debit)
        "Cost of Goods Sold" "売上原価"
        "Cost of goods and services delivered to customers."))
    , (OperatingExpenses, (0xD012, statementRow Cost Other (FixedHomeSide Debit)
        "Operating Expenses" "営業費用"
        "Operating expenses other than cost of goods sold."))
    , (InterestIncome, (0xD013, statementRow Revenue Other (FixedHomeSide Credit)
        "Interest Income" "受取利息"
        "Interest earned outside the main operations."))
    , (InterestExpense, (0xD014, statementRow Cost Other (FixedHomeSide Debit)
        "Interest Expense" "支払利息"
        "Interest incurred on borrowings."))
    , (RealizedGainOrLossOnDebtSecurities, 
        (0xD015, statementRow Revenue Other ContextDependentHomeSide
        "Realized Gain or Loss on Debt Securities" "債券売却損益"
        "Gain (credit) or loss (debit) realized on available-for-sale debt securities."))
    , (IncomeTaxExpense, (0xD016, statementRow Cost Other ContextDependentHomeSide
        "Income Tax Expense" "法人所得税費用"
        "Income tax expense (debit) or benefit (credit)."))
    , (UnrealizedGainOrLossOnDebtSecurities, (0xD017, comprehensiveIncomeRow
        "Unrealized Gain or Loss on Debt Securities" "債券評価差額 (その他の包括利益)"
        "Holding gain (credit) or loss (debit) of the period on available-for-sale \
        \debt securities in other comprehensive income. Credit losses are excluded."))
    , (ReclassificationOfRealizedGainOrLoss, (0xD018, comprehensiveIncomeRow
        "Reclassification of Realized Gain or Loss" "売却に伴う組替調整額"
        "Amount recognized in other comprehensive income for securities sold, \
        \reclassified to earnings as a gain (debit) or loss (credit)."))
    ]

-- | Define an account that belongs to a statement division.
statementRow :: AccountDivision
             -> FixedCurrent
             -> HomeSideSemantics
             -> Text
             -> Text
             -> Text
             -> (AccountSpec, AccountSemantics)
statementRow division maturity homeSide name label description =
    ( AccountSpec
        { asDivision     = division
        , asClosing      = CloseByDivision
        , asIsContra     = False
        , asFixedCurrent = maturity
        , asNameEn       = name
        , asNameJa       = label
        , asLabelJa      = label
        , asDescription  = description
        , asAliases      = []
        }
    , AccountSemantics
        { asemRoles                = [OrdinaryAccount]
        , asemPostingCapability    = OrdinaryPosting
        , asemDivisionSemantics    = StatementDivision division
        , asemHomeSideSemantics    = homeSide
        , asemReportingEligibility = StatementEligible
        }
    )

-- | Define a statement account that offsets other accounts in its division.
contraRow :: AccountDivision
          -> FixedCurrent
          -> HomeSideSemantics
          -> Text
          -> Text
          -> Text
          -> (AccountSpec, AccountSemantics)
contraRow division maturity homeSide name label description =
    ( spec { asIsContra = True }
    , semantics { asemRoles = [OrdinaryAccount, ContraAccount] }
    )
  where
    (spec, semantics) = statementRow division maturity homeSide name label description

-- | Define a period flow of other comprehensive income. Closing leaves it
-- unchanged, because its destination is not the closing target.
comprehensiveIncomeRow :: Text -> Text -> Text -> (AccountSpec, AccountSemantics)
comprehensiveIncomeRow name label description =
    ( spec { asClosing = NoClose }
    , semantics
        { asemDivisionSemantics    = BookkeepingControlClass Equity
        , asemReportingEligibility = ContextualPresentation
        }
    )
  where
    (spec, semantics) =
        statementRow Equity Other ContextDependentHomeSide name label description
