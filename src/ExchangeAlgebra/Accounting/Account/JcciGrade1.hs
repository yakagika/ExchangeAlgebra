{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}

-- | Account titles for ledgers that use JCCI grade 1 topics.
--
-- The chart contains every title of t'JcciTitles' and 47 further titles.
-- Import the module without an import list, or list the shared titles as
-- patterns: @JcciGrade1Titles(..)@ brings only the further titles into scope.
-- It does not cover the whole grade 1 syllabus. Statement presentation of
-- the further titles is not defined here.
--
-- When adding a title to t'JcciTitles', add its pattern here to the export
-- list, type signature, definitions, and @COMPLETE@ pragma.
module ExchangeAlgebra.Accounting.Account.JcciGrade1
    ( JcciGrade1Titles
        ( RepurchaseRights
        , ProductWarrantyExpenses
        , PurchaseDiscounts
        , SalesDiscounts
        , DerivativeAssets
        , DerivativeLiabilities
        , GainOnValuationOfDerivatives
        , LossOnValuationOfDerivatives
        , DeferredHedgeGainsAndLosses
        , ReserveForTaxDeferredCompression
        , DesignRights
        , AmortizationOfTrademarks
        , AmortizationOfDesignRights
        , ImpairmentLoss
        , AccumulatedImpairmentLoss
        , DeferredIncorporationCosts
        , DeferredBusinessCommencementCosts
        , DeferredDevelopmentCosts
        , DeferredStockIssuanceCosts
        , DeferredBondIssuanceCosts
        , AmortizationOfDeferredAssets
        , LeaseReceivables
        , NetInvestmentInLeases
        , AssetRetirementObligations
        , AccretionOfAssetRetirementObligations
        , TreasuryStock
        , TreasuryShareSubscriptionRights
        , BondsPayable
        , BondIssuanceCosts
        , GainOnRedemptionOfBonds
        , LossOnRedemptionOfBonds
        , RightsToShares
        , ShareSubscriptionRights
        , ShareBasedCompensationExpenses
        , GainOnStepAcquisition
        , LossOnStepAcquisition
        , EquityInLossesOfInvestee
        , AccumulatedRemeasurementsOfDefinedBenefitPlans
        , FinishedGoods
        , ManufacturingOverhead
        , MaterialsAcquisitionOverhead
        , CostVariance
        , AllowanceForInventoryShrinkage
        , DeferredCostVariance
        , RightOfUseAssets
        , LeaseLiabilities
        , AccumulatedDepreciationOfRightOfUseAssets
        )
    , fromJcci
    , toJcci
    , pattern AnyJcciGrade1
    , pattern Cash
    , pattern Deposits
    , pattern CurrentDeposits
    , pattern Securities
    , pattern InvestmentSecurities
    , pattern InvestmentInAssociate
    , pattern LongTermNationalBonds
    , pattern ShortTermNationalBonds
    , pattern Products
    , pattern Machinery
    , pattern Building
    , pattern Vehicle
    , pattern StockInvestment
    , pattern EquipmentInvestment
    , pattern LongTermLoansReceivable
    , pattern AccountsReceivable
    , pattern ShortTermLoansReceivable
    , pattern Gold
    , pattern CapitalStock
    , pattern RetainedEarnings
    , pattern LongTermLoansPayable
    , pattern ShortTermLoansPayable
    , pattern LoansPayable
    , pattern LongTermNationalBondsPayable
    , pattern ShortTermNationalBondsPayable
    , pattern Depreciation
    , pattern AmortizationExpense
    , pattern SalesCost
    , pattern BusinessTrip
    , pattern UtilitiesExpense
    , pattern RentExpense
    , pattern AdvertisingExpense
    , pattern DeliveryExpenses
    , pattern SuppliesExpenses
    , pattern MiscellaneousExpenses
    , pattern WageExpenditure
    , pattern InterestExpense
    , pattern TaxesExpense
    , pattern Purchases
    , pattern NetIncome
    , pattern NationalBondInterestEarned
    , pattern DepositInterestEarned
    , pattern GrossProfit
    , pattern OrdinaryProfit
    , pattern InterestEarned
    , pattern ReceiptFee
    , pattern RentalIncome
    , pattern Sales
    , pattern EquityInEarningsOfInvestee
    , pattern NetLoss
    , pattern PettyCash
    , pattern NotesReceivable
    , pattern ElectronicallyRecordedReceivable
    , pattern CreditCardReceivable
    , pattern NotesLoansReceivable
    , pattern MerchandiseInventory
    , pattern AdvancesPaid
    , pattern PrepaidExpenses
    , pattern AccruedRevenue
    , pattern OtherReceivables
    , pattern PaymentsOnBehalf
    , pattern SuspensePayments
    , pattern ConsumptionTaxPaid
    , pattern PrepaidCorporateIncomeTaxes
    , pattern Land
    , pattern Fixtures
    , pattern Patent
    , pattern Trademark
    , pattern Software
    , pattern CashOverShort
    , pattern AccountsPayable
    , pattern NotesPayable
    , pattern ElectronicallyRecordedObligations
    , pattern NotesLoansPayable
    , pattern BankOverdraft
    , pattern AdvancesReceived
    , pattern UnearnedRevenue
    , pattern AccruedExpenses
    , pattern OtherPayables
    , pattern DepositsReceived
    , pattern SuspenseReceipts
    , pattern ConsumptionTaxReceived
    , pattern AccruedConsumptionTax
    , pattern AccruedCorporateIncomeTaxes
    , pattern UnpaidDividends
    , pattern AllowanceForDoubtfulAccounts
    , pattern AccumulatedDepreciation
    , pattern LegalRetainedEarnings
    , pattern CumulativeTranslationAdjustment
    , pattern ProvisionForDoubtfulAccounts
    , pattern BadDebtLoss
    , pattern LossOnSalesOfFixedAssets
    , pattern LossOnSalesOfNotesReceivable
    , pattern PaymentFees
    , pattern MiscellaneousLoss
    , pattern CorporateIncomeTaxes
    , pattern CommunicationExpenses
    , pattern GainOnSalesOfFixedAssets
    , pattern RecoveryOfBadDebts
    , pattern MiscellaneousIncome
    , pattern ReversalOfAllowanceForDoubtfulAccounts
    , pattern TimeDeposits
    , pattern LoansReceivable
    , pattern GiftCertificatesReceived
    , pattern SecurityDepositsPaid
    , pattern SuppliesOnHand
    , pattern ContractAssets
    , pattern IncomeTaxesRefundReceivable
    , pattern WorkInProcess
    , pattern DeferredTaxAssets
    , pattern LeasedAssets
    , pattern ToolsAndInstruments
    , pattern ConstructionInProgress
    , pattern Goodwill
    , pattern SoftwareInProgress
    , pattern LongTermPrepaidExpenses
    , pattern DishonoredNotesReceivable
    , pattern PrepaidPensionCost
    , pattern NetDefinedBenefitAsset
    , pattern DepositsInSpecialAccounts
    , pattern Structures
    , pattern LeaseholdRights
    , pattern NonOperatingNotesReceivable
    , pattern NonOperatingElectronicallyRecordedReceivable
    , pattern RefundLiabilities
    , pattern NonOperatingNotesPayable
    , pattern NonOperatingElectronicallyRecordedObligations
    , pattern BonusesPayable
    , pattern AllowanceForRepairs
    , pattern AllowanceForProductWarranties
    , pattern AllowanceForBonuses
    , pattern DeferredTaxLiabilities
    , pattern LeaseObligations
    , pattern GuaranteeDepositsReceived
    , pattern AllowanceForRetirementBenefits
    , pattern LongTermOtherPayables
    , pattern NetDefinedBenefitLiability
    , pattern StockSubscriptionDeposits
    , pattern LegalCapitalSurplus
    , pattern OtherCapitalSurplus
    , pattern DividendEqualizationReserve
    , pattern RepairFundReserve
    , pattern ConstructionFundReserve
    , pattern GeneralReserve
    , pattern ValuationDifferenceOnOtherSecurities
    , pattern NonControllingInterests
    , pattern CapitalSurplus
    , pattern EarnedSurplus
    , pattern ServiceRevenue
    , pattern OperatingRevenue
    , pattern GainOnSalesOfSecurities
    , pattern GainOnValuationOfSecurities
    , pattern DividendsReceived
    , pattern InterestOnSecurities
    , pattern GainOnSalesOfInvestmentSecurities
    , pattern InsuranceGain
    , pattern GainOnBargainPurchase
    , pattern ReversalOfAllowanceForRepairs
    , pattern ReversalOfAllowanceForProductWarranties
    , pattern GainOnDonationOfFixedAssets
    , pattern GainOnNationalSubsidies
    , pattern GainOnConstructionGrants
    , pattern LandRentReceived
    , pattern SalesRebates
    , pattern CostOfServices
    , pattern OperatingExpenses
    , pattern InventoryShrinkageLoss
    , pattern LossOnValuationOfMerchandise
    , pattern Bonuses
    , pattern RetirementBenefitExpenses
    , pattern ProvisionForRepairs
    , pattern ProvisionForBonuses
    , pattern ProvisionForProductWarranties
    , pattern ResearchAndDevelopmentExpenses
    , pattern AmortizationOfGoodwill
    , pattern AmortizationOfSoftware
    , pattern AmortizationOfPatents
    , pattern LeaseExpenses
    , pattern IncorporationExpenses
    , pattern StockIssuanceCosts
    , pattern BusinessCommencementExpenses
    , pattern DevelopmentExpenses
    , pattern LossOnSalesOfElectronicallyRecordedReceivables
    , pattern LossOnSalesOfReceivables
    , pattern LossOnSalesOfSecurities
    , pattern LossOnValuationOfSecurities
    , pattern LossOnSalesOfInvestmentSecurities
    , pattern LossOnFire
    , pattern LossOnRetirementOfFixedAssets
    , pattern LossOnReductionOfFixedAssets
    , pattern AdditionalIncomeTaxesForPriorPeriods
    , pattern RefundOfIncomeTaxes
    , pattern PurchaseRebates
    , pattern WelfareExpenses
    , pattern MaintenanceExpenses
    , pattern StatutoryWelfareExpenses
    , pattern LandRentPaid
    , pattern InsuranceExpense
    , pattern RepairsExpense
    , pattern StorageExpenses
    , pattern MembershipFees
    , pattern IncomeSummary
    , pattern SuspenseAccount
    , pattern ForeignExchangeGains
    , pattern ForeignExchangeLosses
    , pattern ContraAccountForGuaranteeObligations
    , pattern GuaranteeObligations
    , pattern IncomeTaxesAdjustment
    , pattern BranchCurrentAccount
    , pattern HeadOfficeCurrentAccount
    , pattern NetIncomeAttributableToNCI
    , pattern NetLossAttributableToNCI
    , pattern TradingSecurities
    , pattern HeldToMaturityBonds
    , pattern SubsidiaryStocks
    , pattern AffiliateStocks
    , pattern AvailableForSaleSecurities
    , pattern ConsumptionTaxRefundReceivable
    , pattern PropertyTaxPayable
    , pattern DepositsReceivedFromOfficers
    , pattern EntertainmentExpenses
    , pattern MeetingExpenses
    , pattern NewspaperBooksExpenses
    , pattern RawMaterials
    , pattern GoodsInTransit
    , pattern SalesAllowances
    , pattern PurchaseAllowances
    , pattern ReversalOfAllowanceForBonuses
    , pattern DirectorsCompensations
    , pattern LossOnAbandonmentOfInventories
    ) where

import Control.DeepSeq (NFData(..))
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as Get
import qualified Data.Binary.Put as Put
import Data.Hashable (Hashable(..))
import qualified Data.Map.Strict as Map
import Data.Text (Text)
import qualified Data.Text as Text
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
import ExchangeAlgebra.Accounting.Account.Jcci (JcciTitles)
import qualified ExchangeAlgebra.Accounting.Account.Jcci as J
import ExchangeAlgebra.Accounting.Account.Spec (AccountSemantics(..), AccountSpec(..))
import ExchangeAlgebra.Accounting.Account.Vocabulary (AccountVocabulary(..))
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Algebra.Base (BaseClass, Element(..), HatBase)

-- | A title of the JCCI chart, or one of the further grade 1 titles.
data JcciGrade1Titles
    = Shared JcciTitles
    | RepurchaseRights -- ^ 買戻権
    | ProductWarrantyExpenses -- ^ 商品保証費
    | PurchaseDiscounts -- ^ 仕入割引
    | SalesDiscounts -- ^ 売上割引
    | DerivativeAssets -- ^ デリバティブ資産
    | DerivativeLiabilities -- ^ デリバティブ負債
    | GainOnValuationOfDerivatives -- ^ デリバティブ評価益
    | LossOnValuationOfDerivatives -- ^ デリバティブ評価損
    | DeferredHedgeGainsAndLosses -- ^ 繰延ヘッジ損益
    | ReserveForTaxDeferredCompression -- ^ 圧縮積立金
    | DesignRights -- ^ 意匠権
    | AmortizationOfTrademarks -- ^ 商標権償却
    | AmortizationOfDesignRights -- ^ 意匠権償却
    | ImpairmentLoss -- ^ 減損損失
    | AccumulatedImpairmentLoss -- ^ 減損損失累計額
    | DeferredIncorporationCosts -- ^ 創立費(繰延資産)
    | DeferredBusinessCommencementCosts -- ^ 開業費(繰延資産)
    | DeferredDevelopmentCosts -- ^ 開発費(繰延資産)
    | DeferredStockIssuanceCosts -- ^ 株式交付費(繰延資産)
    | DeferredBondIssuanceCosts -- ^ 社債発行費(繰延資産)
    | AmortizationOfDeferredAssets -- ^ 繰延資産償却費
    | LeaseReceivables -- ^ リース債権
    | NetInvestmentInLeases -- ^ リース投資資産
    | AssetRetirementObligations -- ^ 資産除去債務
    | AccretionOfAssetRetirementObligations -- ^ 資産除去債務の時の経過による調整額
    | TreasuryStock -- ^ 自己株式
    | TreasuryShareSubscriptionRights -- ^ 自己新株予約権
    | BondsPayable -- ^ 社債
    | BondIssuanceCosts -- ^ 社債発行費
    | GainOnRedemptionOfBonds -- ^ 社債償還益
    | LossOnRedemptionOfBonds -- ^ 社債償還損
    | RightsToShares -- ^ 株式引受権
    | ShareSubscriptionRights -- ^ 新株予約権
    | ShareBasedCompensationExpenses -- ^ 株式報酬費用
    | GainOnStepAcquisition -- ^ 段階取得に係る差益
    | LossOnStepAcquisition -- ^ 段階取得に係る差損
    | EquityInLossesOfInvestee -- ^ 持分法による投資損失
    | AccumulatedRemeasurementsOfDefinedBenefitPlans -- ^ 退職給付に係る調整累計額
    | FinishedGoods -- ^ 製品
    | ManufacturingOverhead -- ^ 製造間接費
    | MaterialsAcquisitionOverhead -- ^ 材料副費
    | CostVariance -- ^ 原価差異
    | AllowanceForInventoryShrinkage -- ^ 棚卸減耗引当金
    | DeferredCostVariance -- ^ 繰延原価差額
    | RightOfUseAssets -- ^ 使用権資産
    | LeaseLiabilities -- ^ リース負債
    | AccumulatedDepreciationOfRightOfUseAssets -- ^ 使用権資産減価償却累計額
    deriving stock (Eq, Ord)

instance NFData JcciGrade1Titles where
    rnf title = title `seq` ()

-- | A shared title has the same hash as in t'JcciTitles'.
-- For a further title, hash its fixed wire code as an 'Int'.
instance Hashable JcciGrade1Titles where
    hashWithSalt salt (Shared title) = hashWithSalt salt title
    hashWithSalt salt title          = hashWithSalt salt (fromIntegral code :: Int)
      where
        (code, _, _) = grade1Entry title

-- | Each title has a fixed two-byte big-endian code. Further titles occupy
-- @0xC001@ through @0xC02F@. A shared title has the same bytes as in
-- t'JcciTitles'. Decoding an encoded title returns that title exactly.
-- Decoding fails for truncated input and for codes outside both charts.
instance Binary.Binary JcciGrade1Titles where
    put (Shared title) = Binary.put title
    put title          = Put.putWord16be code
      where
        (code, _, _) = grade1Entry title

    get = do
        code <- Get.lookAhead Get.getWord16be
        case Map.lookup code grade1TitlesByCode of
            Just title -> title <$ Get.skip 2
            Nothing    -> fromJcci <$> Binary.get

-- | A shared title is shown as in t'JcciTitles'.
instance Show JcciGrade1Titles where
    show (Shared title) = show title
    show title          = Text.unpack name
      where
        (_, name, _) = grade1Entry title

instance Element JcciGrade1Titles where
    wildcard = AnyJcciGrade1

instance BaseClass JcciGrade1Titles

instance ExBaseClass (HatBase JcciGrade1Titles) where
    type TitleOf (HatBase JcciGrade1Titles) = JcciGrade1Titles

-- | The specification and semantics of t'JcciTitles' are read from that chart,
-- so the two charts cannot disagree on a shared title.
instance AccountVocabulary JcciGrade1Titles where
    vocabSpec (Shared title) = vocabSpec title
    vocabSpec title = Just (fst (grade1Row title))
    vocabSemantics (Shared title) = vocabSemantics title
    vocabSemantics title = Just (snd (grade1Row title))
    vocabImpossibleBalanceSides =
        [(Shared title, side) | (title, side) <- vocabImpossibleBalanceSides]
        ++ [ (AccumulatedImpairmentLoss, Debit)
           , (AccumulatedDepreciationOfRightOfUseAssets, Debit)
           ]
    vocabSuspenseTitles = map Shared vocabSuspenseTitles
    vocabAdditionalClosingResidualTitles =
        map Shared vocabAdditionalClosingResidualTitles
        ++ [ManufacturingOverhead, MaterialsAcquisitionOverhead, CostVariance]
    vocabReciprocalPairs =
        [(Shared left, Shared right) | (left, right) <- vocabReciprocalPairs]
    closingTarget = Shared closingTarget

-- | Retrieve the metadata of a further grade 1 title.
-- Invariant: callers handle 'Shared' through the JCCI vocabulary before
-- calling this partial function. Passing a shared or unregistered title
-- raises an error.
grade1Row :: JcciGrade1Titles -> (AccountSpec, AccountSemantics)
grade1Row title = metadata
  where
    (_, _, metadata) = grade1Entry title

-- | Look up a further title's wire code, constructor name, and metadata.
-- Invariant: only further grade 1 titles reach this function, and each has an entry.
grade1Entry :: JcciGrade1Titles -> (Word16, Text, (AccountSpec, AccountSemantics))
grade1Entry title = case Map.lookup title grade1Entries of
    Just entry -> entry
    Nothing    -> error "JcciGrade1: grade 1 metadata requires a registered non-shared title"

-- | The inverse wire-code lookup for further grade 1 titles.
grade1TitlesByCode :: Map.Map Word16 JcciGrade1Titles
grade1TitlesByCode = Map.fromList
    [(code, title) | (title, (code, _, _)) <- Map.toList grade1Entries]

-- | The further titles and their permanent wire codes in declaration order.
grade1Entries :: Map.Map JcciGrade1Titles (Word16, Text, (AccountSpec, AccountSemantics))
grade1Entries = Map.fromList
    [ (RepurchaseRights, (0xC001, "RepurchaseRights",
        statementRow Assets Current Debit "Repurchase Rights" "買戻権"))
    , (ProductWarrantyExpenses, (0xC002, "ProductWarrantyExpenses",
        ( warrantySpec { asAliases = ["商品保証費", "製品保証費", "商品(製品)保証費"] }
        , warrantySemantics
        )))
    , (PurchaseDiscounts, (0xC003, "PurchaseDiscounts",
        statementRow Revenue Other Credit "Purchase Discounts" "仕入割引"))
    , (SalesDiscounts, (0xC004, "SalesDiscounts",
        describe " Sales discounts are deducted from sales."
        $ contraRow Revenue Other Debit "Sales Discounts" "売上割引"))
    , (DerivativeAssets, (0xC005, "DerivativeAssets",
        statementRow Assets Current Debit "Derivative Assets" "デリバティブ資産"))
    , (DerivativeLiabilities, (0xC006, "DerivativeLiabilities",
        statementRow Liability Current Credit "Derivative Liabilities" "デリバティブ負債"))
    , (GainOnValuationOfDerivatives, (0xC007, "GainOnValuationOfDerivatives",
        statementRow Revenue Other Credit "Gain On Valuation Of Derivatives" "デリバティブ評価益"))
    , (LossOnValuationOfDerivatives, (0xC008, "LossOnValuationOfDerivatives",
        statementRow Cost Other Debit "Loss On Valuation Of Derivatives" "デリバティブ評価損"))
    , (DeferredHedgeGainsAndLosses, (0xC009, "DeferredHedgeGainsAndLosses",
        withVariableHomeSide
        $ statementRow Equity Other Credit "Deferred Hedge Gains And Losses" "繰延ヘッジ損益"))
    , (ReserveForTaxDeferredCompression, (0xC00A, "ReserveForTaxDeferredCompression",
        statementRow Equity Other Credit "Reserve For Tax Deferred Compression" "圧縮積立金"))
    , (DesignRights, (0xC00B, "DesignRights",
        statementRow Assets Fixed Debit "Design Rights" "意匠権"))
    , (AmortizationOfTrademarks, (0xC00C, "AmortizationOfTrademarks",
        statementRow Cost Other Debit "Amortization Of Trademarks" "商標権償却"))
    , (AmortizationOfDesignRights, (0xC00D, "AmortizationOfDesignRights",
        statementRow Cost Other Debit "Amortization Of Design Rights" "意匠権償却"))
    , (ImpairmentLoss, (0xC00E, "ImpairmentLoss",
        statementRow Cost Other Debit "Impairment Loss" "減損損失"))
    , (AccumulatedImpairmentLoss, (0xC00F, "AccumulatedImpairmentLoss",
        contraRow Assets Fixed Credit "Accumulated Impairment Loss" "減損損失累計額"))
    , (DeferredIncorporationCosts, (0xC010, "DeferredIncorporationCosts",
        statementRow Assets Other Debit "Deferred Incorporation Costs" "創立費(繰延資産)"))
    , (DeferredBusinessCommencementCosts, (0xC011, "DeferredBusinessCommencementCosts",
        statementRow Assets Other Debit "Deferred Business Commencement Costs" "開業費(繰延資産)"))
    , (DeferredDevelopmentCosts, (0xC012, "DeferredDevelopmentCosts",
        statementRow Assets Other Debit "Deferred Development Costs" "開発費(繰延資産)"))
    , (DeferredStockIssuanceCosts, (0xC013, "DeferredStockIssuanceCosts",
        statementRow Assets Other Debit "Deferred Stock Issuance Costs" "株式交付費(繰延資産)"))
    , (DeferredBondIssuanceCosts, (0xC014, "DeferredBondIssuanceCosts",
        statementRow Assets Other Debit "Deferred Bond Issuance Costs" "社債発行費(繰延資産)"))
    , (AmortizationOfDeferredAssets, (0xC015, "AmortizationOfDeferredAssets",
        statementRow Cost Other Debit "Amortization Of Deferred Assets" "繰延資産償却費"))
    , (LeaseReceivables, (0xC016, "LeaseReceivables",
        describe fixedClassification
        $ statementRow Assets Fixed Debit "Lease Receivables" "リース債権"))
    , (NetInvestmentInLeases, (0xC017, "NetInvestmentInLeases",
        describe fixedClassification
        $ statementRow Assets Fixed Debit "Net Investment In Leases" "リース投資資産"))
    , (AssetRetirementObligations, (0xC018, "AssetRetirementObligations",
        describe fixedClassification
        $ statementRow Liability Fixed Credit "Asset Retirement Obligations" "資産除去債務"))
    , (AccretionOfAssetRetirementObligations, (0xC019, "AccretionOfAssetRetirementObligations",
        statementRow Cost Other Debit
            "Accretion Of Asset Retirement Obligations" "資産除去債務の時の経過による調整額"))
    , (TreasuryStock, (0xC01A, "TreasuryStock",
        contraRow Equity Other Debit "Treasury Stock" "自己株式"))
    , (TreasuryShareSubscriptionRights, (0xC01B, "TreasuryShareSubscriptionRights",
        contraRow Equity Other Debit "Treasury Share Subscription Rights" "自己新株予約権"))
    , (BondsPayable, (0xC01C, "BondsPayable",
        describe fixedClassification
        $ statementRow Liability Fixed Credit "Bonds Payable" "社債"))
    , (BondIssuanceCosts, (0xC01D, "BondIssuanceCosts",
        statementRow Cost Other Debit "Bond Issuance Costs" "社債発行費"))
    , (GainOnRedemptionOfBonds, (0xC01E, "GainOnRedemptionOfBonds",
        statementRow Revenue Other Credit "Gain On Redemption Of Bonds" "社債償還益"))
    , (LossOnRedemptionOfBonds, (0xC01F, "LossOnRedemptionOfBonds",
        statementRow Cost Other Debit "Loss On Redemption Of Bonds" "社債償還損"))
    , (RightsToShares, (0xC020, "RightsToShares",
        statementRow Equity Other Credit "Rights To Shares" "株式引受権"))
    , (ShareSubscriptionRights, (0xC021, "ShareSubscriptionRights",
        statementRow Equity Other Credit "Share Subscription Rights" "新株予約権"))
    , (ShareBasedCompensationExpenses, (0xC022, "ShareBasedCompensationExpenses",
        statementRow Cost Other Debit "Share Based Compensation Expenses" "株式報酬費用"))
    , (GainOnStepAcquisition, (0xC023, "GainOnStepAcquisition",
        consolidationRow
        $ statementRow Revenue Other Credit "Gain On Step Acquisition" "段階取得に係る差益"))
    , (LossOnStepAcquisition, (0xC024, "LossOnStepAcquisition",
        consolidationRow
        $ statementRow Cost Other Debit "Loss On Step Acquisition" "段階取得に係る差損"))
    , (EquityInLossesOfInvestee, (0xC025, "EquityInLossesOfInvestee",
        consolidationRow
        $ statementRow Cost Other Debit "Equity In Losses Of Investee" "持分法による投資損失"))
    , (AccumulatedRemeasurementsOfDefinedBenefitPlans,
        (0xC026, "AccumulatedRemeasurementsOfDefinedBenefitPlans",
        consolidationRow
        $ withVariableHomeSide
        $ statementRow Equity Other Credit
            "Accumulated Remeasurements Of Defined Benefit Plans" "退職給付に係る調整累計額"))
    , (FinishedGoods, (0xC027, "FinishedGoods",
        statementRow Assets Current Debit "Finished Goods" "製品"))
    , (ManufacturingOverhead, (0xC028, "ManufacturingOverhead",
        controlRow (FixedHomeSide Debit) "Manufacturing Overhead" "製造間接費"))
    , (MaterialsAcquisitionOverhead, (0xC029, "MaterialsAcquisitionOverhead",
        controlRow (FixedHomeSide Debit) "Materials Acquisition Overhead" "材料副費"))
    , (CostVariance, (0xC02A, "CostVariance",
        controlRow ContextDependentHomeSide "Cost Variance" "原価差異"))
    , (AllowanceForInventoryShrinkage, (0xC02B, "AllowanceForInventoryShrinkage",
        contraRow Assets Current Credit "Allowance For Inventory Shrinkage" "棚卸減耗引当金"))
    , (DeferredCostVariance, (0xC02C, "DeferredCostVariance",
        describe " A debit balance is an asset and a credit balance is a liability."
        ( varianceSpec
        , varianceSemantics { asemDivisionSemantics    = DirectionEncoding Assets
                            , asemHomeSideSemantics    = ContextDependentHomeSide
                            , asemReportingEligibility = ContextualPresentation
                            }
        )))
    , (RightOfUseAssets, (0xC02D, "RightOfUseAssets",
        statementRow Assets Fixed Debit "Right Of Use Assets" "使用権資産"))
    , (LeaseLiabilities, (0xC02E, "LeaseLiabilities",
        describe fixedClassification
        $ statementRow Liability Fixed Credit "Lease liabilities (ASBJ Statement No. 34)"
            "リース負債"))
    , (AccumulatedDepreciationOfRightOfUseAssets,
        (0xC02F, "AccumulatedDepreciationOfRightOfUseAssets",
        contraRow Assets Fixed Credit "Accumulated Depreciation Of Right Of Use Assets"
            "使用権資産減価償却累計額"))
    ]
  where
    (warrantySpec, warrantySemantics) =
        statementRow Cost Other Debit "Product Warranty Expenses" "商品保証費"
    (varianceSpec, varianceSemantics) =
        statementRow Assets Current Debit "Deferred Cost Variance" "繰延原価差額"
    fixedClassification =
        " The default classification is fixed. Portions due within one year or in the operating"
        <> " cycle are not separated automatically."

-- | Define an ordinary statement account with its default Japanese alias.
statementRow :: AccountDivision
             -> FixedCurrent
             -> Side
             -> Text
             -> Text
             -> (AccountSpec, AccountSemantics)
statementRow division maturity side name label =
    ( AccountSpec
        { asDivision     = division
        , asClosing      = CloseByDivision
        , asIsContra     = False
        , asFixedCurrent = maturity
        , asNameEn       = name
        , asNameJa       = label
        , asLabelJa      = label
        , asDescription  = name <> " (" <> label <> ")."
        , asAliases      = [label]
        }
    , AccountSemantics
        { asemRoles                = [OrdinaryAccount]
        , asemPostingCapability    = OrdinaryPosting
        , asemDivisionSemantics    = StatementDivision division
        , asemHomeSideSemantics    = FixedHomeSide side
        , asemReportingEligibility = StatementEligible
        }
    )

-- | Define a statement account that offsets other accounts in its division.
contraRow :: AccountDivision
          -> FixedCurrent
          -> Side
          -> Text
          -> Text
          -> (AccountSpec, AccountSemantics)
contraRow division maturity side name label =
    ( spec { asIsContra = True }
    , semantics { asemRoles = [OrdinaryAccount, ContraAccount] }
    )
  where
    (spec, semantics) = statementRow division maturity side name label

-- | Define an industrial control account that requires a separate settlement.
controlRow :: HomeSideSemantics -> Text -> Text -> (AccountSpec, AccountSemantics)
controlRow homeSide name label =
    ( spec { asClosing = NoClose }
    , AccountSemantics
        { asemRoles                = [SuspenseOrClearingAccount]
        , asemPostingCapability    = OrdinaryPosting
        , asemDivisionSemantics    = BookkeepingControlClass Cost
        , asemHomeSideSemantics    = homeSide
        , asemReportingEligibility = NotPresented
        }
    )
  where
    (spec, _) = statementRow Cost Other Debit name label

-- | Allow a title only in a consolidation worksheet.
consolidationRow :: (AccountSpec, AccountSemantics) -> (AccountSpec, AccountSemantics)
consolidationRow (spec, semantics) =
    ( spec
    , semantics { asemPostingCapability    = ConsolidationOnly
                , asemReportingEligibility = ContextualPresentation
                }
    )

-- | Record that the account can have a normal balance on either side.
withVariableHomeSide :: (AccountSpec, AccountSemantics) -> (AccountSpec, AccountSemantics)
withVariableHomeSide (spec, semantics) =
    (spec, semantics { asemHomeSideSemantics = ContextDependentHomeSide })

-- | Append account-specific guidance to the standard bilingual description.
describe :: Text -> (AccountSpec, AccountSemantics) -> (AccountSpec, AccountSemantics)
describe suffix (spec, semantics) =
    (spec { asDescription = asDescription spec <> suffix }, semantics)

-- | Embed a title of the JCCI chart. 'J.AnyJcci' becomes 'AnyJcciGrade1'.
fromJcci :: JcciTitles -> JcciGrade1Titles
fromJcci = Shared

-- | Return the title in the JCCI chart, or 'Nothing' for a further grade 1 title.
-- @toJcci (fromJcci title) == Just title@.
toJcci :: JcciGrade1Titles -> Maybe JcciTitles
toJcci (Shared title) = Just title
toJcci _ = Nothing

-- | The wildcard of this chart.
pattern AnyJcciGrade1 :: JcciGrade1Titles
pattern AnyJcciGrade1 = Shared J.AnyJcci

-- | Titles shared with t'JcciTitles', in the same order.
pattern Cash
    , Deposits
    , CurrentDeposits
    , Securities
    , InvestmentSecurities
    , InvestmentInAssociate
    , LongTermNationalBonds
    , ShortTermNationalBonds
    , Products
    , Machinery
    , Building
    , Vehicle
    , StockInvestment
    , EquipmentInvestment
    , LongTermLoansReceivable
    , AccountsReceivable
    , ShortTermLoansReceivable
    , Gold
    , CapitalStock
    , RetainedEarnings
    , LongTermLoansPayable
    , ShortTermLoansPayable
    , LoansPayable
    , LongTermNationalBondsPayable
    , ShortTermNationalBondsPayable
    , Depreciation
    , AmortizationExpense
    , SalesCost
    , BusinessTrip
    , UtilitiesExpense
    , RentExpense
    , AdvertisingExpense
    , DeliveryExpenses
    , SuppliesExpenses
    , MiscellaneousExpenses
    , WageExpenditure
    , InterestExpense
    , TaxesExpense
    , Purchases
    , NetIncome
    , NationalBondInterestEarned
    , DepositInterestEarned
    , GrossProfit
    , OrdinaryProfit
    , InterestEarned
    , ReceiptFee
    , RentalIncome
    , Sales
    , EquityInEarningsOfInvestee
    , NetLoss
    , PettyCash
    , NotesReceivable
    , ElectronicallyRecordedReceivable
    , CreditCardReceivable
    , NotesLoansReceivable
    , MerchandiseInventory
    , AdvancesPaid
    , PrepaidExpenses
    , AccruedRevenue
    , OtherReceivables
    , PaymentsOnBehalf
    , SuspensePayments
    , ConsumptionTaxPaid
    , PrepaidCorporateIncomeTaxes
    , Land
    , Fixtures
    , Patent
    , Trademark
    , Software
    , CashOverShort
    , AccountsPayable
    , NotesPayable
    , ElectronicallyRecordedObligations
    , NotesLoansPayable
    , BankOverdraft
    , AdvancesReceived
    , UnearnedRevenue
    , AccruedExpenses
    , OtherPayables
    , DepositsReceived
    , SuspenseReceipts
    , ConsumptionTaxReceived
    , AccruedConsumptionTax
    , AccruedCorporateIncomeTaxes
    , UnpaidDividends
    , AllowanceForDoubtfulAccounts
    , AccumulatedDepreciation
    , LegalRetainedEarnings
    , CumulativeTranslationAdjustment
    , ProvisionForDoubtfulAccounts
    , BadDebtLoss
    , LossOnSalesOfFixedAssets
    , LossOnSalesOfNotesReceivable
    , PaymentFees
    , MiscellaneousLoss
    , CorporateIncomeTaxes
    , CommunicationExpenses
    , GainOnSalesOfFixedAssets
    , RecoveryOfBadDebts
    , MiscellaneousIncome
    , ReversalOfAllowanceForDoubtfulAccounts
    , TimeDeposits
    , LoansReceivable
    , GiftCertificatesReceived
    , SecurityDepositsPaid
    , SuppliesOnHand
    , ContractAssets
    , IncomeTaxesRefundReceivable
    , WorkInProcess
    , DeferredTaxAssets
    , LeasedAssets
    , ToolsAndInstruments
    , ConstructionInProgress
    , Goodwill
    , SoftwareInProgress
    , LongTermPrepaidExpenses
    , DishonoredNotesReceivable
    , PrepaidPensionCost
    , NetDefinedBenefitAsset
    , DepositsInSpecialAccounts
    , Structures
    , LeaseholdRights
    , NonOperatingNotesReceivable
    , NonOperatingElectronicallyRecordedReceivable
    , RefundLiabilities
    , NonOperatingNotesPayable
    , NonOperatingElectronicallyRecordedObligations
    , BonusesPayable
    , AllowanceForRepairs
    , AllowanceForProductWarranties
    , AllowanceForBonuses
    , DeferredTaxLiabilities
    , LeaseObligations
    , GuaranteeDepositsReceived
    , AllowanceForRetirementBenefits
    , LongTermOtherPayables
    , NetDefinedBenefitLiability
    , StockSubscriptionDeposits
    , LegalCapitalSurplus
    , OtherCapitalSurplus
    , DividendEqualizationReserve
    , RepairFundReserve
    , ConstructionFundReserve
    , GeneralReserve
    , ValuationDifferenceOnOtherSecurities
    , NonControllingInterests
    , CapitalSurplus
    , EarnedSurplus
    , ServiceRevenue
    , OperatingRevenue
    , GainOnSalesOfSecurities
    , GainOnValuationOfSecurities
    , DividendsReceived
    , InterestOnSecurities
    , GainOnSalesOfInvestmentSecurities
    , InsuranceGain
    , GainOnBargainPurchase
    , ReversalOfAllowanceForRepairs
    , ReversalOfAllowanceForProductWarranties
    , GainOnDonationOfFixedAssets
    , GainOnNationalSubsidies
    , GainOnConstructionGrants
    , LandRentReceived
    , SalesRebates
    , CostOfServices
    , OperatingExpenses
    , InventoryShrinkageLoss
    , LossOnValuationOfMerchandise
    , Bonuses
    , RetirementBenefitExpenses
    , ProvisionForRepairs
    , ProvisionForBonuses
    , ProvisionForProductWarranties
    , ResearchAndDevelopmentExpenses
    , AmortizationOfGoodwill
    , AmortizationOfSoftware
    , AmortizationOfPatents
    , LeaseExpenses
    , IncorporationExpenses
    , StockIssuanceCosts
    , BusinessCommencementExpenses
    , DevelopmentExpenses
    , LossOnSalesOfElectronicallyRecordedReceivables
    , LossOnSalesOfReceivables
    , LossOnSalesOfSecurities
    , LossOnValuationOfSecurities
    , LossOnSalesOfInvestmentSecurities
    , LossOnFire
    , LossOnRetirementOfFixedAssets
    , LossOnReductionOfFixedAssets
    , AdditionalIncomeTaxesForPriorPeriods
    , RefundOfIncomeTaxes
    , PurchaseRebates
    , WelfareExpenses
    , MaintenanceExpenses
    , StatutoryWelfareExpenses
    , LandRentPaid
    , InsuranceExpense
    , RepairsExpense
    , StorageExpenses
    , MembershipFees
    , IncomeSummary
    , SuspenseAccount
    , ForeignExchangeGains
    , ForeignExchangeLosses
    , ContraAccountForGuaranteeObligations
    , GuaranteeObligations
    , IncomeTaxesAdjustment
    , BranchCurrentAccount
    , HeadOfficeCurrentAccount
    , NetIncomeAttributableToNCI
    , NetLossAttributableToNCI
    , TradingSecurities
    , HeldToMaturityBonds
    , SubsidiaryStocks
    , AffiliateStocks
    , AvailableForSaleSecurities
    , ConsumptionTaxRefundReceivable
    , PropertyTaxPayable
    , DepositsReceivedFromOfficers
    , EntertainmentExpenses
    , MeetingExpenses
    , NewspaperBooksExpenses
    , RawMaterials
    , GoodsInTransit
    , SalesAllowances
    , PurchaseAllowances
    , ReversalOfAllowanceForBonuses
    , DirectorsCompensations
    , LossOnAbandonmentOfInventories
    :: JcciGrade1Titles
pattern Cash = Shared J.Cash
pattern Deposits = Shared J.Deposits
pattern CurrentDeposits = Shared J.CurrentDeposits
pattern Securities = Shared J.Securities
pattern InvestmentSecurities = Shared J.InvestmentSecurities
pattern InvestmentInAssociate = Shared J.InvestmentInAssociate
pattern LongTermNationalBonds = Shared J.LongTermNationalBonds
pattern ShortTermNationalBonds = Shared J.ShortTermNationalBonds
pattern Products = Shared J.Products
pattern Machinery = Shared J.Machinery
pattern Building = Shared J.Building
pattern Vehicle = Shared J.Vehicle
pattern StockInvestment = Shared J.StockInvestment
pattern EquipmentInvestment = Shared J.EquipmentInvestment
pattern LongTermLoansReceivable = Shared J.LongTermLoansReceivable
pattern AccountsReceivable = Shared J.AccountsReceivable
pattern ShortTermLoansReceivable = Shared J.ShortTermLoansReceivable
pattern Gold = Shared J.Gold
pattern CapitalStock = Shared J.CapitalStock
pattern RetainedEarnings = Shared J.RetainedEarnings
pattern LongTermLoansPayable = Shared J.LongTermLoansPayable
pattern ShortTermLoansPayable = Shared J.ShortTermLoansPayable
pattern LoansPayable = Shared J.LoansPayable
pattern LongTermNationalBondsPayable = Shared J.LongTermNationalBondsPayable
pattern ShortTermNationalBondsPayable = Shared J.ShortTermNationalBondsPayable
pattern Depreciation = Shared J.Depreciation
pattern AmortizationExpense = Shared J.AmortizationExpense
pattern SalesCost = Shared J.SalesCost
pattern BusinessTrip = Shared J.BusinessTrip
pattern UtilitiesExpense = Shared J.UtilitiesExpense
pattern RentExpense = Shared J.RentExpense
pattern AdvertisingExpense = Shared J.AdvertisingExpense
pattern DeliveryExpenses = Shared J.DeliveryExpenses
pattern SuppliesExpenses = Shared J.SuppliesExpenses
pattern MiscellaneousExpenses = Shared J.MiscellaneousExpenses
pattern WageExpenditure = Shared J.WageExpenditure
pattern InterestExpense = Shared J.InterestExpense
pattern TaxesExpense = Shared J.TaxesExpense
pattern Purchases = Shared J.Purchases
pattern NetIncome = Shared J.NetIncome
pattern NationalBondInterestEarned = Shared J.NationalBondInterestEarned
pattern DepositInterestEarned = Shared J.DepositInterestEarned
pattern GrossProfit = Shared J.GrossProfit
pattern OrdinaryProfit = Shared J.OrdinaryProfit
pattern InterestEarned = Shared J.InterestEarned
pattern ReceiptFee = Shared J.ReceiptFee
pattern RentalIncome = Shared J.RentalIncome
pattern Sales = Shared J.Sales
pattern EquityInEarningsOfInvestee = Shared J.EquityInEarningsOfInvestee
pattern NetLoss = Shared J.NetLoss
pattern PettyCash = Shared J.PettyCash
pattern NotesReceivable = Shared J.NotesReceivable
pattern ElectronicallyRecordedReceivable = Shared J.ElectronicallyRecordedReceivable
pattern CreditCardReceivable = Shared J.CreditCardReceivable
pattern NotesLoansReceivable = Shared J.NotesLoansReceivable
pattern MerchandiseInventory = Shared J.MerchandiseInventory
pattern AdvancesPaid = Shared J.AdvancesPaid
pattern PrepaidExpenses = Shared J.PrepaidExpenses
pattern AccruedRevenue = Shared J.AccruedRevenue
pattern OtherReceivables = Shared J.OtherReceivables
pattern PaymentsOnBehalf = Shared J.PaymentsOnBehalf
pattern SuspensePayments = Shared J.SuspensePayments
pattern ConsumptionTaxPaid = Shared J.ConsumptionTaxPaid
pattern PrepaidCorporateIncomeTaxes = Shared J.PrepaidCorporateIncomeTaxes
pattern Land = Shared J.Land
pattern Fixtures = Shared J.Fixtures
pattern Patent = Shared J.Patent
pattern Trademark = Shared J.Trademark
pattern Software = Shared J.Software
pattern CashOverShort = Shared J.CashOverShort
pattern AccountsPayable = Shared J.AccountsPayable
pattern NotesPayable = Shared J.NotesPayable
pattern ElectronicallyRecordedObligations = Shared J.ElectronicallyRecordedObligations
pattern NotesLoansPayable = Shared J.NotesLoansPayable
pattern BankOverdraft = Shared J.BankOverdraft
pattern AdvancesReceived = Shared J.AdvancesReceived
pattern UnearnedRevenue = Shared J.UnearnedRevenue
pattern AccruedExpenses = Shared J.AccruedExpenses
pattern OtherPayables = Shared J.OtherPayables
pattern DepositsReceived = Shared J.DepositsReceived
pattern SuspenseReceipts = Shared J.SuspenseReceipts
pattern ConsumptionTaxReceived = Shared J.ConsumptionTaxReceived
pattern AccruedConsumptionTax = Shared J.AccruedConsumptionTax
pattern AccruedCorporateIncomeTaxes = Shared J.AccruedCorporateIncomeTaxes
pattern UnpaidDividends = Shared J.UnpaidDividends
pattern AllowanceForDoubtfulAccounts = Shared J.AllowanceForDoubtfulAccounts
pattern AccumulatedDepreciation = Shared J.AccumulatedDepreciation
pattern LegalRetainedEarnings = Shared J.LegalRetainedEarnings
pattern CumulativeTranslationAdjustment = Shared J.CumulativeTranslationAdjustment
pattern ProvisionForDoubtfulAccounts = Shared J.ProvisionForDoubtfulAccounts
pattern BadDebtLoss = Shared J.BadDebtLoss
pattern LossOnSalesOfFixedAssets = Shared J.LossOnSalesOfFixedAssets
pattern LossOnSalesOfNotesReceivable = Shared J.LossOnSalesOfNotesReceivable
pattern PaymentFees = Shared J.PaymentFees
pattern MiscellaneousLoss = Shared J.MiscellaneousLoss
pattern CorporateIncomeTaxes = Shared J.CorporateIncomeTaxes
pattern CommunicationExpenses = Shared J.CommunicationExpenses
pattern GainOnSalesOfFixedAssets = Shared J.GainOnSalesOfFixedAssets
pattern RecoveryOfBadDebts = Shared J.RecoveryOfBadDebts
pattern MiscellaneousIncome = Shared J.MiscellaneousIncome
pattern ReversalOfAllowanceForDoubtfulAccounts = Shared J.ReversalOfAllowanceForDoubtfulAccounts
pattern TimeDeposits = Shared J.TimeDeposits
pattern LoansReceivable = Shared J.LoansReceivable
pattern GiftCertificatesReceived = Shared J.GiftCertificatesReceived
pattern SecurityDepositsPaid = Shared J.SecurityDepositsPaid
pattern SuppliesOnHand = Shared J.SuppliesOnHand
pattern ContractAssets = Shared J.ContractAssets
pattern IncomeTaxesRefundReceivable = Shared J.IncomeTaxesRefundReceivable
pattern WorkInProcess = Shared J.WorkInProcess
pattern DeferredTaxAssets = Shared J.DeferredTaxAssets
pattern LeasedAssets = Shared J.LeasedAssets
pattern ToolsAndInstruments = Shared J.ToolsAndInstruments
pattern ConstructionInProgress = Shared J.ConstructionInProgress
pattern Goodwill = Shared J.Goodwill
pattern SoftwareInProgress = Shared J.SoftwareInProgress
pattern LongTermPrepaidExpenses = Shared J.LongTermPrepaidExpenses
pattern DishonoredNotesReceivable = Shared J.DishonoredNotesReceivable
pattern PrepaidPensionCost = Shared J.PrepaidPensionCost
pattern NetDefinedBenefitAsset = Shared J.NetDefinedBenefitAsset
pattern DepositsInSpecialAccounts = Shared J.DepositsInSpecialAccounts
pattern Structures = Shared J.Structures
pattern LeaseholdRights = Shared J.LeaseholdRights
pattern NonOperatingNotesReceivable = Shared J.NonOperatingNotesReceivable
pattern NonOperatingElectronicallyRecordedReceivable = Shared J.NonOperatingElectronicallyRecordedReceivable
pattern RefundLiabilities = Shared J.RefundLiabilities
pattern NonOperatingNotesPayable = Shared J.NonOperatingNotesPayable
pattern NonOperatingElectronicallyRecordedObligations = Shared J.NonOperatingElectronicallyRecordedObligations
pattern BonusesPayable = Shared J.BonusesPayable
pattern AllowanceForRepairs = Shared J.AllowanceForRepairs
pattern AllowanceForProductWarranties = Shared J.AllowanceForProductWarranties
pattern AllowanceForBonuses = Shared J.AllowanceForBonuses
pattern DeferredTaxLiabilities = Shared J.DeferredTaxLiabilities
pattern LeaseObligations = Shared J.LeaseObligations
pattern GuaranteeDepositsReceived = Shared J.GuaranteeDepositsReceived
pattern AllowanceForRetirementBenefits = Shared J.AllowanceForRetirementBenefits
pattern LongTermOtherPayables = Shared J.LongTermOtherPayables
pattern NetDefinedBenefitLiability = Shared J.NetDefinedBenefitLiability
pattern StockSubscriptionDeposits = Shared J.StockSubscriptionDeposits
pattern LegalCapitalSurplus = Shared J.LegalCapitalSurplus
pattern OtherCapitalSurplus = Shared J.OtherCapitalSurplus
pattern DividendEqualizationReserve = Shared J.DividendEqualizationReserve
pattern RepairFundReserve = Shared J.RepairFundReserve
pattern ConstructionFundReserve = Shared J.ConstructionFundReserve
pattern GeneralReserve = Shared J.GeneralReserve
pattern ValuationDifferenceOnOtherSecurities = Shared J.ValuationDifferenceOnOtherSecurities
pattern NonControllingInterests = Shared J.NonControllingInterests
pattern CapitalSurplus = Shared J.CapitalSurplus
pattern EarnedSurplus = Shared J.EarnedSurplus
pattern ServiceRevenue = Shared J.ServiceRevenue
pattern OperatingRevenue = Shared J.OperatingRevenue
pattern GainOnSalesOfSecurities = Shared J.GainOnSalesOfSecurities
pattern GainOnValuationOfSecurities = Shared J.GainOnValuationOfSecurities
pattern DividendsReceived = Shared J.DividendsReceived
pattern InterestOnSecurities = Shared J.InterestOnSecurities
pattern GainOnSalesOfInvestmentSecurities = Shared J.GainOnSalesOfInvestmentSecurities
pattern InsuranceGain = Shared J.InsuranceGain
pattern GainOnBargainPurchase = Shared J.GainOnBargainPurchase
pattern ReversalOfAllowanceForRepairs = Shared J.ReversalOfAllowanceForRepairs
pattern ReversalOfAllowanceForProductWarranties = Shared J.ReversalOfAllowanceForProductWarranties
pattern GainOnDonationOfFixedAssets = Shared J.GainOnDonationOfFixedAssets
pattern GainOnNationalSubsidies = Shared J.GainOnNationalSubsidies
pattern GainOnConstructionGrants = Shared J.GainOnConstructionGrants
pattern LandRentReceived = Shared J.LandRentReceived
pattern SalesRebates = Shared J.SalesRebates
pattern CostOfServices = Shared J.CostOfServices
pattern OperatingExpenses = Shared J.OperatingExpenses
pattern InventoryShrinkageLoss = Shared J.InventoryShrinkageLoss
pattern LossOnValuationOfMerchandise = Shared J.LossOnValuationOfMerchandise
pattern Bonuses = Shared J.Bonuses
pattern RetirementBenefitExpenses = Shared J.RetirementBenefitExpenses
pattern ProvisionForRepairs = Shared J.ProvisionForRepairs
pattern ProvisionForBonuses = Shared J.ProvisionForBonuses
pattern ProvisionForProductWarranties = Shared J.ProvisionForProductWarranties
pattern ResearchAndDevelopmentExpenses = Shared J.ResearchAndDevelopmentExpenses
pattern AmortizationOfGoodwill = Shared J.AmortizationOfGoodwill
pattern AmortizationOfSoftware = Shared J.AmortizationOfSoftware
pattern AmortizationOfPatents = Shared J.AmortizationOfPatents
pattern LeaseExpenses = Shared J.LeaseExpenses
pattern IncorporationExpenses = Shared J.IncorporationExpenses
pattern StockIssuanceCosts = Shared J.StockIssuanceCosts
pattern BusinessCommencementExpenses = Shared J.BusinessCommencementExpenses
pattern DevelopmentExpenses = Shared J.DevelopmentExpenses
pattern LossOnSalesOfElectronicallyRecordedReceivables = Shared J.LossOnSalesOfElectronicallyRecordedReceivables
pattern LossOnSalesOfReceivables = Shared J.LossOnSalesOfReceivables
pattern LossOnSalesOfSecurities = Shared J.LossOnSalesOfSecurities
pattern LossOnValuationOfSecurities = Shared J.LossOnValuationOfSecurities
pattern LossOnSalesOfInvestmentSecurities = Shared J.LossOnSalesOfInvestmentSecurities
pattern LossOnFire = Shared J.LossOnFire
pattern LossOnRetirementOfFixedAssets = Shared J.LossOnRetirementOfFixedAssets
pattern LossOnReductionOfFixedAssets = Shared J.LossOnReductionOfFixedAssets
pattern AdditionalIncomeTaxesForPriorPeriods = Shared J.AdditionalIncomeTaxesForPriorPeriods
pattern RefundOfIncomeTaxes = Shared J.RefundOfIncomeTaxes
pattern PurchaseRebates = Shared J.PurchaseRebates
pattern WelfareExpenses = Shared J.WelfareExpenses
pattern MaintenanceExpenses = Shared J.MaintenanceExpenses
pattern StatutoryWelfareExpenses = Shared J.StatutoryWelfareExpenses
pattern LandRentPaid = Shared J.LandRentPaid
pattern InsuranceExpense = Shared J.InsuranceExpense
pattern RepairsExpense = Shared J.RepairsExpense
pattern StorageExpenses = Shared J.StorageExpenses
pattern MembershipFees = Shared J.MembershipFees
pattern IncomeSummary = Shared J.IncomeSummary
pattern SuspenseAccount = Shared J.SuspenseAccount
pattern ForeignExchangeGains = Shared J.ForeignExchangeGains
pattern ForeignExchangeLosses = Shared J.ForeignExchangeLosses
pattern ContraAccountForGuaranteeObligations = Shared J.ContraAccountForGuaranteeObligations
pattern GuaranteeObligations = Shared J.GuaranteeObligations
pattern IncomeTaxesAdjustment = Shared J.IncomeTaxesAdjustment
pattern BranchCurrentAccount = Shared J.BranchCurrentAccount
pattern HeadOfficeCurrentAccount = Shared J.HeadOfficeCurrentAccount
pattern NetIncomeAttributableToNCI = Shared J.NetIncomeAttributableToNCI
pattern NetLossAttributableToNCI = Shared J.NetLossAttributableToNCI
pattern TradingSecurities = Shared J.TradingSecurities
pattern HeldToMaturityBonds = Shared J.HeldToMaturityBonds
pattern SubsidiaryStocks = Shared J.SubsidiaryStocks
pattern AffiliateStocks = Shared J.AffiliateStocks
pattern AvailableForSaleSecurities = Shared J.AvailableForSaleSecurities
pattern ConsumptionTaxRefundReceivable = Shared J.ConsumptionTaxRefundReceivable
pattern PropertyTaxPayable = Shared J.PropertyTaxPayable
pattern DepositsReceivedFromOfficers = Shared J.DepositsReceivedFromOfficers
pattern EntertainmentExpenses = Shared J.EntertainmentExpenses
pattern MeetingExpenses = Shared J.MeetingExpenses
pattern NewspaperBooksExpenses = Shared J.NewspaperBooksExpenses
pattern RawMaterials = Shared J.RawMaterials
pattern GoodsInTransit = Shared J.GoodsInTransit
pattern SalesAllowances = Shared J.SalesAllowances
pattern PurchaseAllowances = Shared J.PurchaseAllowances
pattern ReversalOfAllowanceForBonuses = Shared J.ReversalOfAllowanceForBonuses
pattern DirectorsCompensations = Shared J.DirectorsCompensations
pattern LossOnAbandonmentOfInventories = Shared J.LossOnAbandonmentOfInventories

{-# COMPLETE AnyJcciGrade1
    , Cash
    , Deposits
    , CurrentDeposits
    , Securities
    , InvestmentSecurities
    , InvestmentInAssociate
    , LongTermNationalBonds
    , ShortTermNationalBonds
    , Products
    , Machinery
    , Building
    , Vehicle
    , StockInvestment
    , EquipmentInvestment
    , LongTermLoansReceivable
    , AccountsReceivable
    , ShortTermLoansReceivable
    , Gold
    , CapitalStock
    , RetainedEarnings
    , LongTermLoansPayable
    , ShortTermLoansPayable
    , LoansPayable
    , LongTermNationalBondsPayable
    , ShortTermNationalBondsPayable
    , Depreciation
    , AmortizationExpense
    , SalesCost
    , BusinessTrip
    , UtilitiesExpense
    , RentExpense
    , AdvertisingExpense
    , DeliveryExpenses
    , SuppliesExpenses
    , MiscellaneousExpenses
    , WageExpenditure
    , InterestExpense
    , TaxesExpense
    , Purchases
    , NetIncome
    , NationalBondInterestEarned
    , DepositInterestEarned
    , GrossProfit
    , OrdinaryProfit
    , InterestEarned
    , ReceiptFee
    , RentalIncome
    , Sales
    , EquityInEarningsOfInvestee
    , NetLoss
    , PettyCash
    , NotesReceivable
    , ElectronicallyRecordedReceivable
    , CreditCardReceivable
    , NotesLoansReceivable
    , MerchandiseInventory
    , AdvancesPaid
    , PrepaidExpenses
    , AccruedRevenue
    , OtherReceivables
    , PaymentsOnBehalf
    , SuspensePayments
    , ConsumptionTaxPaid
    , PrepaidCorporateIncomeTaxes
    , Land
    , Fixtures
    , Patent
    , Trademark
    , Software
    , CashOverShort
    , AccountsPayable
    , NotesPayable
    , ElectronicallyRecordedObligations
    , NotesLoansPayable
    , BankOverdraft
    , AdvancesReceived
    , UnearnedRevenue
    , AccruedExpenses
    , OtherPayables
    , DepositsReceived
    , SuspenseReceipts
    , ConsumptionTaxReceived
    , AccruedConsumptionTax
    , AccruedCorporateIncomeTaxes
    , UnpaidDividends
    , AllowanceForDoubtfulAccounts
    , AccumulatedDepreciation
    , LegalRetainedEarnings
    , CumulativeTranslationAdjustment
    , ProvisionForDoubtfulAccounts
    , BadDebtLoss
    , LossOnSalesOfFixedAssets
    , LossOnSalesOfNotesReceivable
    , PaymentFees
    , MiscellaneousLoss
    , CorporateIncomeTaxes
    , CommunicationExpenses
    , GainOnSalesOfFixedAssets
    , RecoveryOfBadDebts
    , MiscellaneousIncome
    , ReversalOfAllowanceForDoubtfulAccounts
    , TimeDeposits
    , LoansReceivable
    , GiftCertificatesReceived
    , SecurityDepositsPaid
    , SuppliesOnHand
    , ContractAssets
    , IncomeTaxesRefundReceivable
    , WorkInProcess
    , DeferredTaxAssets
    , LeasedAssets
    , ToolsAndInstruments
    , ConstructionInProgress
    , Goodwill
    , SoftwareInProgress
    , LongTermPrepaidExpenses
    , DishonoredNotesReceivable
    , PrepaidPensionCost
    , NetDefinedBenefitAsset
    , DepositsInSpecialAccounts
    , Structures
    , LeaseholdRights
    , NonOperatingNotesReceivable
    , NonOperatingElectronicallyRecordedReceivable
    , RefundLiabilities
    , NonOperatingNotesPayable
    , NonOperatingElectronicallyRecordedObligations
    , BonusesPayable
    , AllowanceForRepairs
    , AllowanceForProductWarranties
    , AllowanceForBonuses
    , DeferredTaxLiabilities
    , LeaseObligations
    , GuaranteeDepositsReceived
    , AllowanceForRetirementBenefits
    , LongTermOtherPayables
    , NetDefinedBenefitLiability
    , StockSubscriptionDeposits
    , LegalCapitalSurplus
    , OtherCapitalSurplus
    , DividendEqualizationReserve
    , RepairFundReserve
    , ConstructionFundReserve
    , GeneralReserve
    , ValuationDifferenceOnOtherSecurities
    , NonControllingInterests
    , CapitalSurplus
    , EarnedSurplus
    , ServiceRevenue
    , OperatingRevenue
    , GainOnSalesOfSecurities
    , GainOnValuationOfSecurities
    , DividendsReceived
    , InterestOnSecurities
    , GainOnSalesOfInvestmentSecurities
    , InsuranceGain
    , GainOnBargainPurchase
    , ReversalOfAllowanceForRepairs
    , ReversalOfAllowanceForProductWarranties
    , GainOnDonationOfFixedAssets
    , GainOnNationalSubsidies
    , GainOnConstructionGrants
    , LandRentReceived
    , SalesRebates
    , CostOfServices
    , OperatingExpenses
    , InventoryShrinkageLoss
    , LossOnValuationOfMerchandise
    , Bonuses
    , RetirementBenefitExpenses
    , ProvisionForRepairs
    , ProvisionForBonuses
    , ProvisionForProductWarranties
    , ResearchAndDevelopmentExpenses
    , AmortizationOfGoodwill
    , AmortizationOfSoftware
    , AmortizationOfPatents
    , LeaseExpenses
    , IncorporationExpenses
    , StockIssuanceCosts
    , BusinessCommencementExpenses
    , DevelopmentExpenses
    , LossOnSalesOfElectronicallyRecordedReceivables
    , LossOnSalesOfReceivables
    , LossOnSalesOfSecurities
    , LossOnValuationOfSecurities
    , LossOnSalesOfInvestmentSecurities
    , LossOnFire
    , LossOnRetirementOfFixedAssets
    , LossOnReductionOfFixedAssets
    , AdditionalIncomeTaxesForPriorPeriods
    , RefundOfIncomeTaxes
    , PurchaseRebates
    , WelfareExpenses
    , MaintenanceExpenses
    , StatutoryWelfareExpenses
    , LandRentPaid
    , InsuranceExpense
    , RepairsExpense
    , StorageExpenses
    , MembershipFees
    , IncomeSummary
    , SuspenseAccount
    , ForeignExchangeGains
    , ForeignExchangeLosses
    , ContraAccountForGuaranteeObligations
    , GuaranteeObligations
    , IncomeTaxesAdjustment
    , BranchCurrentAccount
    , HeadOfficeCurrentAccount
    , NetIncomeAttributableToNCI
    , NetLossAttributableToNCI
    , TradingSecurities
    , HeldToMaturityBonds
    , SubsidiaryStocks
    , AffiliateStocks
    , AvailableForSaleSecurities
    , ConsumptionTaxRefundReceivable
    , PropertyTaxPayable
    , DepositsReceivedFromOfficers
    , EntertainmentExpenses
    , MeetingExpenses
    , NewspaperBooksExpenses
    , RawMaterials
    , GoodsInTransit
    , SalesAllowances
    , PurchaseAllowances
    , ReversalOfAllowanceForBonuses
    , DirectorsCompensations
    , LossOnAbandonmentOfInventories
    , ProductWarrantyExpenses
    , PurchaseDiscounts
    , SalesDiscounts
    , DerivativeAssets
    , DerivativeLiabilities
    , GainOnValuationOfDerivatives
    , LossOnValuationOfDerivatives
    , DeferredHedgeGainsAndLosses
    , ReserveForTaxDeferredCompression
    , DesignRights
    , AmortizationOfTrademarks
    , AmortizationOfDesignRights
    , ImpairmentLoss
    , AccumulatedImpairmentLoss
    , DeferredIncorporationCosts
    , DeferredBusinessCommencementCosts
    , DeferredDevelopmentCosts
    , DeferredStockIssuanceCosts
    , DeferredBondIssuanceCosts
    , AmortizationOfDeferredAssets
    , LeaseReceivables
    , NetInvestmentInLeases
    , AssetRetirementObligations
    , AccretionOfAssetRetirementObligations
    , TreasuryStock
    , TreasuryShareSubscriptionRights
    , BondsPayable
    , BondIssuanceCosts
    , GainOnRedemptionOfBonds
    , LossOnRedemptionOfBonds
    , RightsToShares
    , ShareSubscriptionRights
    , ShareBasedCompensationExpenses
    , GainOnStepAcquisition
    , LossOnStepAcquisition
    , EquityInLossesOfInvestee
    , AccumulatedRemeasurementsOfDefinedBenefitPlans
    , FinishedGoods
    , ManufacturingOverhead
    , MaterialsAcquisitionOverhead
    , CostVariance
    , AllowanceForInventoryShrinkage
    , DeferredCostVariance
    , RightOfUseAssets
    , LeaseLiabilities
    , AccumulatedDepreciationOfRightOfUseAssets
    , RepurchaseRights :: JcciGrade1Titles
    #-}
