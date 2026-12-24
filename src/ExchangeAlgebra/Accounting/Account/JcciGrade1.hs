{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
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
import Data.Hashable (Hashable(..))

import qualified ExchangeAlgebra.Accounting.Account.Jcci as J
import ExchangeAlgebra.Accounting.Account.Classification (Side(..))
import ExchangeAlgebra.Accounting.Account.Jcci (JcciTitles)
import ExchangeAlgebra.Accounting.Account.Spec (AccountSemantics, AccountSpec)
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
instance Hashable JcciGrade1Titles where
    hashWithSalt = undefined

-- | Each title has a fixed two-byte code, so adding a title never changes the
-- code of another. A shared title has the same bytes as in t'JcciTitles'.
-- Decoding fails for a code that belongs to neither group.
instance Binary.Binary JcciGrade1Titles where
    put = undefined
    get = undefined

-- | A shared title is shown as in t'JcciTitles'.
instance Show JcciGrade1Titles where
    show = undefined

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

-- | Metadata of the further titles.
-- Precondition: the title is not 'Shared'.
grade1Row :: JcciGrade1Titles -> (AccountSpec, AccountSemantics)
grade1Row = undefined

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
