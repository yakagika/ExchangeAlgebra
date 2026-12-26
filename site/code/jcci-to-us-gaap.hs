-- ANCHOR: program
module Main (main) where

import qualified ExchangeAlgebra.Accounting.Account.JcciGrade1 as JcciGrade1
import qualified ExchangeAlgebra.Accounting.Account.UsGaap as UsGaap
import ExchangeAlgebra.Accounting.TrialBalance (accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase((:<)), revHat)
import ExchangeAlgebra.Algebra.Core (Alg, foldEntries, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import System.Exit (die)

-- ANCHOR: convert
type JcciLedger = Alg MoneyDecimal (HatBase JcciGrade1.JcciGrade1Titles)
type UsLedger   = Alg MoneyDecimal (HatBase UsGaap.UsGaapTitles)
type Rule       = Hat -> MoneyDecimal -> JcciGrade1.JcciGrade1Titles -> Maybe UsLedger

convert :: Rule -> JcciLedger -> Either [JcciGrade1.JcciGrade1Titles] UsLedger
convert rule source = case foldEntries step ([], mempty) source of
    ([], converted) -> Right converted
    (missing, _)    -> Left missing
  where
    step (missing, converted) amount (side :< title) = case rule side amount title of
        Nothing    -> (title : missing, converted)
        Just terms -> (missing, converted .+ terms)
-- ANCHOR_END: convert

-- ANCHOR: rule
toUsGaap :: Rule
toUsGaap side amount title = case title of
    JcciGrade1.Cash                       -> to UsGaap.Cash
    JcciGrade1.Deposits                   -> to UsGaap.Cash
    JcciGrade1.CurrentDeposits            -> to UsGaap.Cash
    JcciGrade1.AccountsReceivable         -> to UsGaap.AccountsReceivable
    JcciGrade1.MerchandiseInventory       -> to UsGaap.Inventory
    JcciGrade1.Products                   -> to UsGaap.Inventory
    JcciGrade1.RawMaterials               -> to UsGaap.Inventory
    JcciGrade1.WorkInProcess              -> to UsGaap.Inventory
    JcciGrade1.FinishedGoods              -> to UsGaap.Inventory
    JcciGrade1.Building                   -> to UsGaap.PropertyPlantAndEquipment
    JcciGrade1.Machinery                  -> to UsGaap.PropertyPlantAndEquipment
    JcciGrade1.Fixtures                   -> to UsGaap.PropertyPlantAndEquipment
    JcciGrade1.AccumulatedDepreciation    -> to UsGaap.AccumulatedDepreciation
    JcciGrade1.AvailableForSaleSecurities -> to UsGaap.AvailableForSaleDebtSecurities
    JcciGrade1.ShortTermLoansPayable      -> to UsGaap.ShortTermDebt
    JcciGrade1.AccountsPayable            -> to UsGaap.AccountsPayable
    JcciGrade1.CapitalStock               -> to UsGaap.CommonStock
    JcciGrade1.TreasuryStock              -> to UsGaap.TreasuryStock
    JcciGrade1.RetainedEarnings           -> to UsGaap.RetainedEarnings
    JcciGrade1.Sales                      -> to UsGaap.SalesRevenue
    JcciGrade1.SalesCost                  -> to UsGaap.CostOfGoodsSold
    JcciGrade1.InterestExpense            -> to UsGaap.InterestExpense
    JcciGrade1.GainOnSalesOfInvestmentSecurities ->
        to UsGaap.RealizedGainOrLossOnDebtSecurities
    JcciGrade1.LossOnSalesOfInvestmentSecurities ->
        Just (amount .@ revHat side :< UsGaap.RealizedGainOrLossOnDebtSecurities)
    JcciGrade1.Depreciation ->
        Just (goodsShare .@ side :< UsGaap.CostOfGoodsSold
           .+ (amount - goodsShare) .@ side :< UsGaap.OperatingExpenses)
    _                                     -> Nothing
  where
    to destination = Just (amount .@ side :< destination)
    goodsShare = amount * 0.6
-- ANCHOR_END: rule

-- ANCHOR: ledger
ledger :: JcciLedger
ledger = 1000 .@ Not :< JcciGrade1.Deposits
      .+ 1000 .@ Not :< JcciGrade1.CapitalStock
      .+  400 .@ Not :< JcciGrade1.Building
      .+  300 .@ Not :< JcciGrade1.Products
      .+  700 .@ Hat :< JcciGrade1.Deposits
      .+  500 .@ Not :< JcciGrade1.Cash
      .+  500 .@ Not :< JcciGrade1.Sales
      .+  300 .@ Not :< JcciGrade1.SalesCost
      .+  300 .@ Hat :< JcciGrade1.Products
      .+  100 .@ Not :< JcciGrade1.Depreciation
      .+  100 .@ Not :< JcciGrade1.AccumulatedDepreciation
      .+  200 .@ Not :< JcciGrade1.AvailableForSaleSecurities
      .+  200 .@ Hat :< JcciGrade1.Deposits
      .+  150 .@ Not :< JcciGrade1.Deposits
      .+   50 .@ Not :< JcciGrade1.LossOnSalesOfInvestmentSecurities
      .+  200 .@ Hat :< JcciGrade1.AvailableForSaleSecurities

goodwill :: JcciLedger
goodwill = 10 .@ Not :< JcciGrade1.Goodwill
        .+ 10 .@ Hat :< JcciGrade1.Cash
-- ANCHOR_END: ledger

main :: IO ()
main = do
    converted <- either (die . show) pure (convert toUsGaap ledger)
    let balances = accountBalances converted
        report title = putStrLn (show title ++ ": " ++ show (balanceFor title balances))
    mapM_ report
        [ UsGaap.Cash
        , UsGaap.CostOfGoodsSold
        , UsGaap.OperatingExpenses
        , UsGaap.RealizedGainOrLossOnDebtSecurities
        ]
    print (convert toUsGaap (ledger .+ goodwill))
-- ANCHOR_END: program
