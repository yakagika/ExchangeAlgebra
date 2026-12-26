-- ANCHOR: program
module Main (main) where

import ExchangeAlgebra.Accounting.Account.UsGaap (UsGaapTitles(..))
import ExchangeAlgebra.Accounting.Audit (closingResiduals)
import qualified ExchangeAlgebra.Accounting.Closing as Closing (closingEntries)
import ExchangeAlgebra.Accounting.Transfer
    (TransferShare(Relabel), mkTransferTable, transferEntries, (.->), (|%))
import ExchangeAlgebra.Accounting.TrialBalance (accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import System.Exit (die)

-- ANCHOR: ledger
type Ledger = Alg MoneyDecimal (HatBase UsGaapTitles)

operations :: Ledger
operations = 1000 .@ Not :< Cash
          .+ 1000 .@ Not :< CommonStock
          .+  400 .@ Not :< Cash
          .+  400 .@ Not :< SalesRevenue
          .+  250 .@ Not :< OperatingExpenses
          .+  250 .@ Hat :< Cash

bonds :: Ledger
bonds = 300 .@ Not :< AvailableForSaleDebtSecurities
     .+ 300 .@ Hat :< Cash
     .+  40 .@ Not :< AvailableForSaleDebtSecurities
     .+  40 .@ Not :< UnrealizedGainOrLossOnDebtSecurities
     .+ 170 .@ Not :< Cash
     .+ 170 .@ Hat :< AvailableForSaleDebtSecurities
     .+  20 .@ Hat :< ReclassificationOfRealizedGainOrLoss
     .+  20 .@ Not :< RealizedGainOrLossOnDebtSecurities
-- ANCHOR_END: ledger

-- ANCHOR: transfer
comprehensiveIncomeTransfers :: Ledger -> IO Ledger
comprehensiveIncomeTransfers ledger = do
    table <- either (die . show) pure $ mkTransferTable
        [ UnrealizedGainOrLossOnDebtSecurities
            .-> AccumulatedOtherComprehensiveIncome |% Relabel
        , ReclassificationOfRealizedGainOrLoss
            .-> AccumulatedOtherComprehensiveIncome |% Relabel
        ]
    either (die . show) pure (transferEntries table ledger)
-- ANCHOR_END: transfer

-- ANCHOR: closing
main :: IO ()
main = do
    let ledger = operations .+ bonds
    transfers <- comprehensiveIncomeTransfers ledger
    closing <- either (die . show) pure (Closing.closingEntries ledger)
    let closed = ledger .+ transfers .+ closing
        balances = accountBalances closed
        report title = putStrLn (show title ++ ": " ++ show (balanceFor title balances))
    mapM_ report
        [ Cash
        , AvailableForSaleDebtSecurities
        , RetainedEarnings
        , AccumulatedOtherComprehensiveIncome
        ]
    print (closingResiduals closed)
    print (closingResiduals (ledger .+ closing))
-- ANCHOR_END: closing
-- ANCHOR_END: program
