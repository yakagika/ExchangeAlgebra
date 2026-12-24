-- | Closing and other comprehensive income in the US GAAP chart.
module Main (main) where

import Control.Monad (unless)
import ExchangeAlgebra.Accounting.Account.UsGaap
import ExchangeAlgebra.Accounting.Audit (AuditResult(NoProblem), closingResiduals)
import qualified ExchangeAlgebra.Accounting.Closing as Closing (closingEntries)
import ExchangeAlgebra.Accounting.Transfer
    (TransferShare(Relabel), mkTransferTable, transferEntries, (.->), (|%))
import ExchangeAlgebra.Accounting.TrialBalance
    (AccountBalance(..), accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import System.Exit (die)

type Ledger = Alg MoneyDecimal (HatBase UsGaapTitles)

-- A bond bought for 300 rises to 340. The company sells part of it,
-- carried at 170 with an original cost of 150, for 170.
ledger :: Ledger
ledger = 1500 .@ Not :< Cash                           .+ 1000 .@ Not :< CommonStock
                                                       .+  500 .@ Not :< AdditionalPaidInCapital
      .+  400 .@ Not :< Cash                           .+  400 .@ Not :< SalesRevenue
      .+  250 .@ Not :< OperatingExpenses              .+  250 .@ Hat :< Cash
      .+  300 .@ Not :< AvailableForSaleDebtSecurities .+  300 .@ Hat :< Cash
      .+   40 .@ Not :< AvailableForSaleDebtSecurities
      .+   40 .@ Not :< UnrealizedGainOrLossOnDebtSecurities
      .+  170 .@ Not :< Cash                           .+  170 .@ Hat :< AvailableForSaleDebtSecurities
      .+   20 .@ Hat :< ReclassificationOfRealizedGainOrLoss
      .+   20 .@ Not :< RealizedGainOrLossOnDebtSecurities

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label wanted actual = unless (wanted == actual) $
    die (label ++ ": expected " ++ show wanted ++ ", got " ++ show actual)

main :: IO ()
main = do
    table <- either (die . show) pure $ mkTransferTable
        [ UnrealizedGainOrLossOnDebtSecurities .-> AccumulatedOtherComprehensiveIncome |% Relabel
        , ReclassificationOfRealizedGainOrLoss .-> AccumulatedOtherComprehensiveIncome |% Relabel
        ]
    transfers <- either (die . show) pure (transferEntries table ledger)
    closing <- either (die . show) pure (Closing.closingEntries ledger)
    let closed = ledger .+ transfers .+ closing
        balances = accountBalances closed
        check title wanted = expect (show title) wanted (balanceFor title balances)
    check Cash (DebitBalance 1520)
    check AvailableForSaleDebtSecurities (DebitBalance 170)
    check AccumulatedOtherComprehensiveIncome (CreditBalance 20)
    check RetainedEarnings (CreditBalance 170)
    expect "closing residuals" NoProblem (closingResiduals closed)
    unless (closingResiduals (ledger .+ closing) /= NoProblem) $
        die "an omitted transfer must be reported"
