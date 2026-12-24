-- | Industrial bookkeeping and a deferred asset in the grade 1 chart.
module Main (main) where

import Control.Monad (unless)
import ExchangeAlgebra.Accounting.Account.JcciGrade1
import qualified ExchangeAlgebra.Accounting.Closing as Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (projDeferredAssets, projFixedAssets)
import ExchangeAlgebra.Accounting.TrialBalance
    (AccountBalance(..), accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, norm, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import System.Exit (die)

ledger :: Alg MoneyDecimal (HatBase JcciGrade1Titles)
ledger = 900 .@ Not :< Cash                       .+ 900 .@ Not :< Sales
      .+ 300 .@ Not :< ManufacturingOverhead      .+ 300 .@ Hat :< Cash
      .+ 300 .@ Not :< WorkInProcess              .+ 300 .@ Hat :< ManufacturingOverhead
      .+ 300 .@ Not :< FinishedGoods              .+ 300 .@ Hat :< WorkInProcess
      .+ 200 .@ Not :< SalesCost                  .+ 200 .@ Hat :< FinishedGoods
      .+  50 .@ Not :< DeferredBondIssuanceCosts  .+  50 .@ Hat :< Cash
      .+  10 .@ Not :< AmortizationOfDeferredAssets
      .+  10 .@ Hat :< DeferredBondIssuanceCosts

expect :: (Eq a, Show a) => String -> a -> a -> IO ()
expect label wanted actual = unless (wanted == actual) $
    die (label ++ ": expected " ++ show wanted ++ ", got " ++ show actual)

main :: IO ()
main = do
    expect "deferred assets" 50 (norm (projDeferredAssets ledger))
    expect "fixed assets" 0 (norm (projFixedAssets ledger))
    additions <- either (die . show) pure (Closing.closingEntries ledger)
    let balances = accountBalances (ledger .+ additions)
        check title wanted = expect (show title) wanted (balanceFor title balances)
    check Cash (DebitBalance 550)
    check FinishedGoods (DebitBalance 100)
    check DeferredBondIssuanceCosts (DebitBalance 40)
    check RetainedEarnings (CreditBalance 690)
    mapM_ (`check` NoBalance)
        [Sales, SalesCost, ManufacturingOverhead, WorkInProcess, AmortizationOfDeferredAssets]
