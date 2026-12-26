-- ANCHOR: program
{-# LANGUAGE PatternSynonyms #-}

module Main (main) where

import ExchangeAlgebra.Accounting.Account.Jcci (JcciTitles)
import qualified ExchangeAlgebra.Accounting.Account.Jcci as Jcci (pattern Cash)
import ExchangeAlgebra.Accounting.Account.JcciGrade1
    ( JcciGrade1Titles(FinishedGoods, ManufacturingOverhead)
    , fromJcci
    , pattern Cash
    , pattern RetainedEarnings
    , pattern Sales
    , pattern SalesCost
    , pattern WorkInProcess
    , toJcci
    )
import qualified ExchangeAlgebra.Accounting.Closing as Closing (closingEntries)
import ExchangeAlgebra.Accounting.TrialBalance (accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import System.Exit (die)

-- ANCHOR: ledger
ledger :: Alg MoneyDecimal (HatBase JcciGrade1Titles)
ledger = 900 .@ Not :< Cash
      .+ 900 .@ Not :< Sales
      .+ 300 .@ Not :< ManufacturingOverhead
      .+ 300 .@ Hat :< Cash
      .+ 300 .@ Not :< WorkInProcess
      .+ 300 .@ Hat :< ManufacturingOverhead
      .+ 300 .@ Not :< FinishedGoods
      .+ 300 .@ Hat :< WorkInProcess
      .+ 200 .@ Not :< SalesCost
      .+ 200 .@ Hat :< FinishedGoods
-- ANCHOR_END: ledger

-- ANCHOR: convert
sharedCash :: JcciGrade1Titles
sharedCash = fromJcci Jcci.Cash

backToJcci :: [Maybe JcciTitles]
backToJcci = [toJcci Cash, toJcci FinishedGoods]
-- ANCHOR_END: convert

main :: IO ()
main = do
    additions <- either (die . show) pure (Closing.closingEntries ledger)
    let balances = accountBalances (ledger .+ additions)
        report title = putStrLn (show title ++ ": " ++ show (balanceFor title balances))
    mapM_ report [Cash, FinishedGoods, ManufacturingOverhead, RetainedEarnings]
    print sharedCash
    print backToJcci
-- ANCHOR_END: program
