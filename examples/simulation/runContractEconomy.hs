{-# LANGUAGE TypeApplications #-}

-- | Runs the closed and open contract economies and prints stock levels, distinct note
-- counts for both journals, and cumulative import quantities in producer order.
module Main (main) where

import Control.Monad (forM_)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Set as Set
import ContractEconomy
import ExchangeAlgebra.Accounting.Account (AccountTitles(RawMaterials))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount), Hat(Not), HatBase((:<)))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Eval (Run(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(KeepAll))
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Template.FixedPriceIO (ForeignSupply(fsGoods))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Good, Owner(Owner), Quantity)
import ExchangeAlgebra.Simulation.Types (toTerm)
import System.Environment (getArgs)
import System.Exit (die)

-- | Runs terms 0-3 with seed 1729, keeping both journals for inspection.
runExample :: (String, Input) -> IO ()
runExample (label, input) = do
  let start = toTerm 0
  let end = toTerm 3

  report <- either (die . show) pure
          $ runModelWith @ContractEconomy (withRetention KeepAll)
                                          input
                                          (Run (start, end) 1729)
                                          (firmSeries <> finalJournals)

  let stocks = map obsValue (reportRows report)
  putStrLn (label <> " stocks " <> show stocks)

  case reportJournals report of
    Nothing       -> die "finalJournals did not return journals"
    Just journals -> do
      let accounts  = Journal.toMap (accountJournal journals)
          contracts = Journal.toMap (contractJournal journals)

      let noteCounts = (HashMap.size accounts, HashMap.size contracts)

      putStrLn (label <> " notes " <> show noteCounts)

      let importedGoods :: [Good]
          importedGoods = maybe [] (Set.toAscList . fsGoods) (outside input)

          imports :: [Quantity]
          imports = [Journal.norm
                      $ Journal.projWithBase [Not :< (RawMaterials, good, Owner producer, Amount)
                                             | good <- importedGoods]
                                             (accountJournal journals)
                    | producer <- [1 .. producerCount input]]

      putStrLn (label <> " imports " <> show imports)

-- | Selects one input by argument; with no argument runs both in order.
main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    []         -> forM_ [("closed", closedInput), ("open", openInput)] runExample
    ["closed"] -> runExample ("closed", closedInput)
    ["open"]   -> runExample ("open", openInput)
    _          -> die "usage: contract-economy [closed|open]"
