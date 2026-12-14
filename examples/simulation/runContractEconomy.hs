{-# LANGUAGE TypeApplications #-}

-- | Runs the closed and open contract economies and prints stocks and the number
-- of distinct notes in the accounting and contract journals.
module Main (main) where

import Control.Monad (forM_)
import qualified Data.HashMap.Strict as HashMap
import ContractEconomy
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Eval (Run(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(KeepAll))
import ExchangeAlgebra.Simulation.Model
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

-- | Selects one input by argument; with no argument runs both in order.
main :: IO ()
main = do
  arguments <- getArgs
  case arguments of
    []         -> forM_ [("closed", closedInput), ("open", openInput)] runExample
    ["closed"] -> runExample ("closed", closedInput)
    ["open"]   -> runExample ("open", openInput)
    _          -> die "usage: contract-economy [closed|open]"
