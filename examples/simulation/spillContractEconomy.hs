{-# LANGUAGE TypeApplications #-}

-- | Run the open contract economy with two recent terms in memory. Restore both
-- journals from a binary file, measure imports, and compare the complete history
-- with a second run that retains every entry.
-- Follow 'main' from 'writeHistory' through 'restoreSpill' to 'sameHistory'.
module Main (main) where

import Control.Monad (unless, when)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Set as Set
import System.Directory (createDirectoryIfMissing)
import System.Exit (die)
import System.IO (IOMode(WriteMode), withBinaryFile)

import ContractEconomy (ContractEconomy, Input(..), openInput)
import ExchangeAlgebra.Accounting.Account (AccountTitles(RawMaterials))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount), Hat(Not), HatBase((:<)))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Eval (Run(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Spill (restoreSpill, spillChunk)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO (ForeignSupply(fsGoods))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Good, Owner(Owner), Quantity)
import ExchangeAlgebra.Simulation.Types ( KitEvent(Carryover)
                                        , Term
                                        , mkWindowLength
                                        , toTerm )

------------------------------------------------------------------
-- * History and checks
------------------------------------------------------------------

-- | Both runs request the final journals. A missing result invalidates the comparison.
requireJournals :: Maybe (Journals ContractEconomy) -> IO (Journals ContractEconomy)
requireJournals = maybe (die "Missing final journals") pure

-- | Write both journals' entries after each term and close the file before restoring it.
-- The carryover note belongs to the retained ledger alone.
writeHistory :: FilePath -> Input -> Run Term -> IO ()
writeHistory path input run = do
  window <- either (die . show) pure (mkWindowLength 2)
  result <- withBinaryFile path WriteMode $ \handle ->
    streamModelWith @ContractEconomy (withRetention (CarryoverAfter window))
                                     input
                                     run
                                     finalJournals
                                     RowsAndEntries
                                     (spillChunk handle)
  retained <- either (die . show) requireJournals result
  let notes = HashMap.keys $ Journal.toMap $ accountJournal retained
      terms = [term | (Carryover, term) <- notes]
  putStrLn ("Carryover terms in the final account journal: " <> show terms)
  when (null terms) $ die "No carryover occurred"

-- | Total deliveries from the outside supplier in producer order. Restrict the
-- reading to Not so that consumption in production does not reduce the totals.
imports :: Input -> Journals ContractEconomy -> [Quantity]
imports input history =
  [ Journal.norm
  $ Journal.projWithBase [Not :< (RawMaterials, good, Owner producer, Amount) | good <- goods]
  $ accountJournal history
  | producer <- [1 .. producerCount input] ]
  where
    goods :: [Good]
    goods = maybe [] (Set.toAscList . fsGoods) (outside input)

-- | Check the entries under every note in the accounting and contract journals.
sameHistory :: Journals ContractEconomy -> Journals ContractEconomy -> Bool
sameHistory restored retained =
  Journal.toMap (accountJournal restored) == Journal.toMap (accountJournal retained)
  && Journal.toMap (contractJournal restored) == Journal.toMap (contractJournal retained)

-- | Run terms 0 through 11 with seed 1729. Exit with failure on a missing carryover,
-- a failed run or restoration, or a difference in either journal.
main :: IO ()
main = do
  let directory = "examples/simulation/result/"
      path      = directory <> "open.bin"
      run       = Run (toTerm 0, toTerm 11) 1729

  createDirectoryIfMissing True directory
  writeHistory path openInput run
  restored <- either (die . show) pure =<< restoreSpill @ContractEconomy path run
  putStrLn ("Restored cumulative imports: " <> show (imports openInput restored))

  report <- either (die . show) pure
          $ runModelWith @ContractEconomy (withRetention KeepAll) openInput run finalJournals
  retained <- requireJournals (reportJournals report)
  let match = sameHistory restored retained
  putStrLn ("Restored journals == KeepAll: " <> show match)
  unless match $ die "The restored history differs from KeepAll"
