-- ANCHOR: setup
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import qualified Data.Map.Strict as Map
import System.Random (uniformR)

import ExchangeAlgebra
    ( AccountTitles(..), Alg, Element(..), ExBaseClass, Generic, HatBase, Hashable
    , decL, decR, norm, proj, (.#) )
import qualified ExchangeAlgebra as EA
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context
    ( Side(..), Sided((:<)), accounts, atStart, balance, draw, me, post, stage, (.+), (.@) )
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(CarryoverAfter))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Types (mkTerm, mkWindowLength, unTerm)
-- ANCHOR_END: setup

-- ANCHOR: base
-- | Currency elements for the withdrawal and exchange records.
data Unit
    = Yen       -- ^ Japanese yen.
    | Dollar    -- ^ US dollars.
    | Unit      -- ^ Inapplicable in an entry; unrestricted in a query.
    deriving (Eq, Ord, Show, Generic, Hashable, NFData)

instance Element Unit where
    wildcard = Unit

-- | Owners of the accounting records.
data Owner
    = Business Int  -- ^ A numbered business that withdraws its own deposit.
    | BankA         -- ^ The bank paying out the withdrawals.
    | Owner         -- ^ Inapplicable in an entry; unrestricted in a query.
    deriving (Eq, Ord, Show, Generic, Hashable, NFData)

instance Element Owner where
    wildcard = Owner

-- | The base of every entry: account title, owner, and currency.
type Base = HatBase (AccountTitles, Owner, Unit)

instance ExBaseClass Base
-- ANCHOR_END: base

-- ANCHOR: partition
-- | Group the balances by owner, so that a stage can read one owner's accounts directly.
instance Partition Base where
    type PartKey Base = Owner
    partKey _ (_, owner, _) = owner
    type Group Base = Owner
    groupOf _ = id
-- ANCHOR_END: partition

-- ANCHOR: events
-- | The name of the model. It has no values.
data Withdrawals

-- | The stages of each period, in the order in which they run.
data Event
    = Withdraw  -- ^ Every business withdraws cash from Bank A.
    | PayWages  -- ^ Every business pays all its cash as wages.
    deriving (Eq, Ord, Show, Enum, Bounded, Generic, Hashable, Binary, NFData)
-- ANCHOR_END: events

-- ANCHOR: model
instance ModelSig Withdrawals where
    type EventT Withdrawals = Event
    type KeyT   Withdrawals = Int
    type BaseT  Withdrawals = Base

    stageOf _ Withdraw = stage $ do
        business <- Business <$> me
        book     <- accounts
        bills    <- draw "bills" (fst . uniformR (1 :: Int, 5))
        let deposits = balance book (Deposits, business, Yen)
            amount   = min (1000 * fromIntegral bills) deposits
        post $ amount .@ Not :< (Cash, business, Yen)
            .+ amount .@ Hat :< (Deposits, business, Yen)
            .+ amount .@ Hat :< (DepositPayable, BankA, Yen)
            .+ amount .@ Hat :< (Cash, BankA, Yen)

    stageOf _ PayWages = stage $ do
        business <- Business <$> me
        book     <- accounts
        let cash = balance book (Cash, business, Yen)
        post $ cash .@ Not :< (WageExpenditure, business, Yen)
            .+ cash .@ Hat :< (Cash, business, Yen)
-- ANCHOR_END: model

-- ANCHOR: opening
-- | Every business starts with 10,000 yen deposited at Bank A.
opening :: [Int] -> Setup Withdrawals
opening businesses = Setup
    { setupParams    = ()
    , setupAgents    = Map.fromList [(number, ()) | number <- businesses]
    , setupShared    = ()
    , setupAccounts  = atStart (map deposit businesses)
    , setupContracts = atStart []
    }
  where
    deposit number = 10000 .@ Not :< (Deposits, Business number, Yen)
                  .+ 10000 .@ Not :< (CapitalStock, Business number, Yen)
                  .+ 10000 .@ Not :< (Cash, BankA, Yen)
                  .+ 10000 .@ Not :< (DepositPayable, BankA, Yen)
-- ANCHOR_END: opening

-- ANCHOR: observation
-- | At the end of each period, read each business's deposits and Bank A's liability.
deposited :: Observation Withdrawals
deposited = observeAgents TermEnd "deposits"
                (\number _ book -> balance book (Deposits, Business number, Yen))
         <> observeTotal TermEnd "liability"
                (\book -> balance book (DepositPayable, BankA, Yen))

-- | Print one observed value with its period and the owner of the account.
printRow :: Obs Withdrawals -> IO ()
printRow row = putStrLn $ unwords
    [ "period", show (unTerm (obsTerm row)), show (obsName row)
    , maybe "BankA" (show . Business) (obsAgent row), show (obsValue row) ]
-- ANCHOR_END: observation

-- ANCHOR: checks
-- | Select one owner's terms from every period of the journal.
recordOf :: Owner -> Journals Withdrawals -> Alg Double Base
recordOf owner = proj [EA.HatNot EA.:< ((.#), owner, (.#))] . Journal.toAlg . accountJournal

-- | Debit and credit totals of one owner's terms.
sides :: Owner -> Journals Withdrawals -> (Double, Double)
sides owner journals = (norm (decL record), norm (decR record))
  where
    record = recordOf owner journals
-- ANCHOR_END: checks

-- ANCHOR: results
-- | Stop the program with a message if a setting or a run is rejected.
orFail :: Show e => Either e a -> IO a
orFail = either (fail . show) pure

-- | The final journals of a run that observed them.
journalsOf :: Report Withdrawals -> IO (Journals Withdrawals)
journalsOf = maybe (fail "The run did not keep its journals") pure . reportJournals

-- | Print a result with the question or operation that produced it.
printNamed :: Show a => String -> a -> IO ()
printNamed label value = putStrLn (label ++ ": " ++ show value)

main :: IO ()
main = do
    firstPeriod <- orFail (mkTerm 1)
    lastPeriod  <- orFail (mkTerm 4)
    let run      = Run (firstPeriod, lastPeriod) 42
        model    = opening [1 .. 3]
        observed = deposited <> finalJournals
    report <- orFail (runModel model run observed)
    mapM_ printRow (reportRows report)
-- ANCHOR_END: results

-- ANCHOR: check-results
    journals <- journalsOf report
    let totals = [(owner, sides owner journals) | owner <- map Business [1 .. 3] ++ [BankA]]
    mapM_ (\(owner, total) -> printNamed ("Debit and credit totals of " ++ show owner) total) totals
    printNamed "Every record is balanced" (all (uncurry (==) . snd) totals)
-- ANCHOR_END: check-results

-- ANCHOR: parallel
    parallel <- orFail (runModelWith withParallelAgents model run observed)
    printNamed "Parallel evaluation gives the same rows" $
        reportRows parallel == reportRows report
-- ANCHOR_END: parallel

-- ANCHOR: retention
    window <- orFail (mkWindowLength 1)
    short  <- orFail (runModelWith (withRetention (CarryoverAfter window)) model run observed)
    printNamed "A shorter history gives the same rows" $
        reportRows short == reportRows report
    shortJournals <- journalsOf short
    let notes = length . Journal.toMap . accountJournal
    printNamed "Notes in the full and the shorter journal" (notes journals, notes shortJournals)
-- ANCHOR_END: retention
