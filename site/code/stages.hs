{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module Main where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.List (permutations)
import qualified Data.Map.Strict as Map

import ExchangeAlgebra
    (AccountTitles(..), Element(..), ExBaseClass, Generic, HatBase, Hashable)
import ExchangeAlgebra.Simulation.Context
    ( Act, Side(..), Sided((:<)), accounts, atStart, balance, latest, me, population, post, stage
    , stageInTurn, turnsBy, (.+), (.@) )
import ExchangeAlgebra.Simulation.Eval (Behavior, Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Types (NoteT, Readers, mkTerm)

-- | Currency elements.
data Unit
    = Yen       -- ^ Japanese yen.
    | Unit      -- ^ Inapplicable in an entry; unrestricted in a query.
    deriving (Eq, Ord, Show, Generic, Hashable, NFData)

instance Element Unit where
    wildcard = Unit

-- | Owners of the accounting records.
data Owner
    = Business Int  -- ^ A numbered business with a deposit at Bank A.
    | BankA         -- ^ The bank paying out the withdrawals.
    | Owner         -- ^ Inapplicable in an entry; unrestricted in a query.
    deriving (Eq, Ord, Show, Generic, Hashable, NFData)

instance Element Owner where
    wildcard = Owner

-- | The base of every entry: account title, owner, and currency.
type Base = HatBase (AccountTitles, Owner, Unit)

instance ExBaseClass Base

instance Partition Base where
    type PartKey Base = Owner
    partKey _ (_, owner, _) = owner
    type Group Base = Owner
    groupOf _ = id

-- | The name of the model. It has no values.
data OrderedSteps

-- | The positions of the stages in a period.
data Position = First | Second | Third
    deriving (Eq, Ord, Show, Enum, Bounded, Generic, Hashable, Binary, NFData)

-- | What the businesses do in one stage.
data Step
    = WithdrawTogether  -- ^ Withdraw cash in a simultaneous stage.
    | WithdrawInTurn    -- ^ Withdraw cash in a stage in turn.
    | PayFee            -- ^ Pay a fee to Bank A from the deposit.
    | PayWages          -- ^ Pay all the cash as wages.
    deriving (Eq, Show, Generic, NFData)

-- | The parameter of the model lists the steps in the order in which they run.
instance ModelSig OrderedSteps where
    type EventT  OrderedSteps = Position
    type KeyT    OrderedSteps = Int
    type BaseT   OrderedSteps = Base
    type ParamsT OrderedSteps = [Step]

    stageOf steps position = stageFor (steps !! fromEnum position)

-- ANCHOR: withdraw
-- | Withdraw 3,000 yen, or all the cash of Bank A if it has less.
withdraw :: Readers (NoteT OrderedSteps) Base -> Act OrderedSteps ()
withdraw book = do
    business <- Business <$> me
    let amount = min 3000 (balance book (Cash, BankA, Yen))
    post $ amount .@ Not :< (Cash, business, Yen)
        .+ amount .@ Hat :< (Deposits, business, Yen)
        .+ amount .@ Hat :< (DepositPayable, BankA, Yen)
        .+ amount .@ Hat :< (Cash, BankA, Yen)
-- ANCHOR_END: withdraw

-- | The stage for each step.
stageFor :: Step -> Behavior OrderedSteps
-- ANCHOR: kinds
stageFor WithdrawTogether =
    stage (accounts >>= withdraw)
stageFor WithdrawInTurn =
    stageInTurn (turnsBy (Map.keys <$> population)) (latest >>= withdraw)
-- ANCHOR_END: kinds
-- ANCHOR: others
stageFor PayFee = stage $ do
    business <- Business <$> me
    post $ 100 .@ Not :< (PaymentFees, business, Yen)
        .+ 100 .@ Hat :< (Deposits, business, Yen)
        .+ 100 .@ Hat :< (DepositPayable, BankA, Yen)
        .+ 100 .@ Not :< (ReceiptFee, BankA, Yen)
stageFor PayWages = stage $ do
    business <- Business <$> me
    book     <- accounts
    let cash = balance book (Cash, business, Yen)
    post $ cash .@ Not :< (WageExpenditure, business, Yen)
        .+ cash .@ Hat :< (Cash, business, Yen)
-- ANCHOR_END: others

-- | Three businesses have 10,000 yen each at Bank A, which holds 5,000 yen in cash.
opening :: [Step] -> Setup OrderedSteps
opening steps = Setup
    { setupParams    = steps
    , setupAgents    = Map.fromList [(number, ()) | number <- [1 .. 3]]
    , setupShared    = ()
    , setupAccounts  = atStart (bank : map deposit [1 .. 3])
    , setupContracts = atStart []
    }
  where
    bank = 5000 .@ Not :< (Cash, BankA, Yen)
        .+ 25000 .@ Not :< (ShortTermLoansReceivable, BankA, Yen)
        .+ 30000 .@ Not :< (DepositPayable, BankA, Yen)
    deposit number = 10000 .@ Not :< (Deposits, Business number, Yen)
                  .+ 10000 .@ Not :< (CapitalStock, Business number, Yen)

-- | Read one account of every business, and of Bank A, at one point of the period.
readings :: When Position -> AccountTitles -> Observation OrderedSteps
readings point title =
       observeAgents point "business" (\number _ book -> balance book (title, Business number, Yen))
    <> observeTotal point "bank" (\book -> balance book (title, BankA, Yen))

-- | Run one period and return the readings.
runSteps :: [Step] -> Observation OrderedSteps -> IO [Double]
runSteps steps observed = do
    period <- orFail (mkTerm 1)
    report <- orFail (runModel (opening steps) (Run (period, period) 42) observed)
    pure (map obsValue (reportRows report))

-- | Stop the program with a message if a setting or a run is rejected.
orFail :: Show e => Either e a -> IO a
orFail = either (fail . show) pure

main :: IO ()
main = do
    mapM_ printWithdrawals [WithdrawTogether, WithdrawInTurn]
    mapM_ printOrder (permutations [WithdrawInTurn, PayFee, PayWages])
  where
    printWithdrawals step = do
        cash <- runSteps [step, PayFee, PayWages] (readings (After First) Cash)
        putStrLn (show step ++ ": cash of the businesses and Bank A " ++ show cash)
    printOrder steps = do
        cash  <- runSteps steps (readings TermEnd Cash)
        wages <- runSteps steps (readings TermEnd WageExpenditure)
        putStrLn (show steps ++ ": cash " ++ show cash ++ ", wages " ++ show wages)
