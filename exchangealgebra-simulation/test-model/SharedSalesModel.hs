{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Shared postings for the evaluator and GC tests. The first stage exposes both committed
-- nets through its derivation. The next stage scales cash postings by the account net's low bit.
-- Every record keeps the cash balance at the end of the term.
module SharedSalesModel
  ( SharedSales
  , Event(..)
  , Amounts(..)
  , Memory(..)
  , fixture
  , sales
  , contract
  , cash
  , amounts
  , roundRobin
  ) where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Bits (testBit)
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Cash, Sales))
import ExchangeAlgebra.Accounting.Closing (retainedEarningsRule)
import ExchangeAlgebra.Algebra.Base (CountUnit(Dollar), Hat(HatNot), HatBase((:<)))
import qualified ExchangeAlgebra.Simulation.Context as C
import ExchangeAlgebra.Simulation.Eval.Internal (SettlementSpec(..), Setup(..))
import ExchangeAlgebra.Simulation.Model (Model, ModelSig(..), mkModel)
import ExchangeAlgebra.Simulation.Record (HK, Val)
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractBase
                                                          , ContractKey
                                                          , Purpose(Material)
                                                          , issueEntry
                                                          , mkSelfContractKey )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                                           , AccountKey
                                                           , Good(Good)
                                                           , Owner(Owner)
                                                           , SectorId(SectorId) )
import ExchangeAlgebra.Simulation.Types (Readers(readNet), Signed(getSigned), toTerm)

-- | Two simultaneous stages followed by turns.
data Event
  = Collect
  | Respond
  | Turn
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

-- | The large first posting makes subsequent units sensitive to the addition order.
data Amounts
  = Integers
  | Rounded

-- | The cash balance that the agent read at the last term end.
newtype Memory f = Memory { remembered :: HK f Double }
  deriving stock (Generic)

deriving anyclass instance Binary (Memory Val)

deriving anyclass instance NFData (Memory Val)

-- | All agents share one sales account and one contract.
data SharedSales

instance ModelSig SharedSales where
  type EventT  SharedSales = Event
  type KeyT    SharedSales = SectorId
  type BaseT   SharedSales = AccountBase
  type CBaseT  SharedSales = ContractBase
  type ParamsT SharedSales = Amounts
  type EnvT    SharedSales = (Double, Double)
  type ObsEnvT SharedSales = [(Double, Double)]
  type RecordT SharedSales = Memory

  emptyEnv _    = (0, 0)
  emptyObsEnv _ = []
  initialState  = pure (Memory 0)
  records       = C.RecordRules Memory { remembered = C.updateEach (const readCash) }
  stageOf _ Collect = C.stageThen collect derivation
  stageOf _ Respond = C.stage respond
  stageOf _ Turn    = C.stageInTurn turns inTurn
  settlement = SettlementSpec
    { ssRule   = retainedEarningsRule
    , ssSelect = \_ _ _ -> [(Owner 1, [HatNot :< sales])] }

-- | Invariant: the fixture uses a positive population with distinct sector keys.
-- Open with different balances so the two nets cannot be interchanged.
fixture :: Int -> Amounts -> Model SharedSales
fixture count kind = case mkModel @SharedSales input of
  Left problem -> error (show problem)
  Right model  -> model
  where
    input :: Setup SharedSales
    input = Setup
      { setupParams    = kind
      , setupAgents    = Map.fromList [(SectorId i, ()) | i <- [count, count - 1 .. 1]]
      , setupShared    = ()
      , setupAccounts  = C.atStart [2 C..@ (C.Not C.:< sales)]
      , setupContracts = C.atStart [issueEntry contract 4] }

-- | Shared sales in dollars, including the opening balance.
sales :: AccountKey
sales = (Sales, Good 0, Owner 1, Dollar)

-- | Cash records the response and the successive turn decisions.
cash :: AccountKey
cash = (Cash, Good 0, Owner 1, Dollar)

-- | Invariant: material is a concrete non-capital purpose for this self-contract.
contract :: ContractKey
contract = case mkSelfContractKey (SectorId 1) (Good 0) Material (toTerm 0) () of
  Left problem -> error (show problem)
  Right key    -> key

-- | The chronological inputs for one simultaneous stage, in ascending key order.
amounts :: Amounts -> Int -> [Double]
amounts kind count = map (amount kind) [1 .. count]

-- | The first rounded posting is at the limit of consecutive integers in Double.
amount :: Amounts -> Int -> Double
amount Rounded 1 = 2 ^ (53 :: Int)
amount _       i = fromIntegral (1 + i `mod` 7)

-- | Add one posting to each shared base in the same action.
collect :: C.Act SharedSales ()
collect = do
  SectorId i <- C.me
  kind       <- C.param id

  let value :: Double
      value = amount kind i

  C.post (value C..@ (C.Not C.:< sales))
  C.postContract (issueEntry contract value)

-- | Observe the environment actually derived from the committed books for every agent.
derivation :: C.Derivation SharedSales
derivation = C.Derivation readBoth (:)
  where
    readBoth :: C.Look SharedSales (Double, Double)
    readBoth = do
      book <- C.accounts
      ties <- C.contracts

      let accountNet, contractNet :: Signed
          accountNet  = readNet book sales
          contractNet = readNet ties contract

      pure (getSigned accountNet, getSigned contractNet)

-- | The cash balance that every record keeps.
readCash :: C.Look SharedSales Double
readCash = do
  book <- C.accounts
  pure
    $ getSigned
    $ readNet book cash

-- | Map the least significant bit of the new net to a positive amount.
lowBitAmount :: Double -> Double
lowBitAmount value
  | testBit (castDoubleToWord64 value) 0 = 2
  | otherwise                           = 1

-- | Each agent scales its cash posting by the bit read after the first commit.
respond :: C.Act SharedSales ()
respond = do
  SectorId i <- C.me
  (net, _)   <- C.env
  kind       <- C.param id

  let value :: Double
      value = lowBitAmount net * amount kind i

  C.post (value C..@ (C.Not C.:< cash))

-- | Each key takes one turn in ascending order.
turns :: C.Turns SharedSales
turns = C.turnsBy (Map.keys <$> C.population)

-- | Each turn sees the preceding cash postings.
inTurn :: C.Act SharedSales ()
inTurn = do
  book <- C.latest

  let net :: Double
      net = getSigned (readNet book cash)

      value :: Double
      value = 1 + fromIntegral (floor net `mod` 3 :: Int)

  C.post (value C..@ (C.Not C.:< cash))

-- | Independent division for 'ExchangeAlgebra.Simulation.Model.withParallelAgents'.
-- Group @j@ takes the positions with remainder @j@. The number of groups is positive.
roundRobin :: Int -> [a] -> [[a]]
roundRobin groups values =
  [ [value | (position, value) <- zip [0 ..] values, position `mod` groups == remainder]
  | remainder <- [0 .. groups - 1] ]
