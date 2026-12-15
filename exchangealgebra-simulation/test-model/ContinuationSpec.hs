{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Tests continuation from an in-memory boundary (Definitions 2.2 and 4.6).
-- This test module uses the public evaluator and is registered in the model test suite.
-- Start with 'continuationSpec' for the fixtures and their run ranges.
module ContinuationSpec (continuationSpec) where

import Control.DeepSeq (NFData)
import Control.Exception (evaluate)
import Control.Monad (foldM, forM_)
import Data.Binary (Binary)
import qualified Data.HashMap.Strict as HashMap
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import System.Random (uniformR)
import Test.Hspec ( Spec
                  , describe
                  , expectationFailure
                  , it
                  , shouldBe
                  , shouldSatisfy )

import ContractEconomy (ContractEconomy, openInput)
import KitFixture (requireRight, runOf, termAt)
import ExchangeAlgebra.Accounting.Account (AccountTitles(CapitalStock, Products, RawMaterials))
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount, Dollar))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context (Act, Sided((:<)), (.@), (.+))
import qualified ExchangeAlgebra.Simulation.Context as Context
import qualified ExchangeAlgebra.Simulation.Eval as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(CarryoverAfter))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Model ( Model
                                        , ModelSig(..)
                                        , Snapshot
                                        , When(TermEnd)
                                        , mkModel
                                        , simulate
                                        , snapAccounts
                                        , snapTerm
                                        , snapWhen
                                        , startModel
                                        , withRetention )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  ( AccountBase
  , AccountKey
  , Good(Good)
  , Owner(Owner)
  , Quantity
  , SectorId(SectorId) )
import ExchangeAlgebra.Simulation.Types ( Readers(readNet)
                                        , Signed(getSigned)
                                        , Term
                                        , singleTermWindow )

-- * Random model

-- | A model with one producer and one named draw per term.
data RandomProduction

-- | The event that posts the quantity produced in the current term.
data ProductionEvent = Produce
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

instance ModelSig RandomProduction where
  type EventT RandomProduction = ProductionEvent
  type KeyT   RandomProduction = SectorId
  type BaseT  RandomProduction = AccountBase
  stageOf _ Produce = Context.stage produce

-- | The product balance for the first producer, in physical units.
productStock :: AccountKey
productStock = (Products, Good 1, Owner 1, Amount)

-- | Transfer a drawn quantity from raw materials to products.
produce :: Act RandomProduction ()
produce = do
  quantity <- Context.draw "quantity produced" (fst . uniformR (1, 100 :: Int))

  let amount :: Quantity
      amount = fromIntegral quantity

  Context.post $
       amount .@ Context.Not :< productStock
    .+ amount .@ Context.Hat :< (RawMaterials, Good 1, Owner 1, Amount)

-- | A single producer funded by an opening contribution of materials worth one dollar per unit.
randomProductionSetup :: Eval.Setup RandomProduction
randomProductionSetup = Eval.Setup
  { Eval.setupParams    = ()
  , Eval.setupAgents    = Map.singleton (SectorId 1) ()
  , Eval.setupShared    = ()
  , Eval.setupAccounts  = Context.atStart
      [    400 .@ Context.Not :< (RawMaterials, Good 1, Owner 1, Amount)
        .+ 400 .@ Context.Not :< (CapitalStock, Good 1, Owner 1, Dollar) ]
  , Eval.setupContracts = Context.atStart []
  }

-- * Continuation assertions

-- | Observation point, absolute term, and product balance in newest-first order.
type Observations m = [(When (EventT m), TermT m, Quantity)]

-- | Read the same account at every observation point in both models.
observeStock :: BaseT m ~ AccountBase => Observations m -> Snapshot m -> Observations m
observeStock seen snapshot =
  (snapWhen snapshot, snapTerm snapshot, stock) : seen
  where
    stock :: Quantity
    stock = getSigned $ readNet (snapAccounts snapshot) productStock

-- | Advance through all remaining terms and retain the last boundary for journal comparison.
runToEnd :: (Eval.Sig m, BaseT m ~ AccountBase)
         => Observations m
         -> Eval.Boundary m
         -> IO (Observations m, Eval.Boundary m)
runToEnd seen boundary = do
  next <- requireRight (Eval.runTerm observeStock seen boundary)
  case next of
    Nothing                      -> pure (seen, boundary)
    Just (nextSeen, nextBoundary) -> runToEnd nextSeen nextBoundary

-- | Retain the exact journal entries under each note in addition order.
journalEntries :: (Journal.Note n, Indexed.Partition b)
               => Indexed.Ledger n b
               -> HashMap.HashMap n [Algebra.Alg Double b]
journalEntries = HashMap.map Algebra.toList . Journal.toMap . Indexed.journal

-- | Count the groups of entries that share a note and a base, side included, and hold at least
-- two distinct values. Only such a group lets 'compareJournals' see a change of order that a
-- sorted comparison would miss.
orderSensitiveGroups :: (Journal.Note n, Indexed.Partition b) => Indexed.Ledger n b -> Int
orderSensitiveGroups ledger =
  length [ ()
         | entries <- HashMap.elems (Journal.toMap (Indexed.journal ledger))
         , values  <- Map.elems (Map.fromListWith (<>)
                        [ (hatBase, Set.singleton value)
                        | (hatBase, value) <- zip (Algebra.bases entries) (Algebra.vals entries) ])
         , Set.size values >= 2 ]

-- | Compare both journals from the final boundaries.
compareJournals :: Eval.Sig m => Eval.Boundary m -> Eval.Boundary m -> IO ()
compareJournals actual expected = do
  let Eval.Ledgers actualAccounts actualContracts     = Eval.boundaryLedgers actual
      Eval.Ledgers expectedAccounts expectedContracts = Eval.boundaryLedgers expected

  journalEntries actualAccounts `shouldBe` journalEntries expectedAccounts
  journalEntries actualContracts `shouldBe` journalEntries expectedContracts

-- | Check one four-term run with a pause after one term and another after three terms.
checkContinuation :: forall m. ( Eval.Sig m
                               , BaseT m ~ AccountBase
                               , TermT m ~ Term
                               , Show (SetupErrorT m) )
                  => IO (Model m)
                  -> Spec
checkContinuation buildModel = do
  it "matches simulate when runTerm advances each term" $ do
    model        <- buildModel
    run          <- runOf 0 3
    (_, opening) <- requireRight (startModel model run)
    (actual, _)  <- runToEnd [] opening
    expected     <- requireRight (simulate model run observeStock [])

    actual `shouldBe` expected

  forM_ [1, 3] $ \completed ->
    it ("preserves observations and both journals when resuming at term "
        <> show completed) $ do
      model                 <- buildModel
      run                   <- runOf 0 3
      (_, opening)          <- requireRight (startModel model run)
      (expected, final)     <- runToEnd [] opening
      (beforePause, paused) <- foldM step ([], opening) [0 .. completed - 1]
      nextTerm              <- termAt completed

      _ <- evaluate (Eval.forceBoundary paused)
      fst (Eval.boundaryTerm paused) `shouldBe` nextTerm

      (actual, resumed) <- runToEnd beforePause paused
      actual `shouldBe` expected
      compareJournals resumed final

  it "returns Nothing beyond the run's last term" $ do
    model         <- buildModel
    run           <- runOf 0 3
    (_, opening)  <- requireRight (startModel model run)
    (seen, final) <- foldM step ([], opening) [0 .. 3]
    next          <- requireRight (Eval.runTerm observeStock seen final)

    case next of
      Nothing -> pure ()
      Just _  -> expectationFailure "runTerm advanced beyond the run's last term"
  where
    step :: (Observations m, Eval.Boundary m) -> Int -> IO (Observations m, Eval.Boundary m)
    step (seen, boundary) term = do
      next <- requireRight (Eval.runTerm observeStock seen boundary)
      requireRight $
        maybe (Left ("runTerm ended before completing term " <> show term)) Right next

-- | Run the continuation assertions with contract carryover and with named random draws.
continuationSpec :: Spec
continuationSpec = describe "in-memory continuation" $ do
  -- ContractEconomy has deterministic stages and makes no random draws.
  describe "open ContractEconomy with carryover" $ do
    let buildOpen :: IO (Model ContractEconomy)
        buildOpen = withRetention (CarryoverAfter singleTermWindow) <$> requireRight
                      (mkModel @ContractEconomy openInput)

    checkContinuation buildOpen

    -- Of both fixtures and both ledgers, only this account ledger holds a note with two distinct
    -- values on one base, so only here can the journal comparison see a change of order.
    it "keeps entries whose addition order the journal comparison observes" $ do
      model        <- buildOpen
      run          <- runOf 0 3
      (_, opening) <- requireRight (startModel model run)
      (_, final)   <- runToEnd [] opening

      let Eval.Ledgers accounts _ = Eval.boundaryLedgers final
      orderSensitiveGroups accounts `shouldSatisfy` (> 0)

  describe "random production" $ do
    let buildModel :: IO (Model RandomProduction)
        buildModel = requireRight (mkModel @RandomProduction randomProductionSetup)

    checkContinuation buildModel

    it "has at least two distinct production increments across four terms" $ do
      model        <- buildModel
      run          <- runOf 0 3
      observations <- requireRight (simulate model run observeStock [])

      let termEndStocks :: [Quantity]
          termEndStocks = reverse [stock | (TermEnd, _, stock) <- observations]

          -- Product stock opens at zero and increases by the drawn quantity each term.
          increments :: [Quantity]
          increments = zipWith (-) termEndStocks (0 : termEndStocks)

      length increments `shouldBe` 4
      increments `shouldSatisfy` ((>= 2) . Set.size . Set.fromList)
