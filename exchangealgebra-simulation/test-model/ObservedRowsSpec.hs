{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Checks when the standard runs evaluate the rows of an observation. 'runModel' and 'streamModel'
-- evaluate every row at its observation point, whether or not a driver reads the row. The rows
-- therefore do not keep the balances that they were computed from. Most checks observe rows whose
-- computation raises an exception. Start with 'observedRowsSpec'.
module ObservedRowsSpec (observedRowsSpec) where

import Control.Exception (evaluate)
import Control.Monad (forM_)
import Data.IORef ( IORef
                  , modifyIORef'
                  , newIORef
                  , readIORef )
import Data.Maybe (isJust)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem (performMajorGC)
import System.Mem.Weak (Weak, deRefWeak, mkWeakPtr)
import Test.Hspec

import ExchangeAlgebra.Accounting.Account (AccountTitles(Products))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount))
import ExchangeAlgebra.Simulation.Eval (Run)
import ExchangeAlgebra.Simulation.Model ( ChunkContent(..)
                                        , Journals
                                        , ModelSig(EventT)
                                        , Obs(obsValue)
                                        , ObsFailure(..)
                                        , Observation
                                        , Report(reportRows)
                                        , RunError(ObservationFailed)
                                        , TermChunk(chunkTerm)
                                        , When(..)
                                        , observeAgents
                                        , observeAgentsChecked
                                        , observeAgentsContract
                                        , observeAgentsContractChecked
                                        , observeTotal
                                        , observeTotalChecked
                                        , observeTotalContract
                                        , observeTotalContractChecked
                                        , runModel
                                        , streamModel )
import ExchangeAlgebra.Simulation.Template.FixedPriceIO (unconstrained)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountBase, SectorId(SectorId))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (ownerOf)
import ExchangeAlgebra.Simulation.Types ( EvalError(EvalNumeric)
                                        , NoteT
                                        , NumericError(NotFinite)
                                        , NumericFailure(numericLocation)
                                        , Readers(readNet)
                                        , Signed(getSigned)
                                        , Term
                                        , toTerm )
import KitFixture (runOf)
import SampleModelSpec ( Firm(ownGood)
                       , Leontief
                       , SampleInput
                       , sampleInput )

-- | The observation points of the fixture.
type Point = When (EventT Leontief)

-- | The balances that a reading function gets.
type Book = Readers (NoteT Leontief) AccountBase

-- | The time at which both standard runs evaluate the rows.
observedRowsSpec :: Spec
observedRowsSpec = describe "observed rows" $ do
  it "runModel evaluates every row, even one that nobody reads" $
    forM_ brokenRows $ \(message, observation) ->
      collected 0 observation `shouldThrow` errorCall message

  it "streamModel evaluates every row before the sink receives the chunk" $
    forM_ [RowsOnly, RowsAndEntries] $ \content ->
      forM_ brokenRows $ \(message, observation) -> do
        terms <- newIORef []
        streamed content 0 observation (record terms) `shouldThrow` errorCall message
        readIORef terms `shouldReturn` []

  it "a row is evaluated at its observation point, before a later point is observed" $ do
    let early :: Observation Leontief
        early = brokenTotal (After minBound) "early row" <> failedTotal TermEnd
    collected 0 early `shouldThrow` errorCall "early row"
    streamed RowsOnly 0 early (const (pure ())) `shouldThrow` errorCall "early row"

  it "a failed check is returned before the exception of a row at the same point is raised" $
    forM_ [ (Nothing, brokenTotal TermEnd "broken row" <> failedTotal TermEnd)
          , (Just (SectorId 2), failedAtLast TermEnd) ] $ \(agent, observation) -> do
      collected 0 observation >>= shouldFailFor agent
      terms <- newIORef []
      streamed RowsOnly 0 observation (record terms) >>= shouldFailFor agent
      readIORef terms `shouldReturn` []

  it "the sink has received the chunks of the terms before the exception" $ do
    terms <- newIORef []
    streamed RowsOnly 2 growingStock (record terms) `shouldThrow` errorCall "large stock"
    readIORef terms `shouldReturn` [toTerm 0]

  it "the rows do not keep the balances that they were computed from" $ do
    books  <- newIORef []
    result <- collected 3 (observeTotal TermEnd "watched" (watched books))
    rows   <- either (fail . show) (pure . reportRows) result
    -- The default collector stops the program, so the collection is complete when this returns.
    performMajorGC
    remaining <- traverse deRefWeak =<< readIORef books
    map isJust remaining `shouldBe` replicate 4 False
    -- This use of the rows keeps them in memory during the collection above.
    map obsValue rows `shouldBe` replicate 4 0

------------------------------------------------------------------
-- * Observations
------------------------------------------------------------------

-- | Observations with one row whose computation raises the message: one for the name of a row, one
-- for each observation point, and one for each function that builds rows from a reading. At the end
-- of the term, the broken row is neither among the first two rows nor the last one.
brokenRows :: [(String, Observation Leontief)]
brokenRows =
  [ (message, fine <> fine <> observation <> fine)
  | (message, observation) <- named <> atEachPoint <> byEachFunction ]
  where
    fine :: Observation Leontief
    fine = observeTotal TermEnd "fine row" (const 0)

    named :: [(String, Observation Leontief)]
    named = [("name", observeTotal TermEnd (error "name") (const 0))]

    atEachPoint :: [(String, Observation Leontief)]
    atEachPoint = [ (message, brokenTotal point message)
                  | point <- [After minBound, TermEnd, NextBoundary]
                  , let message = show point ]

    byEachFunction :: [(String, Observation Leontief)]
    byEachFunction = map breaking
      [ ("total",                  observeTotal                 TermEnd "row" . const)
      , ("checked total",          observeTotalChecked          TermEnd "row" . const . checked)
      , ("contract total",         observeTotalContract         TermEnd "row" . const)
      , ("checked contract total", observeTotalContractChecked  TermEnd "row" . const . checked)
      , ("agent",                  observeAgents                TermEnd "row" . atLast)
      , ("checked agent",          observeAgentsChecked         TermEnd "row" . checkedAtLast)
      , ("contract agent",         observeAgentsContract        TermEnd "row" . atLast)
      , ("checked contract agent", observeAgentsContractChecked TermEnd "row" . checkedAtLast) ]

    -- The observation of a value whose computation raises the message.
    breaking :: (String, Double -> Observation Leontief) -> (String, Observation Leontief)
    breaking (message, observation) = (message, observation (error message))

    -- The value for the last agent, zero for the other one.
    atLast :: Double
           -> SectorId
           -> Firm
           -> book
           -> Double
    atLast value sector _ _
      | sector == SectorId 2 = value
      | otherwise            = 0

    checkedAtLast :: Double
                  -> SectorId
                  -> Firm
                  -> book
                  -> Either NumericError Double
    checkedAtLast value sector firm book = checked (atLast value sector firm book)

    -- A reading that passes the check. Its value may still be unevaluated.
    checked :: Double -> Either NumericError Double
    checked = Right

-- | A total whose computation raises the message.
brokenTotal :: Point -> String -> Observation Leontief
brokenTotal point message = observeTotal point "broken row" (const (error message))

-- | A checked total that always fails.
failedTotal :: Point -> Observation Leontief
failedTotal point = observeTotalChecked point "failed row" (const (Left NotFinite))

-- | A checked reading that fails for the last agent. The computation of the row of the other agent
-- raises an exception.
failedAtLast :: Point -> Observation Leontief
failedAtLast point = observeAgentsChecked point "failed row" reading
  where
    reading :: SectorId -> Firm -> Book -> Either NumericError Double
    reading sector _ _
      | sector == SectorId 2 = Left NotFinite
      | otherwise            = Right (error "broken row")

-- | The stock of each firm: 4.5 at the end of term 0 and 3 more after every term. The computation
-- of a stock above 5 raises an exception.
growingStock :: Observation Leontief
growingStock = observeAgents TermEnd "stock" limited
  where
    limited :: SectorId -> Firm -> Book -> Double
    limited sector firm book
      | stock > 5 = error "large stock"
      | otherwise = stock
      where
        stock :: Double
        stock = getSigned (readNet book (Products, ownGood firm, ownerOf sector, Amount))

-- | Reads zero, and records a weak pointer to the balances that the reading function gets. The
-- pointer is empty after a garbage collection has removed them. It does not show whether something
-- else still refers to the ledger behind them.
watched :: IORef [Weak Book] -> Book -> Double
watched books book = unsafePerformIO $ do
  pointer <- evaluate book >>= (`mkWeakPtr` Nothing)
  modifyIORef' books (pointer :)
  pure 0
{-# NOINLINE watched #-}

------------------------------------------------------------------
-- * Runs
------------------------------------------------------------------

-- | Runs the economy up to the given term with 'runModel'. Only the constructor of the result is
-- evaluated, as in a driver that reads no row.
collected :: Int -> Observation Leontief -> IO (Either (RunError Leontief) (Report Leontief))
collected end observation = do
  (source, run) <- economy end
  evaluate (runModel @Leontief source run observation)

-- | Runs the economy up to the given term with 'streamModel'.
streamed :: ChunkContent
         -> Int
         -> Observation Leontief
         -> (TermChunk Leontief -> IO ())
         -> IO (Either (RunError Leontief) (Maybe (Journals Leontief)))
streamed content end observation sink = do
  (source, run) <- economy end
  streamModel @Leontief source run observation content sink

-- | Two firms that carry out their whole plan, and a run from term 0 to the given term.
economy :: Int -> IO (SampleInput, Run Term)
economy end = (,) <$> sampleInput unconstrained 4 1.5 <*> runOf 0 end

-- | A sink that keeps the terms of the chunks in order and reads no row.
record :: IORef [Term] -> TermChunk Leontief -> IO ()
record terms chunk = modifyIORef' terms (<> [chunkTerm chunk])

-- | Expects that the run stopped in term 0 at the failed row of this agent ('Nothing' for a total)
-- and returned the numeric failure of the check.
shouldFailFor :: Maybe SectorId -> Either (RunError Leontief) a -> Expectation
shouldFailFor agent result = case result of
  Left (ObservationFailed failure) ->
    ( failedWhen failure
      , failedTerm failure
      , failedAgent failure
      , failedName failure
      , failedCause failure )
      `shouldBe` ( TermEnd
                 , toTerm 0
                 , agent
                 , "failed row"
                 , EvalNumeric (numericLocation NotFinite) )
  Left problem -> expectationFailure ("unexpected failure: " <> show problem)
  Right _      -> expectationFailure "the run did not stop"
