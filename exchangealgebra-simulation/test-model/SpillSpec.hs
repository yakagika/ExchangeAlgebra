{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Verify that a spill preserves individual entries and rejects incomplete histories.
module SpillSpec (spillSpec) where

import Control.DeepSeq (NFData)
import Control.Exception (bracket)
import Control.Monad (forM_, when)
import Data.Binary (Binary, encode)
import qualified Data.ByteString.Lazy as Bytes
import Data.Hashable (Hashable)
import qualified Data.HashMap.Strict as HashMap
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.Int (Int64)
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Directory (getTemporaryDirectory, removeFile)
import System.IO (IOMode(WriteMode), hClose, openBinaryTempFile, withBinaryFile)
import System.IO.Error (isUserError)
import Test.Hspec (Expectation, Spec, describe, expectationFailure, it, shouldBe, shouldThrow)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Cash, Products, RawMaterials, Sales))
import ExchangeAlgebra.Accounting.Closing (retainedEarningsRule)
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount, Dollar))
import qualified ExchangeAlgebra.Algebra.Base as Base
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context (Side(..), Sided((:<)), (.+), (.@))
import qualified ExchangeAlgebra.Simulation.Context as C
import ExchangeAlgebra.Simulation.Eval (Par(..), Run(..), SettlementSpec(..), Setup(..))
import ExchangeAlgebra.Simulation.Internal (Sig)
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Model
  (ModelSig(BaseT, EventT, InputT, KeyT, ParamsT, SetupErrorT, TermT, settlement, stageOf))
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Spill (SpillError(..), restoreJournals, restoreSpill, spillChunk)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO (leontief)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  (AccountBase, AccountKey, Good(Good), Owner(Owner), SectorId(SectorId))
import ExchangeAlgebra.Simulation.Types
  ( EvalError(..), KitEvent(..), Located(..), NoteT, Readers(readNet), Signed(getSigned)
  , Term, mkWindowLength, singleTermWindow )

import CarryIntervalSpec (Amounts(..), IntervalModel, integerJournalBound, intervalSetup)
import KitFixture (requireRight, runOf, termAt)
import qualified Oracle
import SampleModelSpec (Leontief, SampleInput, sampleInput)

data Production

data Closing

data Event = Produce
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

instance ModelSig Production where
  type EventT Production = Event
  type KeyT Production = SectorId
  type BaseT Production = AccountBase
  type ParamsT Production = Maybe Term
  stageOf _ Produce = C.stage $ do
    term <- C.now
    silent <- C.param id
    sector <- C.me
    when (Just term /= silent && sector == SectorId 1) $ do
      C.post (move 2 .+ move 5)
      C.post (move 2 .+ move 7)
      C.postContract (move 11 .+ move 13)
      C.postContract (move 11 .+ move 17)

instance ModelSig Closing where
  type EventT Closing = Event
  type KeyT Closing = SectorId
  type BaseT Closing = AccountBase
  stageOf _ Produce = C.stage $
    C.post (5 .@ Not :< (Cash, Good 0, Owner 1, Dollar) .+ 5 .@ Not :< sales)
  settlement = SettlementSpec
    { ssRule = retainedEarningsRule
    , ssSelect = \_ _ _ -> [(Owner 1, [Base.HatNot Base.:< sales])] }

sales, goods, materials :: AccountKey
sales     = (Sales, Good 0, Owner 1, Dollar)
goods     = (Products, Good 1, Owner 1, Amount)
materials = (RawMaterials, Good 1, Owner 1, Amount)

move :: Double -> C.Entries AccountBase
move value = value .@ Not :< goods .+ value .@ Hat :< materials

-- | Use the bases and posting batches of OrderSpec, with an opening and repeated amounts.
productionSetup :: Maybe Term -> Setup Production
productionSetup silent = Setup
  { setupParams    = silent
  , setupAgents    = Map.fromList [(SectorId 1, ()), (SectorId 2, ()), (SectorId 3, ())]
  , setupShared    = ()
  , setupAccounts  = C.atStart []
  , setupContracts = C.atStart [] }

orderedOpening :: Term -> Term -> Setup Production
orderedOpening before later = (productionSetup Nothing)
  { setupAccounts = C.openWith (pure [((Init, before), move 3), ((Model Produce, later), move 2)])
  , setupContracts =
      C.openWith (pure [((Init, before), move 19), ((Model Produce, later), move 11)]) }

closingSetup :: Setup Closing
closingSetup = Setup
  { setupParams    = ()
  , setupAgents    = Map.singleton (SectorId 1) ()
  , setupShared    = ()
  , setupAccounts  = C.atStart []
  , setupContracts = C.atStart [] }

sameJournals :: Sig m => M.Journals m -> M.Journals m -> Bool
sameJournals left right =
  Journal.toMap (M.accountJournal left) == Journal.toMap (M.accountJournal right)
    && Journal.toMap (M.contractJournal left) == Journal.toMap (M.contractJournal right)

termOnly :: Sig m => TermT m -> M.Journals m -> M.Journals m
termOnly term journals = M.Journals
  (Oracle.termOnly term (M.accountJournal journals))
  (Oracle.termOnly term (M.contractJournal journals))

emptyJournals :: Sig m => M.Journals m
emptyJournals = M.Journals mempty mempty

requireJust :: String -> Maybe a -> IO a
requireJust message = maybe (expectationFailure message >> fail message) pure

withSpillPath :: (FilePath -> IO a) -> IO a
withSpillPath = bracket createPath removeFile
  where
    createPath = do
      directory <- getTemporaryDirectory
      (path, handle) <- openBinaryTempFile directory "simulation.spill"
      hClose handle
      pure path

-- | Capture exactly the records written by the driver, and return its final journals as well.
streamHistory :: forall m. (Sig m, Binary (M.Journals m), Show (SetupErrorT m))
              => FilePath
              -> (M.Model m -> M.Model m)
              -> InputT m
              -> Run (TermT m)
              -> IO ([(TermT m, M.Journals m)], M.Journals m)
streamHistory path configure input run = do
  records <- newIORef []
  final <- withBinaryFile path WriteMode $ \handle ->
    M.streamModelWith @m configure input run M.finalJournals M.RowsAndEntries $ \chunk -> do
      journals <- requireJust "RowsAndEntries returned no journals" (M.chunkJournals chunk)
      spillChunk handle chunk
      modifyIORef' records ((M.chunkTerm chunk, journals) :)
  journals <- requireRight final >>= requireJust "no final journals"
  chronological <- reverse <$> readIORef records
  pure (chronological, journals)

checkTermPostings :: Sig m
                  => [TermT m]
                  -> M.Journals m
                  -> [(TermT m, M.Journals m)]
                  -> Expectation
checkTermPostings terms retained records = do
  map fst records `shouldBe` terms
  forM_ records $ \(term, journals) ->
    (term, sameJournals (termOnly term journals) (termOnly term retained))
      `shouldBe` (term, True)

shouldSpillFail :: (Eq t, Show t)
                => Either (SpillError t) a -> SpillError t -> Expectation
shouldSpillFail result expected = case result of
  Left actual -> actual `shouldBe` expected
  Right _ -> expectationFailure ("Expected " <> show expected)

hasNote :: Sig m => KitEvent (EventT m) -> TermT m -> M.Journals m -> Bool
hasNote event term journals = HashMap.member (event, term)
  (Journal.toMap (M.accountJournal journals))

carryoverTerms :: Sig m => M.Journals m -> ([TermT m], [TermT m])
carryoverTerms journals =
  ( [term | (Carryover, term) <- HashMap.keys (Journal.toMap (M.accountJournal journals))]
  , [term | (Carryover, term) <- HashMap.keys (Journal.toMap (M.contractJournal journals))] )

checkOrder :: (M.Journals Production -> Journal.Journal (NoteT Production) Double AccountBase)
           -> Term
           -> [Double]
           -> M.Journals Production
           -> Expectation
checkOrder select term expected journals = do
  entries <- requireJust "production note missing" $
    HashMap.lookup (Model Produce, term) (Journal.toMap (select journals))
  let amounts = reverse (Algebra.foldEntries collect [] entries)
      collect values value (Base.Not Base.:< base) | base == goods = value : values
      collect values _ _ = values
  amounts `shouldBe` expected

spillSpec :: Spec
spillSpec = describe "Spill history" $ do
  forM_ [Sequential, ParChunk 2] $ \strategy -> describe (show strategy) $ do
    forM_ [Integers, Decimals] $ \amounts ->
      it ("restores KeepAll journals with " <> show amounts) $
        withSpillPath $ \path -> do
          run <- runOf 8 10
          (records, retained) <- streamHistory @IntervalModel
            path (M.withRetention KeepAll . M.withParallel strategy) (intervalSetup amounts) run
          fromRecords <- requireRight (restoreJournals @IntervalModel run records)
          fromFile <- requireRight =<< restoreSpill @IntervalModel path run
          sameJournals fromRecords retained `shouldBe` True
          sameJournals fromFile retained `shouldBe` True

    forM_ [KeepAll, CarryoverAfter singleTermWindow] $ \policy ->
      it ("preserves openings and repeated amounts in order under " <> show policy) $
        withSpillPath $ \path -> do
          before <- termAt 7
          first <- termAt 8
          later <- termAt 9
          run <- runOf 8 10
          let input = orderedOpening before later
              configure = M.withParallel strategy

          (records, compacted) <- streamHistory @Production
            path (M.withRetention policy . configure) input run
          let expectedCarryover = case policy of
                KeepAll -> ([], [])
                _ -> ([lastTerm run], [lastTerm run])
          carryoverTerms compacted `shouldBe` expectedCarryover
          opening <- requireJust "first record missing" (lookup first records)
          forM_ [M.accountJournal, M.contractJournal] $ \select -> do
            let notes = Journal.toMap (select opening)
            HashMap.member (Init, before) notes `shouldBe` True
            HashMap.member (Model Produce, later) notes `shouldBe` True
          laterJournals <- requireJust "later record missing" (lookup later records)
          checkOrder M.accountJournal later [2] opening
          checkOrder M.accountJournal later [2, 5, 2, 7] laterJournals
          checkOrder M.contractJournal later [11] opening
          checkOrder M.contractJournal later [11, 13, 11, 17] laterJournals

          report <- requireRight $
            M.runModelWith @Production (M.withRetention KeepAll . configure)
              input run M.finalJournals
          retained <- requireJust "no KeepAll journals" (M.reportJournals report)
          restored <- requireRight =<< restoreSpill @Production path run
          checkOrder M.accountJournal later [2, 2, 5, 2, 7] restored
          checkOrder M.contractJournal later [11, 11, 13, 11, 17] restored
          sameJournals restored retained `shouldBe` True

  forM_ [Sequential, ParChunk 2] $ \strategy ->
    it ("restores integer journals under both carryover schedules with " <> show strategy) $
      withSpillPath $ \path -> do
        run <- runOf 8 10
        terms <- traverse termAt [8, 9, 10]
        every <- requireRight (mkWindowLength 2)
        ninth <- termAt 9
        tenth <- termAt 10
        let input = intervalSetup Integers
            configure = M.withParallel strategy
        (_, retained) <- streamHistory @IntervalModel
          path (M.withRetention KeepAll . configure) input run
        integerJournalBound retained
        forM_ [(CarryoverEvery every singleTermWindow, ninth),
               (CarryoverAfter singleTermWindow, tenth)] $ \(policy, carryTerm) -> do
          (records, compacted) <- streamHistory @IntervalModel
            path (M.withRetention policy . configure) input run
          checkTermPostings terms retained records
          carryoverTerms compacted `shouldBe` ([carryTerm], [carryTerm])
          restored <- requireRight =<< restoreSpill @IntervalModel path run
          sameJournals restored retained `shouldBe` True

  it "restores the evaluator's settlement entries from every term" $
    withSpillPath $ \path -> do
      run <- runOf 8 10
      terms <- traverse termAt [8, 9, 10]
      (_, retained) <- streamHistory @Closing path (M.withRetention KeepAll) closingSetup run
      map (\term -> hasNote Settlement term retained) terms `shouldBe` [True, True, True]
      (records, compacted) <- streamHistory @Closing
        path (M.withRetention (CarryoverAfter singleTermWindow)) closingSetup run
      checkTermPostings terms retained records
      carryoverTerms compacted `shouldBe` ([lastTerm run], [])
      restored <- requireRight =<< restoreSpill @Closing path run
      map (\term -> hasNote Settlement term restored) terms `shouldBe` [True, True, True]
      sameJournals restored retained `shouldBe` True

  it "requires a record even for a term whose two journals are empty" $
    withSpillPath $ \path -> do
      run <- runOf 8 10
      silent <- termAt 9
      final <- termAt 10
      (records, retained) <- streamHistory @Production path id (productionSetup (Just silent)) run
      journals <- requireJust "empty period had no record" (lookup silent records)
      HashMap.null (Journal.toMap (M.accountJournal journals)) `shouldBe` True
      HashMap.null (Journal.toMap (M.contractJournal journals)) `shouldBe` True
      restored <- requireRight =<< restoreSpill @Production path run
      sameJournals restored retained `shouldBe` True
      writeRecords path (filter ((/= silent) . fst) records)
      result <- restoreSpill @Production path run
      result `shouldSpillFail` SpillUnexpected final

  describe "file completeness" completenessSpec
  describe "note validation" noteSpec
  describe "run range and opening validation" openingSpec
  it "rejects a RowsOnly chunk with a user IOError" $
    withSpillPath $ \path -> do
      term <- termAt 8
      let chunk = M.TermChunk @Production term [] Nothing
      withBinaryFile path WriteMode (\handle -> spillChunk handle chunk)
        `shouldThrow` isUserError
      Bytes.readFile path >>= (\bytes -> bytes `shouldBe` Bytes.empty)
  spillExampleSpec

lastTerm :: Run Term -> Term
lastTerm = snd . runTerms

writeRecords :: FilePath -> [(Term, M.Journals Production)] -> IO ()
writeRecords path = Bytes.writeFile path . foldMap encode

completenessSpec :: Spec
completenessSpec = do
  forM_ [ ("rejects a missing first term", [9, 10], SpillUnexpected, 9)
        , ("rejects a missing middle term", [8, 10], SpillUnexpected, 10)
        , ("rejects a missing last term", [8, 9], SpillMissing, 10)
        , ("rejects an extra term", [8, 9, 10, 11], SpillUnexpected, 11)
        , ("rejects reordered terms", [8, 10, 9], SpillUnexpected, 10)
        , ("rejects an identical duplicate", [8, 9, 9, 10], SpillUnexpected, 9)
        , ("rejects an empty file", [], SpillMissing, 8) ] $ \(label, numbers, problem, number) ->
    it label $ withSpillPath $ \path -> do
      run <- runOf 8 10
      terms <- traverse termAt numbers
      expected <- problem <$> termAt number
      writeRecords path [(term, emptyJournals @Production) | term <- terms]
      result <- restoreSpill @Production path run
      result `shouldSpillFail` expected
  it "reports the trailing byte offset and the number of complete records" $
    withSpillPath $ \path -> do
      run <- runOf 8 10
      terms <- traverse termAt [8, 9, 10]
      let complete = foldMap (encode . (, emptyJournals @Production)) terms
      Bytes.writeFile path (complete <> Bytes.singleton 255)
      result <- restoreSpill @Production path run
      shouldFailDecoding (Bytes.length complete) 3 result
  it "reports the decoder's offset inside a truncated final record" $
    withSpillPath $ \path -> do
      run <- runOf 8 10
      terms <- traverse termAt [8, 9]
      let prefix = foldMap (encode . (, emptyJournals @Production)) terms
          partial = encode (lastTerm run)
      Bytes.writeFile path (prefix <> partial)
      result <- restoreSpill @Production path run
      shouldFailDecoding (Bytes.length prefix + Bytes.length partial) 2 result

shouldFailDecoding :: Show t => Int64 -> Int -> Either (SpillError t) a -> Expectation
shouldFailDecoding expectedOffset expectedCount result = case result of
  Left (SpillUndecodable offset count message) -> do
    (offset, count) `shouldBe` (expectedOffset, expectedCount)
    null message `shouldBe` False
  Left problem -> expectationFailure ("Expected SpillUndecodable, got " <> show problem)
  Right _ -> expectationFailure "Expected SpillUndecodable"

noteEntry :: (KitEvent Event, Term) -> Journal.Journal (NoteT Production) Double AccountBase
noteEntry note = (1 Algebra..@ (Base.Not Base.:< goods)) Journal..| note

noteSpec :: Spec
noteSpec = do
  forM_ [("accounts", \journal -> M.Journals journal mempty),
         ("contracts", M.Journals mempty)] $ \(label, book) -> describe label $ do
    it "rejects Carryover in the first record" $ do
      run <- runOf 8 9
      term <- termAt 8
      restoreJournals @Production run [(term, book (noteEntry (Carryover, term)))]
        `shouldSpillFail` SpillForeignNote term
    it "rejects Carryover in a later record" $ do
      run <- runOf 8 9
      first <- termAt 8
      later <- termAt 9
      restoreJournals @Production run
        [(first, emptyJournals), (later, book (noteEntry (Carryover, later)))]
        `shouldSpillFail` SpillForeignNote later
    it "rejects another term's note in a later record" $ do
      run <- runOf 8 9
      first <- termAt 8
      later <- termAt 9
      restoreJournals @Production run
        [(first, emptyJournals), (later, book (noteEntry (Init, first)))]
        `shouldSpillFail` SpillForeignNote later
  it "checks a record's term before its notes" $ do
    run <- runOf 8 9
    later <- termAt 9
    restoreJournals @Production run [(later, M.Journals (noteEntry (Carryover, later)) mempty)]
      `shouldSpillFail` SpillUnexpected later

openingSpec :: Spec
openingSpec = do
  it "rejects an invalid run before decoding the file" $
    withSpillPath $ \path -> do
      end <- termAt (2 ^ (40 :: Int))
      let run = Run (end, end) 1729
          problem = EvalInvariant $ Located (Just (Text.pack (show end))) Nothing Nothing Nothing
            "run term range: a bound or the last term's successor is outside the domain"
      Bytes.writeFile path (Bytes.singleton 255)
      restoreJournals @Production run [] `shouldSpillFail` SpillInvalidRun problem
      result <- restoreSpill @Production path run
      result `shouldSpillFail` SpillInvalidRun problem
  it "rejects an empty run and leaves its opening available in finalJournals" $
    withSpillPath $ \path -> do
      run <- runOf 8 7
      start <- termAt 8
      let input = (productionSetup Nothing) { setupAccounts = C.atStart [move 2] }
      (records, retained) <- streamHistory @Production path id input run
      map fst records `shouldBe` []
      hasNote Init start retained `shouldBe` True
      restoreJournals @Production run records `shouldSpillFail` SpillEmptyRun
      Bytes.writeFile path (Bytes.singleton 255)
      result <- restoreSpill @Production path run
      result `shouldSpillFail` SpillEmptyRun
  forM_ [ ("initial ledger", \opening input -> input { setupAccounts = opening })
        , ("initial contracts", \opening input -> input { setupContracts = opening }) ] $
    \(source, configure) -> it ("rejects reserved Carryover notes in " <> Text.unpack source) $ do
      run <- runOf 8 9
      first <- termAt 8
      let opening = C.openWith (pure [((Carryover, first), move 2)])
          input = configure opening (productionSetup Nothing)
          expected = Located (Just (Text.pack (show first))) Nothing Nothing (Just source)
            "Carryover notes are reserved for the evaluator"
      case M.runModel @Production input run M.finalJournals of
        Left (M.SimulationFailed (M.RunFailed (EvalInvariant actual))) -> actual `shouldBe` expected
        Left other -> expectationFailure ("Unexpected run failure: " <> show other)
        Right _ -> expectationFailure "Opening with Carryover succeeded"

-- | Keep recent terms in memory and restore the complete history from the spill.
runAndRestore :: FilePath -> SampleInput -> Run Term
              -> IO (Either (SpillError Term) (M.Journals Leontief))
runAndRestore path input run = do
  window <- either (fail . show) pure (mkWindowLength 2)
  outcome <- withBinaryFile path WriteMode $ \handle ->
    M.streamModelWith @Leontief (M.withRetention (CarryoverAfter window))
      input run (M.observeTotal M.TermEnd "gdp" gdp) M.RowsAndEntries
      (\chunk -> writeRows (M.chunkRows chunk) >> spillChunk handle chunk)
  case outcome of
    Left failure -> fail (show failure)
    Right _ -> restoreSpill @Leontief path run

-- | The example's output indicator sums the two firms' product stocks.
gdp :: Readers (NoteT Leontief) AccountBase -> Double
gdp book = sum
  [ getSigned (readNet book (Products, Good firm, Owner firm, Amount))
  | firm <- [1, 2] ]

writeRows :: [M.Obs Leontief] -> IO ()
writeRows _ = pure ()

spillExampleSpec :: Spec
spillExampleSpec = it "runs the spill driver example and restores its KeepAll history" $
  withSpillPath $ \path -> do
    input <- sampleInput leontief 4 2
    run <- runOf 0 3
    report <- requireRight (M.runModel @Leontief input run M.finalJournals)
    retained <- requireJust "no KeepAll journals for the example" (M.reportJournals report)
    window <- requireRight (mkWindowLength 2)
    carryTerm <- termAt 2
    carryReport <- requireRight $
      M.runModelWith @Leontief (M.withRetention (CarryoverAfter window)) input run M.finalJournals
    compacted <- requireJust "no carryover journals for the example" (M.reportJournals carryReport)
    carryoverTerms compacted `shouldBe` ([carryTerm], [])
    restored <- requireRight =<< runAndRestore path input run
    sameJournals restored retained `shouldBe` True
