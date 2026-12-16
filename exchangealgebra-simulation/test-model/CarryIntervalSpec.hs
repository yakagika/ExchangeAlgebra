{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Exercise the carryover interval laws on both ledgers in the model test suite.
-- The evaluator runs simultaneous and ordered stages whose choices use net indexes and flows.
-- Read the fixture and the comparison helpers, then 'carryIntervalSpec' for the assertions.
module CarryIntervalSpec
  ( carryIntervalSpec
  , Amounts(..)
  , IntervalModel
  , intervalSetup
  , integerJournalBound
  ) where

import Control.DeepSeq (NFData)
import Control.Monad (foldM, forM_, when)
import Data.Binary (Binary, encode)
import Data.ByteString.Lazy (ByteString)
import qualified Data.HashMap.Strict as HashMap
import Data.Hashable (Hashable)
import Data.List (nub, sort)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)
import System.Random (genWord64)
import Test.Hspec ( Expectation
                  , describe
                  , it
                  , shouldBe
                  , shouldNotBe
                  , shouldSatisfy )
import qualified Test.Hspec as Hspec
import Test.QuickCheck (NonNegative(..), property)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Cash, Products))
import ExchangeAlgebra.Algebra.Base ( BasePart
                                    , CountUnit(Amount, Dollar)
                                    , Element(wildcard)
                                    , Hat(HatNot)
                                    , HatBase((:<)) )
import ExchangeAlgebra.Algebra.Posting (PostSide(HatSide, NotSide))
import qualified ExchangeAlgebra.Algebra.Posting as Posting
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Simulation.Context as C
import ExchangeAlgebra.Simulation.Eval.Internal ( Boundary
                                                , Ledgers(..)
                                                , Par(ParChunk, Sequential)
                                                , Run(Run)
                                                , Setup(..)
                                                , Spec
                                                , boundaryLedgers
                                                , initialWorld
                                                , runAll )
import qualified ExchangeAlgebra.Simulation.Internal as I
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..), entries)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Record ( HK
                                         , Keep(Keep)
                                         , TermField(blank)
                                         , Val )
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology (AccountJournal)
import ExchangeAlgebra.Simulation.Template.Trade.Contract ( ContractBase
                                                          , ContractKey
                                                          , Purpose(Material)
                                                          , fulfilEntry
                                                          , issueEntry
                                                          , mkSelfContractKey )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                                           , AccountKey
                                                           , Good(Good)
                                                           , Owner(Owner)
                                                           , SectorId(SectorId) )
import ExchangeAlgebra.Simulation.Types ( At(AtTermEnd)
                                        , KitEvent(Carryover, Init, Model, Settlement)
                                        , NoteT
                                        , NumericError
                                        , Readers(readComponent, readFlow, readNet, readQuery)
                                        , Signed(..)
                                        , Term
                                        , TermNote(carryoverNote)
                                        , TimeAxis(nextTerm, prevTerm)
                                        , WindowLength
                                        , mkWindowLength
                                        , singleTermWindow
                                        , toTerm
                                        , unTerm
                                        , unWindowLength )

import ExecutionBits (boundaryBits, observationBits, stepAll)
import KitFixture (requireRight, termAt)
import qualified Oracle

------------------------------------------------------------------
-- * Net-only stochastic fixture
------------------------------------------------------------------

-- | Integer amounts permit exact balance checks; decimal amounts expose closing residuals.
data Amounts
  = Integers -- ^ Exactly representable amounts for L4.
  | Decimals -- ^ Nonbinary fractions and exact closing residuals for L1--L3.
  deriving stock (Eq, Show)

-- | Every action records its exact input bits, environment, common value, and chosen amount.
newtype Trace = Trace [ByteString]
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

instance TermField Trace where
  blank = Trace []

-- | Stage history and an independently recomputed term-end net reading.
data State f = State
  { trace   :: HK f Trace -- ^ Accumulated action inputs and outputs.
  , derived :: HK f Trace -- ^ Net-only derivation at the ending term.
  } deriving stock (Generic)

deriving stock instance Eq (State Val)
deriving stock instance Show (State Val)
deriving anyclass instance Binary (State Val)
deriving anyclass instance NFData (State Val)

-- | Actions write only their carried history.
newtype Write = Write { trace :: Trace }
  deriving stock (Generic)
  deriving anyclass (NFData)

-- | The two active stages of the fixture, in execution order.
data IntervalEvent
  = Accumulate      -- ^ Add to both ledgers and open and close a term-specific contract.
  | CancelTransient -- ^ Reverse the temporary accounting entry.
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

-- | A three-agent model with accounting and cohort contracts.
data IntervalModel

instance M.ModelSig IntervalModel where
  type EventT  IntervalModel = IntervalEvent
  type KeyT    IntervalModel = SectorId
  type BaseT   IntervalModel = AccountBase
  type CBaseT  IntervalModel = ContractBase
  type ParamsT IntervalModel = Amounts
  type CommonT IntervalModel = Double
  type EnvT    IntervalModel = Double
  type RecordT IntervalModel = State
  emptyEnv _ = 0
  initialState = pure (State blank blank)
  records = C.RecordRules State
    { trace   = C.stageWritten Keep
    , derived = C.recompute AtTermEnd deriveNet }
  stageOf _ Accumulate      = C.stageThen (act Accumulate) (C.derive environment)
  stageOf _ CancelTransient = C.stageInTurn order (act CancelTransient)
  sharedUpdate _ _ _ book _ _ previous = Right
    (previous + getSigned (readNet book (cash (SectorId 1))) / 16)

-- | Three nonconsecutive keys ensure actor identity differs from random-stream position.
actors :: [SectorId]
actors = map SectorId [1, 3, 7]

-- | A persistent balance per actor, used to decide future postings.
cash :: SectorId -> AccountKey
cash (SectorId actor) = (Cash, Good 0, Owner actor, Dollar)

-- | A fresh accounting base each term, canceled by the second stage that same term.
transient :: SectorId -> Term -> AccountKey
transient (SectorId actor) term = (Products, Good (unTerm term), Owner actor, Amount)

-- | Contract balances that remain open throughout the run.
persistent :: SectorId -> ContractKey
persistent actor = materialContract actor (Good 0) (toTerm 0)

-- | A different cohort each term; the decimal fixture leaves an exact journal residual.
closed :: SectorId -> Term -> ContractKey
closed actor term = materialContract actor (Good 1) term

-- | Construct a fixture's material contract between an actor and itself.
-- Invariant: 'Material' is a concrete, non-capital purpose accepted by 'mkSelfContractKey'.
materialContract :: SectorId -> Good -> Term -> ContractKey
materialContract actor good term = case mkSelfContractKey actor good Material term () of
  Left problem -> error ("fixture contract must have a concrete material purpose: " <> show problem)
  Right key    -> key

-- | Keep patch and record selectors unambiguous.
history :: State Val -> Trace
history (State value _) = value

-- | Preserves every bit of a signed index reading.
signedBits :: Signed -> Word64
signedBits = castDoubleToWord64 . getSigned

-- | Net-only term-end derivation; it never observes zero-base membership or side totals.
deriveNet :: C.Look IntervalModel Trace
deriveNet = do
  actor <- C.me
  book  <- C.accounts
  ties  <- C.contracts
  pure $ Trace [encode (signedBits (readNet book (cash actor)),
                       signedBits (readNet ties (persistent actor)))]

-- | Derive the next stage's environment from its committed accounting net.
environment :: C.Look IntervalModel Double
environment = do
  actor <- C.me
  book  <- C.accounts
  pure (getSigned (readNet book (cash actor)))

-- | A balance-dependent order reads the frozen entrance of the ordered stage.
order :: C.Turns IntervalModel
order = C.turnsBy $ do
  book <- C.accounts
  pure $ ordered (getSigned (readNet book (cash (SectorId 1))))
  where
    ordered :: Double -> [SectorId]
    ordered value
      | even (floor value :: Integer) = actors
      | otherwise                     = reverse actors

-- | Post an entrance-net and random-dependent amount to both ledgers in each kind of stage.
--
-- > reads     own entrance nets, current flow, nonzero components, environment, common, history
-- > computes  bounded integer increment, or the same increment plus one decimal tenth
-- > posts     both ledgers; first stage also opens and closes a term-specific contract
-- > record    appends the exact inputs and chosen amount to the actor's history
act :: IntervalEvent -> C.Act IntervalModel Write
act event = do
  actor      <- C.me
  term       <- C.now
  amounts    <- C.param id
  generated  <- C.generator
  book       <- C.accounts
  ties       <- C.contracts
  previous   <- C.self
  common     <- C.shared
  derivedEnv <- C.env

  let accountNet :: Double
      accountNet = getSigned (readNet book (cash actor))

      contractNet :: Double
      contractNet = getSigned (readNet ties (persistent actor))

      word :: Word64
      word = fst (genWord64 generated)

      -- Keep every posting small while making entrance state and the random stream observable.
      increment :: Double
      increment = fromInteger (floor (abs accountNet + abs contractNet) `mod` 17)
                + fromIntegral (word `mod` 23)
                + adjustment amounts

      adjustment :: Amounts -> Double
      adjustment Integers = 1
      adjustment Decimals = 1.1

      earlier :: [ByteString]
      Trace earlier = history previous

      owner :: Owner
      owner = case actor of SectorId number -> Owner number

      -- Ignore removed zero bases and compare the remaining component balances in key order.
      component :: [(AccountKey, Word64)]
      component = sort [ (key, signedBits value)
                       | (key, value) <- HashMap.toList (readComponent book owner)
                       , value /= 0 ]

      -- Read this term's first-stage inflow from the current stage's frozen entrance.
      flow :: [(AccountKey, Double)]
      flow = readFlow book
                      (Model Accumulate, term)
                      owner
                      NotSide
                      (HatNot :< cash actor)

      -- Record exact decision inputs and the chosen increment for later bitwise comparisons.
      sample :: ByteString
      sample = encode
        ( event
        , term
        , word
        , castDoubleToWord64 accountNet
        , castDoubleToWord64 contractNet
        , castDoubleToWord64 increment
        , castDoubleToWord64 common
        , castDoubleToWord64 derivedEnv
        , component
        , [(key, castDoubleToWord64 value) | (key, value) <- flow] )

  C.post (increment C..@ (C.Not C.:< cash actor))
  C.postContract (issueEntry (persistent actor) increment)

  case event of
    Accumulate      -> do
      C.post (3 C..@ (C.Not C.:< transient actor term))
      C.postContract (issueEntry (closed actor term) 1)
      case amounts of
        Integers -> C.postContract (fulfilEntry (closed actor term) 1)
        Decimals -> do
          C.postContract (fulfilEntry (closed actor term) 0.1)
          C.postContract (fulfilEntry (closed actor term) 0.9)
    CancelTransient -> C.post (3 C..@ (C.Hat C.:< transient actor term))

  pure $ Write $ Trace (earlier <> [sample])

------------------------------------------------------------------
-- * Execution and bit projections
------------------------------------------------------------------

-- | A checked model with nonzero openings on both books and the requested execution strategy.
build :: Amounts -> Par -> LedgerPolicy -> IO (Spec IntervalModel)
build amounts strategy policy = do
  model <- requireRight $ M.mkModel @IntervalModel (intervalSetup amounts)

  requireRight
    $ M.specOf
    $ M.withRetention policy
    $ M.withParallel strategy model

-- | Opening and inputs shared with the spill laws.
intervalSetup :: Amounts -> Setup IntervalModel
intervalSetup amounts = Setup
  { setupParams    = amounts
  , setupAgents    = Map.fromList [(actor, ()) | actor <- actors]
  , setupShared    = 7
  , setupAccounts  = C.atStart [8 C..@ (C.Not C.:< cash actor) | actor <- actors]
  , setupContracts = C.atStart [issueEntry (persistent actor) 16 | actor <- actors] }

-- | Term 8 distinguishes calendar terms from all requested run-relative intervals.
runFor :: Int -> Int -> IO (Run Term)
runFor count seed = do
  first <- termAt 8
  final <- termAt (8 + count - 1)
  pure (Run (first, final) seed)

-- | Return actual chronological observations and the final boundary.
execute :: Spec IntervalModel -> Run Term -> IO ([M.Snapshot IntervalModel], Boundary IntervalModel)
execute spec run = do
  (reversed, final) <- requireRight (runAll spec run (flip (:)) [])

  pure (reverse reversed, final)

-- | Both complete ledgers, including journal and every stored index.
ledgerBits :: Ledgers IntervalModel -> ByteString
ledgerBits ledgers = encode (encode (accountLedger ledgers), encode (contractLedger ledgers))

-- | The term whose flows remain in a snapshot; NextBoundary precedes the next flow reset.
flowTerm :: M.Snapshot IntervalModel -> Term
flowTerm point = case M.snapWhen point of
  M.NextBoundary -> prevTerm (M.snapTerm point)
  _ -> M.snapTerm point

-- | Net and current-flow projections ignore zero-base membership, as L1 requires.
-- Exact Word64 values keep signed zero and every low bit observable.
readerBits :: (Journal.Note n, Indexed.Partition b, Binary (BasePart b), Binary (Indexed.PartKey b))
           => b
           -> [BasePart b]
           -> [Indexed.PartKey b]
           -> [n]
           -> Readers n b
           -> ByteString
readerBits query bases components notes book = encode
  ( [(base, signedBits (readNet book base)) | base <- bases]
  , [(key, sort [(base, signedBits value)
                | (base, value) <- HashMap.toList (readComponent book key), value /= 0])
    | key <- components]
  , [(key, [(base, signedBits value)
           | (base, value) <- readQuery book key query, value /= 0])
    | key <- components]
  , [[(base, castDoubleToWord64 value)
      | (base, value) <- readFlow book
                                  note
                                  key
                                  side
                                  query]
    | note <- notes, key <- components, side <- [NotSide, HatSide]] )

-- | Every base ever posted is taken from KeepAll, including already canceled bases.
readingBits :: Ledgers IntervalModel -> M.Snapshot IntervalModel -> ByteString
readingBits allLedgers point = encode
  ( readerBits (HatNot :< wildcard)
               accountBases
               owners
               notes
               (M.snapAccounts point)
  , readerBits (HatNot :< wildcard)
               contractBases
               pairs
               notes
               (M.snapContracts point)
  , encode (M.snapRecords point)
  , castDoubleToWord64 (M.snapShared point)
  , M.snapObserved point
  , M.snapWhen point
  , M.snapTerm point )
  where
    accountBases :: [AccountKey]
    accountBases = sort $ nub [base | (_, base, _) <- entries
                                (Indexed.journal (accountLedger allLedgers))]

    contractBases :: [ContractKey]
    contractBases = sort $ nub [base | (_, base, _) <- entries
                                 (Indexed.journal (contractLedger allLedgers))]

    owners :: [Owner]
    owners = [Owner number | SectorId number <- actors]

    pairs :: [(SectorId, SectorId)]
    pairs = [(actor, actor) | actor <- actors]

    notes :: [NoteT IntervalModel]
    notes = [(event, flowTerm point)
            | event <- [Init, Model Accumulate, Model CancelTransient, Settlement, Carryover]]

-- | Assert coverage before any paired traversal can silently truncate or become vacuous.
coverage :: Int -> Int -> [M.Snapshot IntervalModel] -> Expectation
coverage interval count points = do
  length points `shouldBe` 4 * count
  length ends `shouldBe` count
  length boundaries `shouldBe` count
  length multiples `shouldBe` count `div` interval
  length others `shouldBe` count - count `div` interval
  case interval of
    1 -> do
      length multiples `shouldBe` count
      length others `shouldBe` 0
    _ -> when (count /= interval - 1 && count /= interval) $ do
      length multiples `shouldSatisfy` (> 0)
      length others `shouldSatisfy` (> 0)
  where
    ends :: [M.Snapshot IntervalModel]
    ends = filter ((== M.TermEnd) . M.snapWhen) points

    boundaries :: [M.Snapshot IntervalModel]
    boundaries = filter ((== M.NextBoundary) . M.snapWhen) points

    -- Number observed boundaries independently; the evaluator's TermIx is never read here.
    multiples :: [M.Snapshot IntervalModel]
    multiples = [point | (number, point) <- zip (cycle [1..interval]) boundaries,
                         number == interval]

    others :: [M.Snapshot IntervalModel]
    others = [point | (number, point) <- zip (cycle [1..interval]) boundaries,
                      number /= interval]

-- | L3 checks the exact ledger operation at each observed boundary, including the final one.
checkBoundaries :: Int -> WindowLength -> [M.Snapshot IntervalModel] -> Expectation
checkBoundaries interval window points = do
  length ends `shouldBe` length boundaries
  sequence_ $ zipWith3 check
                       (cycle (replicate (interval - 1) False <> [True]))
                       ends
                       boundaries
  where
    ends :: [M.Snapshot IntervalModel]
    ends = filter ((== M.TermEnd) . M.snapWhen) points

    boundaries :: [M.Snapshot IntervalModel]
    boundaries = filter ((== M.NextBoundary) . M.snapWhen) points

    check :: Bool -> M.Snapshot IntervalModel -> M.Snapshot IntervalModel -> Expectation
    check isDue end next = do
      M.snapTerm next `shouldBe` nextTerm (M.snapTerm end)

      let before :: Ledgers IntervalModel
          before = I.snapshotLedgers end

          -- Walk back window - 1 terms to the first term of the inclusive retention window.
          cutoff :: Term
          cutoff = foldl (\term _ -> prevTerm term) (M.snapTerm end) [2..unWindowLength window]

          expired :: NoteT IntervalModel -> Bool
          expired note = snd note < cutoff

      expected <- case isDue of
        False -> pure before
        True -> do
          accounts <- requireRight
                    $ Indexed.carryBefore expired (carryoverNote cutoff) (accountLedger before)

          contracts <- requireRight
                     $ Indexed.carryBeforeClosing expired
                                                  (carryoverNote cutoff)
                                                  (contractLedger before)

          pure (Ledgers accounts contracts)

      ledgerBits (I.snapshotLedgers next) `shouldBe` ledgerBits expected

-- | Exact, normalized Rational maps are the independent L4 oracle, not the sequential index.
balanceBits :: Ledgers IntervalModel -> IO ByteString
balanceBits ledgers = do
  accounts  <- requireRight (Oracle.balanceMap (Indexed.journal (accountLedger ledgers)))
  contracts <- requireRight (Oracle.balanceMap (Indexed.journal (contractLedger ledgers)))
  pure $ encode (Map.filter (/= 0) accounts, Map.filter (/= 0) contracts)

-- | Bounds the entire original posting stream, not merely the compacted final journal.
integerBound :: Ledgers IntervalModel -> Expectation
integerBound ledgers = integerJournalBound $ M.Journals
  (Indexed.journal (accountLedger ledgers))
  (Indexed.journal (contractLedger ledgers))

-- | Checks the same exact-integer bound on the journals in a model report.
integerJournalBound :: M.Journals IntervalModel -> Expectation
integerJournalBound journals = do
  let amounts :: [Double]
      amounts = [value | (_, _, value) <- entries (M.accountJournal journals)]
             <> [value | (_, _, value) <- entries (M.contractJournal journals)]

  all (\value -> toRational value == fromInteger (round value)) amounts `shouldBe` True
  sum (map (abs . toRational) amounts) `shouldSatisfy` (< 2 ^ (53 :: Int))

------------------------------------------------------------------
-- * Interval laws
------------------------------------------------------------------

-- | Test one run and its reference policies, asserting coverage before all comparisons.
checkLaws :: Amounts -> Par -> (Int, Int, Int) -> Expectation
checkLaws amounts strategy (interval, windowSize, count) = do
  spacing                   <- requireRight (mkWindowLength interval)
  window                    <- requireRight (mkWindowLength windowSize)
  every                     <- build amounts strategy (CarryoverEvery spacing window)
  after                     <- build amounts strategy (CarryoverAfter window)
  keep                      <- build amounts strategy KeepAll
  run                       <- runFor count 1729
  (actual, _)               <- execute every run
  (reference, _)            <- execute after run
  (original, originalFinal) <- execute keep run
  coverage interval count actual
  coverage interval count reference
  coverage interval count original

  -- L1: the independent KeepAll stream supplies all historical bases, including zero ones.
  let allLedgers :: Ledgers IntervalModel
      allLedgers = boundaryLedgers originalFinal

  map (readingBits allLedgers) actual `shouldBe` map (readingBits allLedgers) reference

  -- L2: k=1 must retain every index and entry exactly as CarryoverAfter does.
  when (interval == 1) $
    map (ledgerBits . I.snapshotLedgers) actual `shouldBe`
      map (ledgerBits . I.snapshotLedgers) reference

  -- L3: initialWorld must leave both opening ledgers identical for every policy.
  initial         <- requireRight (initialWorld every run)
  originalInitial <- requireRight (initialWorld keep run)
  ledgerBits (boundaryLedgers initial) `shouldBe` ledgerBits (boundaryLedgers originalInitial)
  checkBoundaries interval window actual

  -- L4: integer stream bounds and independent exact balance maps at every next boundary.
  when (amounts == Integers) $ do
    integerBound allLedgers

    let boundaries :: [M.Snapshot IntervalModel] -> [M.Snapshot IntervalModel]
        boundaries = filter ((== M.NextBoundary) . M.snapWhen)

    actualBalances   <- traverse (balanceBits . I.snapshotLedgers) (boundaries actual)
    originalBalances <- traverse (balanceBits . I.snapshotLedgers) (boundaries original)
    actualBalances `shouldBe` originalBalances

-- | Extend P-04 across a bounded generated integer stream, including incomplete final intervals.
oracleLaw :: Int -> Int -> [Int] -> Bool
oracleLaw rawInterval rawWindow rawAmounts = case result of
  Left _       -> False
  Right checks -> and checks
  where
    -- Map generated values onto carryover intervals 1 through 5.
    interval :: Int
    interval = 1 + rawInterval `mod` 5

    -- Map generated values onto retention-window lengths 1 through 2.
    windowSize :: Int
    windowSize = 1 + rawWindow `mod` 2

    amounts :: [Double]
    amounts = map (fromInteger . (`mod` 1000) . abs . toInteger)
            $ take 15 (rawAmounts <> [1, 2, 3])

    result :: Either NumericError [Bool]
    result = case (mkWindowLength interval, mkWindowLength windowSize) of
      (Right spacing, Right window) -> do
        (_, _, checks) <- foldM (advance (CarryoverEvery spacing window))
                                (mempty, mempty, [])
                                (zip [1..] amounts)

        pure ((length checks == length amounts) : checks)
      _ -> pure [False]

    advance :: LedgerPolicy
            -> ( AccountJournal IntervalEvent Term AccountKey
               , AccountJournal IntervalEvent Term AccountKey
               , [Bool] )
            -> (Int, Double)
            -> Either NumericError ( AccountJournal IntervalEvent Term AccountKey
                                  , AccountJournal IntervalEvent Term AccountKey
                                  , [Bool] )
    advance policy (original, retained, checks) (completed, amount) = do
      let term :: Term
          term = toTerm (fromIntegral (7 + completed))

          posting :: C.Entries AccountBase
          posting = amount C..@ (C.Not C.:< cash (SectorId 1))

      checked <- case C.entriesPosting posting of
        Left _      -> pure Nothing
        Right value -> pure (Just value)

      case checked of
        Nothing    -> pure (original, retained, False : checks)
        Just value -> do
          let note :: (KitEvent IntervalEvent, Term)
              note = (Model Accumulate, term)

              added :: AccountJournal IntervalEvent Term AccountKey
              added = Posting.postingAlg value Journal..| note

              originalNext :: AccountJournal IntervalEvent Term AccountKey
              originalNext = original Journal..+ added

          next <- Oracle.applyLedgerPolicy policy
                                           completed
                                           term
                                           (retained Journal..+ added)

          same <- Oracle.balanceEq originalNext next
          pure (originalNext, next, same : checks)

-- | Check carryover interval laws for successful runs under both execution strategies.
-- L1 compares exact bits for outputs read from nets, flows, records, and the shared value.
-- L2 and L3 compare the Binary encodings of whole ledgers. L4 compares exact balances
-- when the original journals contain only integer amounts with an absolute sum below 2^53.
carryIntervalSpec :: Hspec.Spec
carryIntervalSpec = describe "CarryInterval" $ do
  forM_ [Integers, Decimals] $ \amounts ->
    forM_ [Sequential, ParChunk 2] $ \strategy ->
      forM_ [(interval, window, count)
            | interval <- [1, 2, 3, 5], window <- [1, 2]
            , count <- nub ([interval - 1 | interval > 1]
                         <> [interval, interval + 1, 2 * interval + 1])] $ \settings ->
        it (show (amounts, strategy, settings)) $
          checkLaws amounts strategy settings

  it "L1-L4 monthly interval: k=21, w=1, 43 terms" $
    checkLaws Integers Sequential (21, 1, 43)

  it "L1 is nontrivial: changing the seed changes observed nets" $ do
    spec       <- build Decimals Sequential KeepAll
    leftRun    <- runFor 7 1729
    rightRun   <- runFor 7 1730
    (_, left)  <- execute spec leftRun
    (_, right) <- execute spec rightRun

    let net :: Boundary IntervalModel -> AccountKey -> Signed
        net = Indexed.netAt . accountLedger . boundaryLedgers

    signedBits (net left (cash (SectorId 1))) `shouldNotBe`
      signedBits (net right (cash (SectorId 1)))

  it "L3 fixture has zero bases and nonzero exact closed-contract residuals" $ do
    spec        <- build Decimals Sequential KeepAll
    run         <- runFor 2 1729
    (points, _) <- execute spec run

    let ends :: [M.Snapshot IntervalModel]
        ends = filter ((== M.TermEnd) . M.snapWhen) points

    length ends `shouldBe` 2
    forM_ ends $ \point -> do
      let term :: Term
          term = M.snapTerm point

          ties :: Indexed.Ledger (NoteT IntervalModel) ContractBase
          ties = contractLedger (I.snapshotLedgers point)

      exact <- requireRight (Oracle.balanceMap (Indexed.journal ties))
      forM_ actors $ \actor@(SectorId number) -> do
        let accountComponent = readComponent (M.snapAccounts point) (Owner number)
            contractComponent = Indexed.component ties (actor, actor)

        readNet (M.snapAccounts point) (transient actor term) `shouldBe` Signed 0
        Indexed.netAt ties (closed actor term) `shouldBe` Signed 0
        HashMap.lookup (transient actor term) accountComponent `shouldBe` Just (Signed 0)
        HashMap.lookup (closed actor term) contractComponent `shouldBe` Just (Signed 0)
        Map.lookup (closed actor term) exact `shouldSatisfy` maybe False (/= 0)

  it "L4 fixture produces carryover entries in both ledgers, absent under KeepAll" $ do
    interval <- requireRight (mkWindowLength 2)
    every    <- build Integers Sequential (CarryoverEvery interval singleTermWindow)
    keep     <- build Integers Sequential KeepAll
    run      <- runFor 2 1729
    cutoff   <- termAt 9

    (_, retainedFinal) <- execute every run
    (_, originalFinal) <- execute keep run

    let retained = boundaryLedgers retainedFinal
        original = boundaryLedgers originalFinal

        carryoverEntries :: Indexed.Partition b => Indexed.Ledger (NoteT IntervalModel) b
                         -> [(Hat, BasePart b, Double)]
        carryoverEntries ledger = entries
                                $ Journal.projWithNote [carryoverNote cutoff]
                                $ Indexed.journal ledger

    carryoverEntries (accountLedger retained) `shouldSatisfy` (not . null)
    carryoverEntries (contractLedger retained) `shouldSatisfy` (not . null)
    carryoverEntries (accountLedger original) `shouldBe` []
    carryoverEntries (contractLedger original) `shouldBe` []

  it "whole and single-term stepping preserve every observation and final boundary bit" $ do
    interval <- requireRight (mkWindowLength 3)
    spec     <- build Decimals (ParChunk 2) (CarryoverEvery interval singleTermWindow)
    run      <- runFor 7 1729

    (whole, wholeFinal)     <- execute spec run
    (stepped, steppedFinal) <- requireRight (stepAll spec run)
    coverage 3 7 whole
    length stepped `shouldBe` length whole
    map observationBits stepped `shouldBe` map observationBits whole
    boundaryBits steppedFinal `shouldBe` boundaryBits wholeFinal

  it "P-04 generated integer posting streams preserve balances through interval carryover" $
    property $ \(NonNegative (rawInterval :: Int)) (NonNegative (rawWindow :: Int))
                (rawAmounts :: [Int]) -> oracleLaw rawInterval rawWindow rawAmounts
