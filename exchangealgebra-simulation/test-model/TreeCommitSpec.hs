{-# LANGUAGE CPP #-}

-- | Compare fixed-tree commits across strategies and check their numeric effects directly.
module TreeCommitSpec (treeCommitSpec) where

import Control.Monad (forM_, unless, when)
import Data.Bits ((.&.))
import qualified Data.ByteString.Lazy as Bytes
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Test.Hspec ( Spec
                  , describe
                  , expectationFailure
                  , it
                  , shouldBe
                  , shouldNotBe )

import ExchangeAlgebra.Algebra.Base (Hat(Hat, HatNot), HatBase((:<)))
import ExchangeAlgebra.Algebra.Posting (PostSide(NotSide))
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(CarryoverEvery, KeepAll), entries)
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Owner(Owner), SectorId(SectorId))
import ExchangeAlgebra.Simulation.Types ( KitEvent(Model, Settlement)
                                        , Readers(readFlow, readNet)
                                        , Signed(..)
                                        , SpecError(InvalidParallelChunk)
                                        , Term
                                        , mkWindowLength
                                        , singleTermWindow
                                        , toTerm )

import ExecutionBits (boundaryBits, observationBits, stepAll)
import KitFixture (requireRight, shouldSatisfyLeft)
import TreeCommitModel ( Amounts(..)
                       , Event(..)
                       , Memory(remembered)
                       , Schedule(..)
                       , TreeModel
                       , amounts
                       , cash
                       , contract
                       , fixture
                       , roundRobin
                       , sales
                       , treeSum )

-- | Chronological observations and the boundary after the final term.
type Results = ([M.Snapshot TreeModel], Eval.Boundary TreeModel)

-- | More agents than groups, so that 'M.withTreeCommit' makes groups of two and three agents. With
-- this number, the low bit of the net also differs between the sequential and the automatic commit,
-- so the next stage makes another decision.
count :: Int
count = 133

-- | The fixed number of groups of 'M.withTreeCommit', written out to pin the rounding of a run.
automaticGroups :: Int
automaticGroups = 61

-- | Three terms exercise carryover and repeated settlement.
run :: Eval.Run Term
run = Eval.Run (toTerm 0, toTerm 2) 1729

-- | Retain everything or carry at each term boundary.
policies :: IO [LedgerPolicy]
policies = do
  interval <- requireRight (mkWindowLength 1)
  pure [KeepAll, CarryoverEvery interval singleTermWindow]

-- | Collect every point in chronological order.
execute :: Eval.Spec TreeModel -> IO Results
execute spec = do
  (points, final) <- requireRight $ Eval.runAll spec run (flip (:)) []
  pure (reverse points, final)

-- | Preserve the complete observable state of each point and the last boundary.
bits :: Results -> ([Bytes.ByteString], Bytes.ByteString)
bits (points, final) = (map observationBits points, boundaryBits final)

-- | Check all stages, term ends, and boundaries for each evaluation strategy.
checkExecution :: IO ()
checkExecution = do
  keep <- policies
  forM_ keep $ \policy -> do
    let model = M.withRetention policy
              $ M.withTreeCommit
              $ fixture count Rounded AllStages

    spec      <- requireRight (M.specOf model)
    reference <- execute spec

    length (fst reference) `shouldBe` 15
    forM_ [Eval.Sequential, Eval.ParChunk 1, Eval.ParChunk 4] $ \strategy -> do
      configured <- requireRight
                  $ M.specOf
                  $ M.withParallel strategy model
      full       <- execute configured
      stepped    <- requireRight (stepAll configured run)

      checkBits reference full
      checkBits reference stepped

-- | Report the failing projection without printing the entire serialized run.
checkBits :: Results -> Results -> IO ()
checkBits expected actual = do
  let (expectedPoints, expectedEnd) = bits expected
      (actualPoints, actualEnd)     = bits actual

  unless (actualPoints == expectedPoints) $ expectationFailure "observation bits differ"
  unless (actualEnd == expectedEnd) $ expectationFailure "boundary bits differ"

-- | Find the only observation of a phase in a term.
point :: Term -> M.When Event -> Results -> IO (M.Snapshot TreeModel)
point term phase (points, _) = case filter matches points of
  [found] -> pure found
  _       -> expectationFailure ("missing or repeated " ++ show phase) >> fail "snapshot"
  where
    matches :: M.Snapshot TreeModel -> Bool
    matches p = M.snapTerm p == term && M.snapWhen p == phase

-- | Inspect the first term, before a carryover can replace its notes.
firstTerm :: Term
firstTerm = toTerm 0

-- | Check the shared bases, both flows, every derived pair, and the next stage's decision.
checkReadings :: Int
              -> Double
              -> Double
              -> Double
              -> Results
              -> IO ()
checkReadings agents account tie flow results = do
  first  <- point firstTerm (M.After Collect) results
  second <- point firstTerm (M.After Respond) results

  let book         = M.snapAccounts first
      ties         = M.snapContracts first
      note         = (Model Collect, firstTerm)
      owner        = Owner 1
      sector       = SectorId 1
      accountFlow  = readFlow book note owner NotSide (HatNot :< sales)
      contractFlow = readFlow ties note (sector, sector) NotSide (HatNot :< contract)
      observed     = [(asBits a, asBits b) | (a, b) <- M.snapObserved first]
      response     = M.snapAccounts second

  let accountNet   = getSigned (readNet book sales)
      contractNet  = getSigned (readNet ties contract)
      cashNet      = getSigned (readNet response cash)
      expectedCash = factor account * flow

  asBits accountNet `shouldBe` asBits account
  asBits contractNet `shouldBe` asBits tie
  map toBits accountFlow `shouldBe` [(sales, asBits flow)]
  map toBits contractFlow `shouldBe` [(contract, asBits flow)]
  observed `shouldBe` replicate agents (asBits account, asBits tie)
  asBits cashNet `shouldBe` asBits expectedCash
  where
    asBits :: Double -> Word64
    asBits = castDoubleToWord64

    toBits :: (a, Double) -> (a, Word64)
    toBits (key, value) = (key, asBits value)

-- | The least significant bit selects the cash multiplier, independently of the action.
factor :: Double -> Double
factor value = fromIntegral (1 + (castDoubleToWord64 value .&. 1))

-- | Change only the number of groups, passing the updated description through validation.
withGroups :: Int -> Eval.ModelSpec TreeModel -> IO (Eval.Spec TreeModel)
withGroups groups input = requireRight
                        $ Eval.mkSpec input { Eval.msCommit = Eval.CommitTree groups }

-- | Check each explicit number of groups and the automatic choice against the same input.
checkValues :: IO ()
checkValues = do
  let model      = fixture count Rounded AllStages
      values     = amounts Rounded count
      sequential = foldl' (+) 0 values

  defaultSpec <- requireRight (M.specOf model)
  automatic   <- requireRight
               $ M.specOf
               $ M.withTreeCommit model
  ordinary    <- execute defaultSpec

  let Eval.Spec input = defaultSpec
      account         = foldl' (+) 2 values
      tie             = foldl' (+) 4 values

  checkReadings count account tie sequential ordinary
  forM_ [1, 3, 7, count, count + 5] $ \groups -> do
    spec    <- withGroups groups input
    results <- execute spec

    let flow = treeSum (roundRobin groups values)

    checkReadings count (2 + flow) (4 + flow) flow results
    unless (groups == 1) $
      castDoubleToWord64 flow `shouldNotBe` castDoubleToWord64 sequential

  autoResults <- execute automatic
  let autoFlow = treeSum (roundRobin automaticGroups values)
  checkReadings count (2 + autoFlow) (4 + autoFlow) autoFlow autoResults
  factor (2 + autoFlow) `shouldNotBe` factor (2 + sequential)

-- | Closing must reverse the committed sales flow, excluding the opening balance.
closing :: M.Snapshot TreeModel -> [Word64]
closing end =
  [ castDoubleToWord64 value
  | (Hat, key, value) <- entries note
  , key == sales ]
  where
    note = Journal.fromMap (HashMap.filterWithKey selected journal)
    journal = Journal.toMap (M.snapJournal end)

    selected :: (KitEvent Event, Term) -> a -> Bool
    selected key _ = key == (Settlement, firstTerm)

-- | The sequential and tree flows produce distinct reversals.
checkClosing :: IO ()
checkClosing = do
  let model  = fixture count Rounded AllStages
      values = amounts Rounded count
      flow   = treeSum (roundRobin automaticGroups values)

  ordinary <- requireRight (M.specOf model)
  tree     <- requireRight
            $ M.specOf
            $ M.withTreeCommit model

  defaultEnd <- execute ordinary >>= point firstTerm M.TermEnd
  treeEnd    <- execute tree >>= point firstTerm M.TermEnd

  closing treeEnd `shouldBe` [castDoubleToWord64 flow]
  let sequential = foldl' (+) 0 values

  closing defaultEnd `shouldBe` [castDoubleToWord64 sequential]
  closing treeEnd `shouldNotBe` closing defaultEnd

-- | The balance at the first term end, after checking that every record keeps it.
recordedCash :: Results -> IO Double
recordedCash results = do
  end  <- point firstTerm M.TermEnd results
  next <- point (toTerm 1) M.NextBoundary results

  let balance :: Double
      balance = getSigned (readNet (M.snapAccounts end) cash)

  map remembered (Map.elems (M.snapRecords next)) `shouldBe` replicate count balance
  pure balance

-- | The sequential and tree commits leave different balances in the records.
checkRecords :: IO ()
checkRecords = do
  let model = fixture count Rounded AllStages

  ordinary <- requireRight (M.specOf model)
  tree     <- requireRight
            $ M.specOf
            $ M.withTreeCommit model

  defaultCash <- execute ordinary >>= recordedCash
  treeCash    <- execute tree >>= recordedCash

  treeCash `shouldNotBe` defaultCash

-- | Exact sums and turn-only execution must preserve all bits under either policy.
checkAgreement :: Amounts -> Schedule -> IO ()
checkAgreement kind schedule = do
  keep <- policies
  forM_ keep $ \policy -> do
    let model = M.withRetention policy (fixture count kind schedule)

    ordinary <- requireRight (M.specOf model)
    tree     <- requireRight
              $ M.specOf
              $ M.withTreeCommit model

    expected <- execute ordinary
    actual   <- execute tree

    checkBits expected actual
    when (schedule == TurnsOnly) $ do
      final <- point firstTerm (M.After Turn) actual
      let readCash = readNet (M.snapAccounts final) cash
      -- From an empty account, the turns add 1 and 2 alternately.
      readCash `shouldBe` Signed 199

-- | The number of groups does not follow the number of agents, and the default makes none.
checkGroups :: IO ()
checkGroups = forM_ [1, 60, 61, 62, 1000] $ \agents -> do
  let model = fixture agents Integers AllStages

  Eval.Spec ordinary <- requireRight (M.specOf model)
  Eval.Spec tree     <- requireRight
                      $ M.specOf
                      $ M.withTreeCommit model

  Eval.msCommit ordinary `shouldBe` Eval.CommitSequential
  Eval.msCommit tree `shouldBe` Eval.CommitTree automaticGroups

-- | Around 61 agents, where the second round starts, the balances follow the automatic groups.
checkPopulations :: IO ()
checkPopulations = forM_ [1, 60, 61, 62] $ \agents -> do
  let model = M.withTreeCommit (fixture agents Rounded AllStages)

      flow :: Double
      flow = treeSum (roundRobin automaticGroups (amounts Rounded agents))

  results <- requireRight (M.specOf model) >>= execute
  checkReadings agents (2 + flow) (4 + flow) flow results

-- | Reject nonpositive numbers of groups at specification validation.
checkInvalid :: IO ()
checkInvalid = do
  let model = fixture count Rounded AllStages
  Eval.Spec input <- requireRight (M.specOf model)

  forM_ [0, -1] $ \groups ->
    shouldSatisfyLeft (Eval.mkSpec input { Eval.msCommit = Eval.CommitTree groups })
                      (== InvalidParallelChunk groups)

-- | Register all fixed-tree evaluator checks.
treeCommitSpec :: Spec
treeCommitSpec = describe "tree commit" $ do
  it "evaluation and stepping preserve every observation and boundary bit" checkExecution
  it "both ledgers and the derived response follow the chosen number of groups" checkValues
  it "settlement reverses the tree flow" checkClosing
  it "records keep the balances of the chosen commit" checkRecords
  it "exact inputs agree with sequential commit" $ checkAgreement Integers AllStages
  it "turns are still sequential" $ checkAgreement Rounded TurnsOnly
  it "the automatic choice has 61 groups for every population" checkGroups
  it "the balances follow 61 groups around the start of the second round" checkPopulations
  it "specification validation rejects nonpositive numbers of groups" checkInvalid
