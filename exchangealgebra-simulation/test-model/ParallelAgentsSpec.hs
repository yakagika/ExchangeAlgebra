{-# LANGUAGE CPP #-}

-- | Compare sequential and parallel evaluation of the same stage inputs.
module ParallelAgentsSpec (parallelAgentsSpec) where

import Control.Monad (forM_, unless, when)
import Data.Bits ((.&.))
import qualified Data.ByteString.Lazy as Bytes
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import System.Random (StdGen, uniformR)
import Test.Hspec ( Spec
                  , describe
                  , errorCall
                  , expectationFailure
                  , it
                  , shouldBe
                  , shouldThrow )

import ExchangeAlgebra.Algebra (Alg)
import ExchangeAlgebra.Algebra.Base (Hat(Hat, HatNot), HatBase((:<)))
import ExchangeAlgebra.Algebra.Posting (PostSide(NotSide))
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Simulation.Context as C
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(CarryoverEvery, KeepAll), entries)
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Random.Internal ( coordinateKey
                                                  , labelledGenerator
                                                  , seededGenerator )
import ExchangeAlgebra.Simulation.Template.Trade.Contract (ContractKey)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountBase, AccountKey, Owner(Owner),
                                                            SectorId(SectorId))
import ExchangeAlgebra.Simulation.Types ( AgentIx(..)
                                        , EvalError(EvalInvariant)
                                        , KitEvent(Model, Settlement)
                                        , Located(..)
                                        , Readers(readFlow, readNet)
                                        , Signed(..)
                                        , SpecError(EmptyPopulation, InvalidParallelChunk)
                                        , StageIx(..)
                                        , Term
                                        , TermIx(..)
                                        , mkWindowLength
                                        , singleTermWindow
                                        , toTerm )

import qualified CarryIntervalSpec as Interval
import ExecutionBits (boundaryBits, observationBits, stepAll)
import KitFixture (requireRight, shouldSatisfyLeft)
import SharedSalesModel ( Amounts(..)
                        , Event(..)
                        , Memory(remembered)
                        , SharedSales
                        , amounts
                        , cash
                        , contract
                        , fixture
                        , sales )

-- | Chronological observations and the boundary after the final term.
type Results = ([M.Snapshot SharedSales], Eval.Boundary SharedSales)

-- | Use enough agents to exercise several chunks and a rounding-sensitive response.
count :: Int
count = 133

-- | Three terms exercise carryover and repeated settlement.
run :: Eval.Run Term
run = Eval.Run (toTerm 0, toTerm 2) 1729

-- | Retain everything or carry at each term boundary.
policies :: IO [LedgerPolicy]
policies = do
  interval <- requireRight (mkWindowLength 1)
  pure [KeepAll, CarryoverEvery interval singleTermWindow]

-- | Collect every point in chronological order.
execute :: Eval.Spec SharedSales -> IO Results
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
    let model :: M.Model SharedSales
        model = M.withRetention policy
              $ fixture count Rounded

    spec      <- requireRight (M.specOf model)
    reference <- execute spec

    length (fst reference) `shouldBe` 15
    forM_ (id : parallelSettings ++ [inChunks 1]) $ \setting -> do
      configured <- requireRight
                  $ M.specOf
                  $ setting model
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
point :: Term -> M.When Event -> Results -> IO (M.Snapshot SharedSales)
point term phase (points, _) = case filter matches points of
  [found] -> pure found
  _       -> expectationFailure ("missing or repeated " ++ show phase) >> fail "snapshot"
  where
    matches :: M.Snapshot SharedSales -> Bool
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
      response     = M.snapAccounts second
      note :: (KitEvent Event, Term)
      note = (Model Collect, firstTerm)
      owner :: Owner
      owner = Owner 1
      sector :: SectorId
      sector = SectorId 1
      accountFlow :: [(AccountKey, Double)]
      accountFlow = readFlow book note owner NotSide (HatNot :< sales)
      contractFlow :: [(ContractKey, Double)]
      contractFlow = readFlow ties note (sector, sector) NotSide (HatNot :< contract)
      observed :: [(Word64, Word64)]
      observed = [(asBits a, asBits b) | (a, b) <- M.snapObserved first]

  let accountNet, contractNet, cashNet, expectedCash :: Double
      accountNet   = getSigned (readNet book sales)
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

-- | Closing must reverse the committed sales flow, excluding the opening balance.
closing :: M.Snapshot SharedSales -> [Word64]
closing end =
  [ castDoubleToWord64 value
  | (Hat, key, value) <- entries note
  , key == sales ]
  where
    note :: Journal.Journal (KitEvent Event, Term) Double AccountBase
    note = Journal.fromMap
         $ HashMap.filterWithKey selected journal
    journal :: HashMap.HashMap (KitEvent Event, Term) (Alg Double AccountBase)
    journal = Journal.toMap (M.snapJournal end)

    selected :: (KitEvent Event, Term) -> a -> Bool
    selected key _ = key == (Settlement, firstTerm)

-- | Reverse the first term's sales flow, excluding the opening balance.
checkClosing :: IO ()
checkClosing = do
  spec <- requireRight (M.specOf (fixture count Rounded))
  end  <- execute spec >>= point firstTerm M.TermEnd

  let flow :: Double
      flow = foldl' (+) 0 (amounts Rounded count)

  closing end `shouldBe` [castDoubleToWord64 flow]

-- | Every record keeps the cash balance at the first term end.
checkRecords :: IO ()
checkRecords = do
  spec    <- requireRight (M.specOf (fixture count Rounded))
  results <- execute spec
  end  <- point firstTerm M.TermEnd results
  next <- point (toTerm 1) M.NextBoundary results

  let balance :: Double
      balance = getSigned
              $ readNet (M.snapAccounts end) cash

  map remembered (Map.elems (M.snapRecords next)) `shouldBe` replicate count balance

-- | The largest number of groups of 'M.withParallelAgents', written out because no result shows it.
evaluationGroups :: Int
evaluationGroups = 244

-- | One agent, two, the numbers around the start of the second round, and groups of several agents.
populations :: [Int]
populations = [1, 2, evaluationGroups - 1, evaluationGroups, evaluationGroups + 1, 2001]

-- | 'M.withParallelAgents' keeps every bit of the sequential evaluation.
checkParallelAgents :: IO ()
checkParallelAgents = forM_ populations $ \agents -> do
  let model :: M.Model SharedSales
      model = fixture agents Rounded

  sequential <- requireRight (M.specOf model)
  parallel   <- requireRight
              $ M.specOf
              $ M.withParallelAgents model

  expected <- execute sequential
  actual   <- execute parallel

  length (fst expected) `shouldBe` 15
  checkBits expected actual

-- | Every agent acts once: the committed balances equal sums that do not use the evaluator.
checkEveryAgent :: IO ()
checkEveryAgent = forM_ populations $ \agents -> do
  let values :: [Double]
      values = amounts Rounded agents

  results <- requireRight (inParallel agents Rounded) >>= execute
  checkReadings agents
                (foldl' (+) 2 values)
                (foldl' (+) 4 values)
                (foldl' (+) 0 values)
                results

-- | A fixture that uses the automatic parallel evaluation.
inParallel :: Int -> Amounts -> Either SpecError (Eval.Spec SharedSales)
inParallel agents kind = M.specOf
                       $ M.withParallelAgents
                       $ fixture agents kind

-- | The random numbers of an agent do not depend on its group. The history of an agent in the final
-- records holds every number that it drew.
checkDraws :: IO ()
checkDraws = do
  model    <- requireRight
            $ M.mkModel
            $ Interval.intervalSetup Interval.Decimals
  expected <- finalBits model
  actual   <- finalBits (M.withParallelAgents model)

  unless (actual == expected) $ expectationFailure "boundary bits differ"
  where
    finalBits :: M.Model Interval.IntervalModel -> IO Bytes.ByteString
    finalBits model = do
      spec       <- requireRight (M.specOf model)
      (_, final) <- requireRight
                  $ Eval.runAll spec run (flip (:)) []
      pure (boundaryBits final)

-- | Every agent of a stage draws at the coordinate of the term, the stage, and its own position.
-- The expected numbers come from the documented derivation and not from another evaluation, so the
-- check also finds a wrong coordinate that all evaluations share.
checkCoordinates :: IO ()
checkCoordinates = forM_ (id : parallelSettings) $ \setting -> do
  spec <- responding (C.stage payDrawn)
        $ setting
        $ fixture count Integers
  results <- execute spec
  forM_ (zip [0 .. 2] (map toTerm [0 ..])) $ \(index, term) -> do
    snapshot <- point term (M.After Respond) results
    payments term snapshot `shouldBe` map (expected index) [0 .. count - 1]
  where
    payDrawn :: C.Act SharedSales ()
    payDrawn = do
      value <- C.draw label number
      C.post (value C..@ (C.Not C.:< cash))

    label :: Text.Text
    label = Text.pack "payment"

    number :: StdGen -> Double
    number = fromIntegral . fst . uniformR (1, 1000000 :: Int)

    -- The responding stage is the second of the schedule and has slot 1.
    expected :: Int -> Int -> Double
    expected index position = number (labelledGenerator generator label)
      where
        generator :: StdGen
        generator = seededGenerator
                  $ coordinateKey 1729 (TermIx index) 1 (AgentIx position)

    -- The payments of a term in the order of the agents.
    payments :: Term -> M.Snapshot SharedSales -> [Double]
    payments term snapshot =
      [ value
      | (_, key, value) <- entries (Journal.projWithNote [(Model Respond, term)] journal)
      , key == cash ]
      where
        journal = M.snapJournal snapshot

-- | Evaluate the agents in chunks of this size.
inChunks :: Int -> M.Model SharedSales -> M.Model SharedSales
inChunks size = M.withParallel (Eval.ParChunk size)

-- | The default evaluates the agents one at a time. Of several settings, the last one takes effect.
checkSetting :: IO ()
checkSetting = do
  Eval.evaluationGroups `shouldBe` evaluationGroups

  forM_ settings $ \(change, expected) -> do
    Eval.Spec input <- requireRight
                     $ M.specOf
                     $ change
                     $ fixture 2 Integers
    Eval.msPar input `shouldBe` expected
  where
    settings :: [(M.Model SharedSales -> M.Model SharedSales, Eval.Evaluation)]
    settings =
      [ (id, oneByOne)
      , (inChunks 4, chunksOfFour)
      , (M.withParallelAgents, Eval.EvaluateInGroups)
      , (M.withParallelAgents . inChunks 4, Eval.EvaluateInGroups)
      , (inChunks 4 . M.withParallelAgents, chunksOfFour)
      , (M.withParallel Eval.Sequential . M.withParallelAgents, oneByOne) ]

    oneByOne :: Eval.Evaluation
    oneByOne = Eval.EvaluateBy Eval.Sequential

    chunksOfFour :: Eval.Evaluation
    chunksOfFour = Eval.EvaluateBy (Eval.ParChunk 4)

-- | A description built from the parts of a model evaluates one agent at a time.
checkDescription :: IO ()
checkDescription = do
  let model :: M.Model SharedSales
      model = M.withParallelAgents
            $ fixture 2 Integers

  Eval.Spec input <- requireRight (M.specOf model)

  let bare :: Eval.ModelSpec SharedSales
      bare = Eval.modelSpec (M.modelSetup model)
                            (Eval.msRecord input)
                            (Eval.msBehavior input)
                            (Eval.msSettlement input)

  Eval.msPar bare `shouldBe` Eval.EvaluateBy Eval.Sequential

-- | A chunk size must be positive. As in a sequential run, a model without agents is rejected.
checkRejections :: IO ()
checkRejections = do
  forM_ [0, -1] $ \size -> do
    let chunked :: Either SpecError (Eval.Spec SharedSales)
        chunked = M.specOf
                $ inChunks size
                $ fixture 2 Integers

    shouldSatisfyLeft chunked (== InvalidParallelChunk size)
  shouldSatisfyLeft (inParallel 0 Integers) (== EmptyPopulation)

-- | An agent whose key is in the list fails with a message that names the key.
refuse :: [Int] -> C.Act SharedSales ()
refuse keys = do
  SectorId key <- C.me
  when (key `elem` keys) $ C.failWith (refusal key)

-- | The message of the agent with this key.
refusal :: Int -> Text.Text
refusal key = Text.pack ("refused by " <> show key)

-- | When several agents of a stage fail, the run reports the failure with the smallest key: with
-- one agent in every group, and with several. In the second case, the agent with key 246 belongs to
-- an earlier group than the agent with key 123, and the agent with key 367 to the same group.
checkFirstFailure :: IO ()
checkFirstFailure = forM_ [(200, [181, 62, 3, 120], 3), (2001, [1000, 367, 246, 123], 123)]
                  $ \(agents, keys, smallest) -> do
  let refusing :: Eval.Behavior SharedSales
      refusing = C.stage (refuse keys)

      failed :: SectorId
      failed = SectorId smallest

      expected :: EvalError
      expected = EvalInvariant Located
        { locTerm    = Just (shown firstTerm)
        , locStage   = Just (StageIx 2)
        , locAgent   = Just (shown failed)
        , locSource  = Nothing
        , locPayload = refusal smallest }

  spec <- responding refusing
        $ M.withParallelAgents
        $ fixture agents Integers
  shouldSatisfyLeft (Eval.runAll spec run (flip (:)) [])
                    (== expected)
  where
    shown :: Show a => a -> Text.Text
    shown = Text.pack . show

-- | The specification of a model with another behavior in its second stage.
responding :: Eval.Behavior SharedSales -> M.Model SharedSales -> IO (Eval.Spec SharedSales)
responding behavior model = do
  Eval.Spec input <- requireRight (M.specOf model)

  let changed :: Event -> Eval.Behavior SharedSales
      changed Respond = behavior
      changed event   = Eval.msBehavior input event

  requireRight (Eval.mkSpec input { Eval.msBehavior = changed })

-- | The two ways to evaluate agents in parallel.
parallelSettings :: [M.Model SharedSales -> M.Model SharedSales]
parallelSettings = [M.withParallelAgents, inChunks 4]

-- | The mean of the sales over the agents when a stage starts. The stage can compute it once, or
-- every agent can.
meanSales :: Monoid o => C.Ctx s o SharedSales Double
meanSales = do
  book    <- C.accounts
  members <- C.population
  let total :: Double
      total = getSigned (readNet book sales)
  pure (total / fromIntegral (Map.size members))

-- | Post cash that depends on a value of the whole stage and on the agent's key.
postShare :: Double -> C.Act SharedSales ()
postShare value = do
  SectorId key <- C.me
  C.post ((1 + value / fromIntegral key) C..@ (C.Not C.:< cash))

-- | A stage that computes a value once for all agents keeps every bit of the stage in which every
-- agent computes it.
checkSharedValue :: IO ()
checkSharedValue = do
  let model :: M.Model SharedSales
      model = fixture count Rounded

  expected <- responding perAgent model >>= execute
  forM_ (id : parallelSettings) $ \setting -> do
    actual <- responding once (setting model) >>= execute
    checkBits expected actual
  where
    perAgent :: Eval.Behavior SharedSales
    perAgent = C.stage (meanSales >>= postShare)

    once :: Eval.Behavior SharedSales
    once = C.stageWith meanSales postShare

-- | A sequential stage does not evaluate a part of the value that no agent reads. A parallel stage
-- evaluates the whole value before the agents act, so the exception of such a part comes before the
-- exceptions of the agents.
checkUnreadPart :: IO ()
checkUnreadPart = do
  let model :: M.Model SharedSales
      model = fixture count Integers

  expected <- responding readPart model >>= execute
  actual   <- responding (sharing (postShare . fst)) model >>= execute
  checkBits expected actual

  forM_ parallelSettings $ \setting -> do
    spec <- responding (sharing broken) (setting model)
    execute spec `shouldThrow` errorCall "unread part"
  where
    readPart :: Eval.Behavior SharedSales
    readPart = C.stage (postShare 1)

    sharing :: ((Double, Double) -> C.Act SharedSales ()) -> Eval.Behavior SharedSales
    sharing = C.stageWith (pure (1, error "unread part"))

    broken :: (Double, Double) -> C.Act SharedSales ()
    broken _ = error "an agent acted"

-- | Register the checks of the automatic parallel evaluation.
parallelAgentsSpec :: Spec
parallelAgentsSpec = describe "parallel agents" $ do
  it "the last setting takes effect, and the automatic one has at most 244 groups" checkSetting
  it "a description without settings evaluates one agent at a time" checkDescription
  it "chunk sizes below one and empty populations are rejected" checkRejections
  it "the automatic division keeps every observation and boundary bit" checkParallelAgents
  it "every agent posts once" checkEveryAgent
  it "every agent draws the same random numbers" checkDraws
  it "every agent draws at its own coordinate" checkCoordinates
  it "the reported failure has the smallest key" checkFirstFailure
  it "a value computed once for the stage gives the same bits" checkSharedValue
  it "a parallel stage evaluates the whole shared value first" checkUnreadPart
  it "evaluation and stepping preserve every observation and boundary bit" checkExecution
  it "settlement reverses the sales flow excluding the opening balance" checkClosing
  it "records keep the cash balance at term end" checkRecords
