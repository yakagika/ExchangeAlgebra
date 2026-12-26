{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TupleSections #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Outside the PVP stability guarantee. Low-level callers importing this module must run
-- their model's @checkRun@ themselves before calling 'initialWorld' or 'runAll'.
--
-- The evaluator: one pure interpreter over a model description (Definitions 2.2 and 4.3--4.6).
--
-- Layer: generic (knows no stage vocabulary; every model-specific type arrives through
-- 'ModelSig' and the 'TermNote' class). Depends on "ExchangeAlgebra.Simulation.Types",
-- "ExchangeAlgebra.Simulation.Record", and "ExchangeAlgebra.Simulation.Ledger"; used by every model
-- and driver.
--
-- Reading order: t'ModelSpec' (what a model author fills in, with 'modelSpec' defaults), 'mkSpec'
-- (validation), t'Run' and 'runAll' (execution), then the term phases
-- 'initialWorld', 'startTerm', 'runStages', and 'endTerm'.
module ExchangeAlgebra.Simulation.Eval.Internal
  ( -- * Constraints and stage callbacks
    Sig
  , StageOut(..)
  , Behavior(..)
  , Update(..)
  , SettlementSpec(..)
  , noSettlement
  , SharedUpdate
  , Par(..)
  , Evaluation(..)
  , evaluationGroups
  , Commit(..)
  , treeGroups
  , settleTerm
  , wrapLedgerError
  , StageFn
  , Stage(..)
    -- * Model description and run settings
  , Setup(..)
  , ModelSpec(..)
  , modelSpec
  , Run(..)
  , RunOf(..)
  , plainRun
  , validateRun
    -- * Validated specifications
  , Spec(..)
  , specStageNames
  , eventPosition
  , resolveEventPosition
  , specEventIndex
    -- * Error helpers for callbacks
  , liftNumeric
  , liftPosted
  , invariant
    -- * Validation
  , mkSpec
    -- * Evaluator state and term boundaries
  , Boundary(..)
  , Started(..)
  , ReadyToEnd(..)
  , Ledgers(..)
  , boundaryView
  , boundaryLedgers
  , boundaryRecords
  , boundaryObsEnv
  , boundaryTerm
  , forceBoundary
    -- * Observations and generators
  , deriveGenKit
    -- * Term phases and entry points
  , initialWorld
  , initialWorldOf
  , startTerm
  , runStages
  , endTerm
  , runTerm
  , TermStop(..)
  , runTermChecked
  , runAll
  , replayRecords
  , replayRecordsOf
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Text (Text)
import qualified Data.Text as Text
import Control.DeepSeq (NFData(..), deepseq)
import Control.Monad (foldM)
import Control.Monad.ST (ST, runST)
import Control.Parallel (pseq)
import Control.Parallel.Strategies ( parListChunk
                                   , rdeepseq
                                   , rpar
                                   , rseq
                                   , runEval
                                   , using )
import qualified Data.HashSet as HashSet
import Data.List (elemIndex)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Maybe (mapMaybe)
import Data.Proxy (Proxy(..))
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Void (Void, absurd)
import System.Random (StdGen)

import ExchangeAlgebra.Simulation.Random.Internal ( coordinateKey
                                , seededGenerator )

import ExchangeAlgebra.Algebra.Base (BasePart, HatBaseClass)
import ExchangeAlgebra.Algebra.Posting (Posting, PostedError)
import ExchangeAlgebra.Accounting.Closing (SettleError(..))
import ExchangeAlgebra.Journal.Core (HasNotePeriod(..), Note)
import ExchangeAlgebra.Simulation.Groups (roundRobin, fromRoundRobin)
import qualified ExchangeAlgebra.Algebra.Posting as Posting
import qualified ExchangeAlgebra.Simulation.Ledger.Entries as Entries
import qualified ExchangeAlgebra.Simulation.Ledger.Columns as Columns

-- The methods of 'ModelSig' are hidden: this module's evaluator predates them and names its
-- arguments after the same concepts ('settlement', 'records', 'setup').
import ExchangeAlgebra.Simulation.Internal hiding (records, settlement, setup)
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..), LedgerError(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Ledger.Stored (Ledger(..))
import ExchangeAlgebra.Simulation.Record.Internal
import ExchangeAlgebra.Simulation.Types

------------------------------------------------------------------
-- * Constraints and stage callbacks
------------------------------------------------------------------

-- | An executable event and its optional post-commit update; Off has no representation.
data Active m = Active { activeEvent  :: EventT m
                       , activeStage  :: Stage m (EnvT m)
                       , activeUpdate :: Maybe (Update m)
                       , activeTurns  :: Maybe (Turns m, TurnStage m (EnvT m)) }

-- | The sole enumeration of scheduled events; Off contributes no stage or random slot.
activeEvents :: forall m. Sig m => (EventT m -> Behavior m) -> [Active m]
activeEvents behavior = mapMaybe active [minBound .. maxBound]
  where
    active :: EventT m -> Maybe (Active m)
    active event = case behavior event of
      Off                          -> Nothing
      Perform stage                -> Just Active { activeEvent  = event
                                                  , activeStage  = stage
                                                  , activeUpdate = Nothing
                                                  , activeTurns  = Nothing }
      PerformThen stage derivation -> Just Active { activeEvent  = event
                                                  , activeStage  = stage
                                                  , activeUpdate = Just derivation
                                                  , activeTurns  = Nothing }
      PerformInTurn order stage    -> Just Active { activeEvent  = event
                                                  , activeStage  = mergedStage stage
                                                  , activeUpdate = Nothing
                                                  , activeTurns  = Just (order, stage) }

-- | Parallel evaluation strategy for agents in simultaneous stages; their postings are committed
-- in ascending agent-key order. A stage in turn evaluates and commits one turn at a time in the
-- declared order, regardless of this setting.
data Par
  = Sequential   -- ^ One agent at a time, on one core.
  | ParChunk Int -- ^ Chunks of this many agents with neighboring keys, a positive number.
  deriving stock (Eq, Show)

-- | How the agents of a simultaneous stage are evaluated: by a strategy that the model's user
-- chose, or in parallel, assigned round-robin to at most 'evaluationGroups' groups. This type is
-- separate from 'Par' because the constructors of 'Par' are public: a new one would break programs
-- that match on them.
data Evaluation
  = EvaluateBy Par
  | EvaluateInGroups
  deriving stock (Eq, Show)

-- | The largest number of groups of 'EvaluateInGroups'. Having more groups than cores can help keep
-- the cores busy when some groups take longer. The number is four times 61, so when there are at
-- least 244 agents, those at a regular interval in key order, such as one bank after every nine
-- firms, cycle through at least 61 groups unless the interval is a multiple of 61.
evaluationGroups :: Int
evaluationGroups = 244

-- | How the postings of a simultaneous stage enter the ledgers. A stage in turn commits one turn
-- at a time, regardless of this setting.
data Commit
  = CommitSequential -- ^ One agent at a time, in ascending key order.
  | CommitTree Int   -- ^ All agents together, in ascending key order, along the tree of
                     --   'Indexed.postGroups'. The number is the number of groups, which must be
                     --   positive.
  deriving stock (Eq, Show)

-- | The number of groups of 'ExchangeAlgebra.Simulation.Model.withTreeCommit'. It does not depend
-- on the number of cores, so neither does the rounding of a run. It is prime, so agents at a
-- regular interval in key order, such as one bank after every eight firms, cycle through all 61
-- groups unless the interval is a multiple of 61. Changing it can change the rounding of every
-- model that uses the setting.
treeGroups :: Int
treeGroups = 61

-- | Active event names in execution order, followed by mandatory settlement.
scheduleIdentities :: Sig m => ModelSpec m -> [Text]
scheduleIdentities input = map (Text.pack . show . activeEvent) (activeEvents (msBehavior input))
                        <> ["Settlement"]

-- | Counts active events and the terminal settlement, preserving random slot arithmetic.
scheduleLength :: Sig m => ModelSpec m -> Int
scheduleLength input = length (activeEvents (msBehavior input)) + 1

------------------------------------------------------------------
-- * Model description and run settings
------------------------------------------------------------------

-- | A model as data: schedule, record lifecycle, shared-state update, retention, initial
-- world, parameters, and population (Definitions 2.2 and 4.3). 'modelSpec' fills every field
-- that has a sensible default; record update overrides them. Run bounds and the seed are not part
-- of the model: they arrive as a t'Run' at execution time.
data ModelSpec m = ModelSpec
  { -- | Behavior for each event in the model's bounded enumeration (Definition 4.3).
    msBehavior :: !(EventT m -> Behavior m)
  , -- | Mandatory terminal settlement, performed exactly once per term.
    msSettlement :: !(SettlementSpec m)
  , -- | HKD lifecycle specification for each agent (Definitions 2.2 and 4.2).
    msRecord :: !(RecordSpec (AgentView m) (TermT m) (KeyT m) (RecordT m))
  , -- | End-of-term update for shared model state; 'modelSpec' keeps it unchanged
    -- (Definitions 2.2 and 4.4). It reads the accounting ledger through the same index readouts
    -- a stage sees, taken after settlement and before carryover.
    msCommonBoundary :: !(SharedUpdate m)
  , -- | Accounting-journal retention policy; 'modelSpec' keeps every entry ('KeepAll'), because a
    -- compacted journal silently returns zero for flows older than its window
    -- (Definitions 2.2 and 3.2).
    msLedgerPolicy :: !LedgerPolicy
  , -- | Accounting journal visible before the first term, built from the run's first term so the
    -- same model can start at any term; a template may reject a start term it cannot serve.
    -- 'modelSpec' uses an empty journal (Definitions 2.2 and 3.1).
    msInitLedger :: !(Opening m (BaseT m))
  , -- | Contract journal visible before the first term, built from the run's first term;
    -- 'modelSpec' uses an empty journal (Definitions 2.2 and 6.1.1).
    msInitContracts :: !(Opening m (CBaseT m))
  , -- | Shared state visible before the first term (Definition 2.2).
    msInitCommon :: !(CommonT m)
  , -- | Immutable model parameters (Definition 2.2).
    msParams :: !(ParamsT m)
  , -- | Deterministically ordered set of simulated agents (Definition 2.2).
    msAgents :: !(Map (KeyT m) (AgentParamsT m))
  , -- | How agents are evaluated; 'modelSpec' evaluates one agent at a time. The commit order is
    -- independent of this setting.
    msPar :: !Evaluation
  , -- | How simultaneous stages commit; 'modelSpec' commits one agent at a time.
    msCommit :: !Commit }

-- | Builds a model description from the six parts without defaults: parameters, initial shared
-- state, agents, record lifecycle, event behavior, and settlement (Definition 2.2). Defaults are
-- shared state unchanged at term end, 'KeepAll' retention, sequential evaluation and commit, and
-- empty initial journals; override any of them by record update.
modelSpec :: forall m. Sig m
          => Setup m
          -> RecordSpec (AgentView m) (TermT m) (KeyT m) (RecordT m)
          -> (EventT m -> Behavior m)
          -> SettlementSpec m
          -> ModelSpec m
modelSpec setup record behavior settlement = ModelSpec
  { msBehavior       = behavior
  , msSettlement     = settlement
  , msRecord         = record
  , msCommonBoundary = \_ _ _ _ _ value -> Right value
  , msLedgerPolicy   = KeepAll
  , msInitLedger     = setupAccounts setup
  , msInitContracts  = setupContracts setup
  , msInitCommon     = setupShared setup
  , msParams         = setupParams setup
  , msAgents         = setupAgents setup
  , msPar            = EvaluateBy Sequential
  , msCommit         = CommitSequential }

-- | Rejects a run whose bounds, or the successor sentinel of its last term, leave the term domain,
-- or whose inclusive length does not fit a t'TermIx' (Definitions 1.3 and 2.2). Every entry point
-- that takes a t'Run' ('initialWorld' and 'replayRecords') applies it.
validateRun :: forall t. (TimeAxis t, Show t) => Run t -> Either EvalError ()
validateRun run
  | not (termInDomain firstTerm)
      || not (termInDomain lastTerm)
      || not (termInDomain (nextTerm lastTerm)) =
      problem "run term range: a bound or the last term's successor is outside the domain"
  | count > toInteger (maxBound :: Int) =
      problem
        ("run term range: inclusive length " <> Text.pack (show count) <> " does not fit TermIx")
  | otherwise = Right ()
  where
    (firstTerm, lastTerm) = runTerms run

    count :: Integer
    count
      | firstTerm > lastTerm = 0
      | otherwise = termDiff firstTerm lastTerm + 1

    problem :: Text -> Either EvalError ()
    problem = Left . EvalInvariant . Located (Just (Text.pack (show firstTerm)))
                                             Nothing
                                             Nothing
                                             Nothing

------------------------------------------------------------------
-- * Validated specifications
------------------------------------------------------------------

-- | Validated model description (Definition 2.2).
data Spec m = Spec !(ModelSpec m)

-- | Returns the validated stage names in schedule order, so observers can address stages by name
-- instead of by position (Definition 4.3). Names are unique in a validated specification.
specStageNames :: Sig m => Spec m -> [Text]
specStageNames (Spec input) = scheduleIdentities input

-- | Resolves an event before record construction; Off has no position (Definition 4.3).
eventPosition :: Sig m => (EventT m -> Behavior m) -> EventT m -> Maybe StageIx
eventPosition behavior event =
  StageIx . (+ 1) <$> elemIndex event (map activeEvent (activeEvents behavior))

-- | Reports an absent event as a library error before specification validation.
resolveEventPosition :: Sig m
                     => (EventT m -> Behavior m)
                     -> EventT m
                     -> Either SpecError StageIx
resolveEventPosition behavior event =
  maybe (Left (StageNotScheduled (Text.pack (show event)))) Right (eventPosition behavior event)

-- | Resolves a model event in the validated active schedule; Off returns Nothing.
specEventIndex :: Sig m => Spec m -> EventT m -> Maybe StageIx
specEventIndex (Spec input) = eventPosition (msBehavior input)

------------------------------------------------------------------
-- * Error helpers for callbacks
------------------------------------------------------------------

-- | Lifts a numeric failure into evaluator error space without execution coordinates; the
-- evaluator attaches term, stage, and agent where the callback ran (Definition 4.6).
liftNumeric :: NumericFailure e => Either e a -> Either EvalError a
liftNumeric = either (Left . EvalNumeric . numericLocation) Right

-- | Preserves a checked entry failure; execution fills its term, stage, and agent.
liftPosted :: Either PostedError a -> Either EvalError a
liftPosted = either (Left . EvalPosted . Located Nothing
                                               Nothing
                                               Nothing
                                               Nothing) Right

-- | Wraps each core failure, rendering the settlement base or target violation for diagnostics.
wrapLedgerError :: Show (BasePart b) => LedgerError b -> EvalError
wrapLedgerError (CarryFailed problem) =
  EvalCarry $ Located Nothing
                      Nothing
                      Nothing
                      Nothing
                      problem
wrapLedgerError (SettleFailed (NonFiniteNet base)) =
  EvalSettlementNonFinite $ Located Nothing
                                    Nothing
                                    Nothing
                                    Nothing
                                    (Text.pack (show base))
wrapLedgerError (SettleFailed (InvalidSettleTarget _ violation)) =
  EvalSettlementInvalidTarget $ Located Nothing
                                        Nothing
                                        Nothing
                                        Nothing
                                        (Text.pack (show violation))

-- | Fills absent term, stage, and agent coordinates of a callback error with the evaluator's own
-- (Definition 4.6). Coordinates a callback supplied explicitly are kept.
locate :: Show t => t
       -> Maybe StageIx
       -> Maybe Text
       -> EvalError
       -> EvalError
locate term stage agent problem = case problem of
  EvalNumeric located                 -> EvalNumeric (fill located)
  EvalInvariant located               -> EvalInvariant (fill located)
  EvalPosted located                  -> EvalPosted (fill located)
  EvalCarry located                   -> EvalCarry (fill located)
  EvalSettlementNonFinite located     -> EvalSettlementNonFinite (fill located)
  EvalSettlementInvalidTarget located -> EvalSettlementInvalidTarget (fill located)
  where
    fill :: Located a -> Located a
    fill located = located
      { locTerm  = orElse (locTerm located) (Just (Text.pack (show term)))
      , locStage = orElse (locStage located) stage
      , locAgent = orElse (locAgent located) agent }
    orElse :: Maybe a -> Maybe a -> Maybe a
    orElse (Just value) _ = Just value
    orElse Nothing fallback = fallback

-- | Applies 'locate' to a callback result (Definition 4.6).
locating :: Show t => t
         -> Maybe StageIx
         -> Maybe Text
         -> Either EvalError a
         -> Either EvalError a
locating term stage agent = either (Left . locate term stage agent) Right

------------------------------------------------------------------
-- * Validation
------------------------------------------------------------------

-- | Validates population and schedule ranges (Definitions 2.2 and 4.3--4.6).
-- Run bounds and the seed are checked by 'initialWorld'.
-- This generic constructor does not validate family-specific identifiers; custom models must
-- supply values inside their model family's identifier domain.
mkSpec :: forall m. Sig m => ModelSpec m -> Either SpecError (Spec m)
mkSpec input
  | Map.null (msAgents input) = Left EmptyPopulation
  | Just event <- repeatedEvent = Left (EventEnumerationRepeats (Text.pack (show event)))
  | Just name <- duplicateStage = Left (DuplicateStage name)
  | name : _ <- reservedNames = Left (ReservedStageEvent name)
  | EvaluateBy (ParChunk size) <- msPar input, size <= 0 = Left (InvalidParallelChunk size)
  | CommitTree count <- msCommit input, count <= 0 = Left (InvalidParallelChunk count)
  | otherwise = do
      validateSchedule writtenFields rules
      mapM_ validateBehavior (zip [1..] events)
      pure (Spec input)
  where
    events :: [Active m]
    events = activeEvents (msBehavior input)

    identities :: [Text]
    identities = scheduleIdentities input

    rules :: [(FieldName, RuleShape)]
    rules = schedule (msRecord input)

    repeatedEvent :: Maybe (EventT m)
    repeatedEvent = firstRepeat Set.empty [minBound .. maxBound :: EventT m]

    reservedNames :: [Text]
    reservedNames = filter (`elem` ["Init", "Carryover"])
      (map (Text.pack . show) [minBound .. maxBound :: EventT m])

    -- Detect repeated values before Show can collapse distinct constructors to one name.
    firstRepeat :: Set (EventT m) -> [EventT m] -> Maybe (EventT m)
    firstRepeat _ [] = Nothing
    firstRepeat seen (event : rest)
      | event `Set.member` seen = Just event
      | otherwise = firstRepeat (Set.insert event seen) rest

    duplicateStage :: Maybe Text
    duplicateStage = case Map.keys (Map.filter (> 1)
      (Map.fromListWith (+) [(name, 1 :: Int) | name <- identities])) of
      []       -> Nothing
      name : _ -> Just name

    writtenFields :: Set FieldName
    writtenFields = Set.unions (map (stageFields . activeStage) events)

    stageFields :: Stage m (EnvT m) -> Set FieldName
    stageFields (StageWith _ (_ :: x -> StageFn m (EnvT m) w)) =
      Set.fromList (subRecordFields (Proxy :: Proxy w) (Proxy :: Proxy (RecordT m Val)))
    stageFields (Stage (_ :: StageFn m (EnvT m) w)) =
      Set.fromList (subRecordFields (Proxy :: Proxy w) (Proxy :: Proxy (RecordT m Val)))

    validateBehavior :: (Int, Active m) -> Either SpecError ()
    validateBehavior (ix, event) = validateStage ix (activeEvent event) (activeStage event)

    validateStage :: Int -> EventT m -> Stage m (EnvT m) -> Either SpecError ()
    validateStage ix event stage
      | null undeclared = Right ()
      | otherwise = Left (UndeclaredStageWrite (StageIx ix) (Text.pack (show event)) undeclared)
      where
        actual :: Set FieldName
        actual = stageFields stage

        undeclared :: [FieldName]
        undeclared = [name | (name, rule) <- rules, name `Set.member` actual, not (isWritten rule)]

        isWritten :: RuleShape -> Bool
        isWritten ShStageWritten{} = True
        isWritten _ = False

-- | Rejects the first declared stage-written field absent from every active stage's patch.
validateSchedule :: Set FieldName -> [(FieldName, RuleShape)] -> Either SpecError ()
validateSchedule written rules = case unwritten of
  []       -> Right ()
  name : _ -> Left (UnwrittenStageField name)
  where
    unwritten :: [FieldName]
    unwritten = [name | (name, ShStageWritten _) <- rules, name `Set.notMember` written]

------------------------------------------------------------------
-- * Evaluator state and term boundaries
------------------------------------------------------------------

-- | Evaluator state between terms, before term-start record derivations (Definition 4.4).
data Boundary m = Boundary
  !(Spec m) !(RunOf m) !(TermT m) !TermIx
  !(Ledgers m) !(CommonT m) !(Map (KeyT m) (RecordT m Val)) !(ObsEnvT m)

-- | Evaluator state after term-start derivations and before scheduled stages (Definition 4.4).
data Started m = Started
  !(Spec m) !(RunOf m) !(TermT m) !TermIx
  !(Ledgers m) !(CommonT m) !(Map (KeyT m) (RecordT m Val)) !(ObsEnvT m)

-- | Evaluator state after non-final stages and before final-stage observation (Definition 4.6).
data ReadyToEnd m = ReadyToEnd
  !(Spec m) !(RunOf m) !(TermT m) !TermIx
  !(Ledgers m) !(CommonT m) !(Map (KeyT m) (RecordT m Val)) !(ObsEnvT m)

-- | The view callbacks see: index readouts of both ledgers, shared state, immutable policies,
-- the population, and parameters.
viewOf :: Sig m => Spec m -> RunOf m -> Ledgers m -> CommonT m -> StageView m
viewOf (Spec input) run ledgers common = StageView
  { viewLedger    = readersOf (accountLedger ledgers)
  , viewContracts = readersOf (contractLedger ledgers)
  , viewCommon    = common
  , viewParams    = msParams input
  , viewAgents    = msAgents input
  , viewTurn      = Nothing
  , viewRun       = run }

-- | Returns the view of the immutable world held at a between-term boundary (Definition 2.2).
boundaryView :: Sig m => Boundary m -> StageView m
boundaryView (Boundary spec run _ _ ledgers common _ _) = viewOf spec run ledgers common

-- | Returns both ledgers held at a between-term boundary for observers.
boundaryLedgers :: Boundary m -> Ledgers m
boundaryLedgers (Boundary _ _ _ _ ledgers _ _ _) = ledgers

-- | Returns all agent records held at a between-term boundary (Definition 4.2).
boundaryRecords :: Boundary m -> Map (KeyT m) (RecordT m Val)
boundaryRecords (Boundary _ _ _ _ _ _ records _) = records

-- | Observation-only projection, unavailable to stage and derivation callbacks.
boundaryObsEnv :: Boundary m -> ObsEnvT m
boundaryObsEnv (Boundary _ _ _ _ _ _ _ observations) = observations

-- | Returns the next absolute and run-relative term coordinates at a boundary (Definition 2.2).
boundaryTerm :: Boundary m -> (TermT m, TermIx)
boundaryTerm (Boundary _ _ term termIx _ _ _ _) = (term, termIx)

-- | Fully evaluates the opening state before an external timing interval begins.
forceBoundary :: Sig m => Boundary m -> ()
forceBoundary world@(Boundary (Spec input) run term termIx ledgers common
                              records observations) =
  rnf (Map.keys (msAgents input))
    `seq` (case msLedgerPolicy input of
             KeepAll                        -> ()
             CarryoverAfter window          -> rnf window
             CarryoverEvery interval window -> rnf interval `seq` rnf window)
    `seq` rnf (scheduleIdentities input)
    `seq` rnf (runTerms (runBase run))
    `seq` rnf (runSeed (runBase run))
    `seq` rnf (runGiven run)
    `seq` rnf (accountLedger ledgers)
    `seq` rnf (contractLedger ledgers)
    `seq` rnf records
    `seq` rnf common
    `seq` rnf observations
    `seq` rnf term
    `seq` rnf termIx
    `seq` boundaryView world `seq` ()

------------------------------------------------------------------
-- * Observations and generators
------------------------------------------------------------------

-- | Derives a stage or lifecycle StdGen from seed, term, slot, and agent coordinates
-- (Definition 2.2).
deriveGenKit :: Int
             -> TermIx
             -> Int
             -> AgentIx
             -> StdGen
deriveGenKit seed termIx slot agentIx = seededGenerator $ coordinateKey seed
                                                                      termIx
                                                                      slot
                                                                      agentIx

------------------------------------------------------------------
-- * Term phases and entry points
------------------------------------------------------------------

-- | Names an opening callback when it did not provide a more precise entry source.
initialSource :: forall a. Text -> Either EvalError a -> Either EvalError a
initialSource source = either attach Right
  where
    attach :: EvalError -> Either EvalError a
    attach problem = Left $ case problem of
      EvalNumeric location -> EvalNumeric (namedSource location)
      EvalInvariant location -> EvalInvariant (namedSource location)
      EvalPosted location -> EvalPosted (namedSource location)
      EvalCarry location -> EvalCarry (namedSource location)
      EvalSettlementNonFinite location -> EvalSettlementNonFinite (namedSource location)
      EvalSettlementInvalidTarget location ->
        EvalSettlementInvalidTarget (namedSource location)

    namedSource :: Located e -> Located e
    namedSource location = location
      { locSource = case locSource location of
          Nothing -> Just source
          supplied -> supplied }

-- | Runs an opening against empty books; each pair remains a separate checked posting.
openingPostings :: forall m b. (Sig m, HatBaseClass b)
                => ModelSpec m
                -> RunOf m
                -> TermT m
                -> Opening m b
                -> Either EvalError [(NoteT m, Posting Double b)]
openingPostings input run term (Opening (Ctx action)) = do
  (pairs, ()) <- action frame
  traverse convert pairs
  where
    frame :: Frame () m
    frame = Frame
      { frameAccounts  = readersOf Indexed.emptyLedger
      , frameContracts = readersOf Indexed.emptyLedger
      , frameShared    = msInitCommon input
      , frameParams    = msParams input
      , frameAgents    = msAgents input
      , frameTerm      = term
      , frameEnv       = emptyEnv (Proxy :: Proxy m)
      , frameFocus     = ()
      , frameTurn      = Nothing
      , frameRun       = run }

    convert :: (NoteT m, Entries b) -> Either EvalError (NoteT m, Posting Double b)
    convert (note@(event, _), entries)
      | event == Carryover = invariant "Carryover notes are reserved for the evaluator"
      | otherwise = (note,) <$> entriesPosting entries

-- | Validates the run ('validateRun') and the initial journals, then creates the normalized
-- boundary preceding the first term (Definitions 3.3 and 4.4).
initialWorld :: forall m. Sig m => Spec m -> Run (TermT m) -> Either EvalError (Boundary m)
initialWorld spec = initialWorldOf spec . plainRun

-- | 'initialWorld' under a whole run setting: the library's t'Run' and the source of draws
-- given from outside the model (the type t'ExchangeAlgebra.Simulation.Types.RunSettingT'). The
-- opening entries, the initial records, and every later term of the run read the setting; the
-- boundary carries it. The given source is forced once, before the opening entries ('forceGiven').
-- Like 'initialWorld', it does not apply the model's @checkRunWith@. @'initialWorld' spec run@ is
-- @'initialWorldOf' spec ('plainRun' run)@.
initialWorldOf :: forall m. Sig m => Spec m -> RunOf m -> Either EvalError (Boundary m)
initialWorldOf spec@(Spec input) run = do
  validateRun (runBase run)
  forceGiven run
  initialLedger <- locating initialTerm
                            Nothing
                            Nothing
                            (initialSource "initial ledger"
                              (openingPostings input run initialTerm (msInitLedger input)))
  initialContracts <- locating initialTerm
                               Nothing
                               Nothing
                               (initialSource "initial contracts"
                                 (openingPostings input run initialTerm (msInitContracts input)))
  let -- Opening postings in their supplied order, each under its own note.
      ledgers :: Ledgers m
      ledgers = Ledgers
        { accountLedger  = foldl' (\state (note, posting) -> Indexed.post note posting state)
                                  Indexed.emptyLedger
                                  initialLedger
        , contractLedger = foldl' (\state (note, posting) -> Indexed.post note posting state)
                                  Indexed.emptyLedger
                                  initialContracts }

      -- The view every initial record reads.
      initialView :: StageView m
      initialView = viewOf spec run ledgers (msInitCommon input)

      initialise :: (Int, (KeyT m, AgentParamsT m)) -> Either EvalError (KeyT m, RecordT m Val)
      initialise (agentIx, (key, parameters)) = do
        value <- locating initialTerm
                          Nothing
                          (Just (Text.pack (show key)))
              $ rsInit (msRecord input)
                       (deriveGenKit (runSeed (runBase run))
                                     (TermIx 0)
                                     (slotIndex (scheduleLength input) SlotInit)
                                     (AgentIx agentIx))
                       initialTerm
                       (AgentView initialView key parameters (AgentIx agentIx))
        pure (key, forceRecord (normalize (msRecord input) value))
  records <- Map.fromAscList <$> traverse initialise (zip [0..] (Map.toAscList (msAgents input)))
  pure $ Boundary spec
                  run
                  initialTerm
                  (TermIx 0)
                  ledgers
                  (msInitCommon input)
                  records
                  (emptyObsEnv (Proxy :: Proxy m))
  where
    initialTerm :: TermT m
    initialTerm = fst (runTerms (runBase run))

-- | Advances a boundary through term-start field lifecycle rules, or reports end of range
-- (Definition 4.4).
startTerm :: forall m. Sig m => Boundary m -> Either EvalError (Maybe (Started m))
startTerm (Boundary spec@(Spec input) run term termIx previous common records _)
  | term > snd (runTerms (runBase run)) = Right Nothing
  | otherwise = do
      derived <- traverseWithIndex
        (\agentIx key (parameters, record) -> locating term
                                         Nothing
                                         (Just (Text.pack (show key)))
                            $ deriveAt (msRecord input)
                                       AtTermStart
                                       (AgentView view key parameters agentIx)
                                       term
                                       (deriveGenKit (runSeed (runBase run))
                                                     termIx
                                                     (slotIndex stageCount (SlotDerive AtTermStart))
                                                     agentIx)
                                       record)
        (Map.intersectionWith (,) (msAgents input) records)
      pure (Just $ Started spec
                          run
                          term
                          termIx
                          ledgers
                          common
                          derived
                          (emptyObsEnv (Proxy :: Proxy m)))
  where
    stageCount :: Int
    stageCount = scheduleLength input

    -- Flows of the previous term are cleared before this term reads any.
    ledgers :: Ledgers m
    ledgers = Ledgers
      { accountLedger  = Indexed.clearFlows (accountLedger previous)
      , contractLedger = Indexed.clearFlows (contractLedger previous) }

    view :: StageView m
    view = viewOf spec run ledgers common

-- | Runs active events, each followed by its environment update when it has one
-- (Definitions 4.5--4.6).
runStages :: forall m o. Sig m
          => (o -> Snapshot m -> o) -> o -> Started m -> Either EvalError (o, ReadyToEnd m)
runStages observe initial started = unobserved $ runStagesObserved
  (observeStrict (\out point -> Right (observe out point))) initial started

-- | Shared walk: inspect the checked observation before evaluating the following event.
runStagesObserved :: forall m o x. Sig m
                  => (() -> o -> Snapshot m -> Either x o)
                  -> o
                  -> Started m
                  -> Either (TermStop x) (o, ReadyToEnd m)
runStagesObserved observe initial
          (Started spec@(Spec input) run term termIx ledgers common records observations) = do
  (out, finalLedgers, finalRecords, finalObs) <- walk 1
                                                      (activeEvents (msBehavior input))
                                                      initialEnvironments
                                                      initial
                                                      ledgers
                                                      records
                                                      observations
  pure (out, ReadyToEnd spec
                        run
                        term
                        termIx
                        finalLedgers
                        common
                        finalRecords
                        finalObs)
  where
    context :: Execution m
    context = Execution spec
                        run
                        term
                        termIx
                        common

    initialEnvironments :: Map (KeyT m) (EnvT m)
    initialEnvironments = Map.map (const (emptyEnv (Proxy :: Proxy m))) records

    walk :: Int
         -> [Active m]
         -> Map (KeyT m) (EnvT m)
         -> o
         -> Ledgers m
         -> Map (KeyT m) (RecordT m Val)
         -> ObsEnvT m
         -> Either (TermStop x) (o, Ledgers m, Map (KeyT m) (RecordT m Val), ObsEnvT m)
    walk _ [] _ out current currentRecords observedValues =
      Right (out, current, currentRecords, observedValues)
    walk ix (Active { activeEvent  = event
                    , activeStage  = stage
                    , activeUpdate = Nothing
                    , activeTurns  = turns } : rest)
         env out current currentRecords observedValues = do
      (committed, derived) <- evaluation $ case turns of
        Nothing    -> commitStage context
                                  ix
                                  event
                                  stage
                                  env
                                  current
                                  currentRecords
        Just (order, inTurn) -> commitTurns context
                                            ix
                                            event
                                            order
                                            inTurn
                                            env
                                            current
                                            currentRecords
      let view :: StageView m
          view = viewOf spec run committed common

          point :: Snapshot m
          point = Snapshot (After event) term view committed derived
                           (viewAgents view) observedValues
      observed <- observation $ observe () out point
      walk (ix + 1)
           rest
           env
           observed
           committed
           derived
           observedValues
    walk ix (Active { activeEvent  = event
                    , activeStage  = stage
                    , activeUpdate = Just derivation } : rest)
         env out current currentRecords observedValues = do
      (committed, derived) <- evaluation $ commitStage context
                                          ix
                                          event
                                          stage
                                          env
                                          current
                                          currentRecords
      values <- evaluation $ evaluateAgents context
                               ix
                               committed
                               derived
                               env
                               (slotIndex (scheduleLength input)
                                          (SlotAfter (StageIx ix)))
                               (upRun derivation)
      let projected :: ObsEnvT m
          projected = foldl' (flip (upObs derivation)) observedValues (Map.elems values)

      let view :: StageView m
          view = viewOf spec run committed common

          point :: Snapshot m
          point = Snapshot (After event) term view committed derived
                           (viewAgents view) projected
      observed <- observation $ observe (projected `deepseq` ()) out point
      walk (ix + 1)
           rest
           values
           observed
           committed
           derived
           projected

-- | Settles exactly once, observes, updates records and common state, then carries history.
endTerm :: forall m o. Sig m
        => (o -> Snapshot m -> o) -> o -> ReadyToEnd m -> Either EvalError (o, Boundary m)
endTerm observe initial ready = unobserved $ endTermObserved
  (observeStrict (\out point -> Right (observe out point))) initial ready

-- | Stop at term end before derivation, or at the next boundary after carryover.
endTermObserved :: forall m o x. Sig m
                => (() -> o -> Snapshot m -> Either x o)
                -> o
                -> ReadyToEnd m
                -> Either (TermStop x) (o, Boundary m)
endTermObserved observe initial
        (ReadyToEnd spec@(Spec input) run term termIx ledgers common records observations) = do
  settled <- evaluation $ settleTerm spec term (accountLedger ledgers)
  let -- Both ledgers after settlement and before carryover.
      endLedgers :: Ledgers m
      endLedgers = ledgers { accountLedger = settled }

      endView :: StageView m
      endView = viewOf spec run endLedgers common

  let endPoint :: Snapshot m
      endPoint = Snapshot TermEnd term endView endLedgers records
                          (viewAgents endView) observations
  observed <- observation $ observe () initial endPoint
  derived <- evaluation $ traverseWithIndex
    (\agentIx key (parameters, record) -> locating term
                                     Nothing
                                     (Just (Text.pack (show key)))
                        $ deriveAt (msRecord input)
                                   AtTermEnd
                                   (AgentView endView key parameters agentIx)
                                   term
                                   (deriveGenKit (runSeed (runBase run))
                                                 termIx
                                                 (slotIndex stageCount SlotTermEnd)
                                                 agentIx)
                                   record)
    (Map.intersectionWith (,) (msAgents input) records)
  nextCommon <- evaluation $ locating term
                         Nothing
                         Nothing
              $ msCommonBoundary input
                                 (msParams input)
                                 term
                                 (viewLedger endView)
                                 derived
                                 (deriveGenKit (runSeed (runBase run))
                                               termIx
                                               (slotIndex stageCount SlotCommon)
                                               (AgentIx 0))
                                 common
  bounded <- evaluation $ traverseWithIndex
    (\agentIx key (parameters, record) -> locating term
                                     Nothing
                                     (Just (Text.pack (show key)))
                        $ boundary (msRecord input)
                                   (AgentView endView key parameters agentIx)
                                   term
                                   (deriveGenKit (runSeed (runBase run))
                                                 termIx
                                                 (slotIndex stageCount SlotUpdate)
                                                 agentIx)
                                   record)
    (Map.intersectionWith (,) (msAgents input) derived)
  nextLedgers <- evaluation $ retainLedgers input
                                            term
                                            termIx
                                            endLedgers
  let next :: TermT m
      next = nextTerm term

      nextIx :: TermIx
      nextIx = TermIx (termIxValue termIx + 1)

  let nextView :: StageView m
      nextView = viewOf spec run nextLedgers nextCommon

      nextPoint :: Snapshot m
      nextPoint = Snapshot NextBoundary next nextView nextLedgers bounded
                           (viewAgents nextView) observations
  boundaryObs <- observation $ observe () observed nextPoint
  pure (boundaryObs, Boundary spec
                              run
                              next
                              nextIx
                              nextLedgers
                              nextCommon
                              bounded
                              observations)
  where
    stageCount :: Int
    stageCount = scheduleLength input

-- | Runs the specification's terminal settlement, preserving its term and stage coordinates.
-- Concrete bases are selected from the net index, including every base posted
-- since the last carryover. Settlement runs before carryover, so this selection
-- remains a superset of current-period flow bases, including zero balances.
-- Settlement itself reads only the selected current-period flows, not those net amounts.
settleTerm :: forall m. Sig m
           => Spec m
           -> TermT m
           -> Ledger (NoteT m) (BaseT m)
           -> Either EvalError (Ledger (NoteT m) (BaseT m))
settleTerm (Spec input) term ledger =
  locating term
           (Just (StageIx stageCount))
           Nothing
           closed
  where
    settlement :: SettlementSpec m
    settlement = msSettlement input

    stageCount :: Int
    stageCount = scheduleLength input

    closingNote :: NoteT m
    closingNote = noteAt Settlement term

    -- The core reads pre-settlement flows and appends reversals in ascending base order.
    closed :: Either EvalError (Ledger (NoteT m) (BaseT m))
    closed = either (Left . wrapLedgerError) Right $ Indexed.settle (ssRule settlement)
                                                                    selected
                                                                    bases
                                                                    closingNote
                                                                    ledger

    -- Exclude initialization, carryover, and closing entries from the term's income flow.
    selected :: NoteT m -> Bool
    selected note = periodOf note == term && note /= closingNote
      && note /= carryoverNote term && not (isInitialNote note)

    -- The net index holds every base posted since the last carryover. Settlement runs
    -- before carryover, so it is still a superset of current-flow bases; extra matches
    -- have zero selected flow and emit no settlement.
    bases :: HashSet.HashSet (BasePart (BaseT m))
    bases = HashSet.fromList
      [base | (agent, parameters) <- Map.toAscList (msAgents input)
            , (key, queries) <- ssSelect settlement (msParams input) agent parameters
            , query <- queries
            , (base, _) <- Indexed.queryIn ledger key query]

-- | Applies explicit history retention to both ledgers after the term-end update.
retainLedgers :: forall m. Sig m
              => ModelSpec m
              -> TermT m
              -> TermIx
              -> Ledgers m
              -> Either EvalError (Ledgers m)
retainLedgers input term termIx ledgers = case msLedgerPolicy input of
  KeepAll               -> Right ledgers
  CarryoverAfter window -> carryWith window
  CarryoverEvery interval window
    -- validateRun bounds the run length by Int, so adding one to its last index cannot overflow.
    | (termIxValue termIx + 1) `mod` unWindowLength interval == 0 -> carryWith window
    | otherwise -> Right ledgers
  where
    carryWith :: WindowLength -> Either EvalError (Ledgers m)
    carryWith window = do
      accounts  <- retain Indexed.carryBefore (accountLedger ledgers)
      contracts <- retain Indexed.carryBeforeClosing (contractLedger ledgers)
      pure (Ledgers accounts contracts)
      where
        cutoff :: TermT m
        cutoff = retreat (unWindowLength window - 1) term

        retreat :: Int -> TermT m -> TermT m
        retreat steps value
          | steps <= 0 = value
          | otherwise = retreat (steps - 1) (prevTerm value)

        expired :: NoteT m -> Bool
        expired note = periodOf note < cutoff

        -- Both carry functions also round side totals exactly, even with no expired notes.
        retain :: (Partition b, Show (BasePart b))
               => ((NoteT m -> Bool)
                   -> NoteT m
                   -> Ledger (NoteT m) b
                   -> Either (Indexed.LedgerError b) (Ledger (NoteT m) b))
               -> Ledger (NoteT m) b
               -> Either EvalError (Ledger (NoteT m) b)
        retain carry ledger = locating term
                                       Nothing
                                       Nothing
                            $ either (Left . wrapLedgerError) Right
                            $ carry expired (carryoverNote cutoff) ledger

-- | Executes one complete term from boundary to boundary when within the run range
-- (Definitions 2.2 and 4.3--4.6). Each observation's fold value is evaluated to weak head
-- normal form before the next stage, as in @foldl'@: a fold that keeps its value lazy below
-- the head (a lazy record field, for one) still holds what that part refers to.
runTerm :: Sig m
        => (o -> Snapshot m -> o) -> o -> Boundary m -> Either EvalError (Maybe (o, Boundary m))
runTerm observe initial world = do
  started <- startTerm world
  case started of
    Nothing    -> Right Nothing
    Just value -> do
      (mid, ready) <- runStages observe initial value
      Just <$> endTerm observe mid ready

-- | 'runTerm' with an observation that may stop the run: the per-term entrance of the standard
-- runs (@ExchangeAlgebra.Simulation.Model.runModel@,
-- @ExchangeAlgebra.Simulation.Model.streamModel@), whose checked observations stop at their first
-- failure.
--
-- Order, which the observation cannot change: term start, then each active event (commit, its
-- derivation when it has one, then the observation at 'After' of the event), then settlement and
-- the observation at 'TermEnd', then the term-end derivations, the shared update, the record
-- updates, and the carryover, then the observation at 'NextBoundary'. The first 'Left' of the
-- observation stops the term there: no later event, settlement, derivation, shared update,
-- record update, or carryover is evaluated, and no boundary is returned
-- ('ObservationStopped'). An evaluation failure before it is 'TermFailed', as 'runTerm' would
-- return it. 'Nothing' past the run's last term, as 'runTerm'.
--
-- Law (exact, every model and run): with an observation that never fails,
-- @runTermChecked (\o s -> Right (f o s))@ gives the result of the same term run with the fold @f@
-- over the same snapshots (the boundary, the records, both ledgers, and the fold value). Both
-- entrances use the same evaluator walk; the equality is checked by tests. Failure classes:
-- 'TermFailed' as 'runTerm'; 'ObservationStopped' carries the caller's value.
-- At every derived-event observation point, ObsEnvT is forced before the checked callback.
-- The 'Right' fold value is evaluated to weak head normal form, as in 'runTerm'.
runTermChecked :: forall m o x. Sig m
               => (o -> Snapshot m -> Either x o)
               -> o
               -> Boundary m
               -> Either (TermStop x) (Maybe (o, Boundary m))
runTermChecked observe initial world = do
  started <- evaluation (startTerm world)
  case started of
    Nothing    -> Right Nothing
    Just value -> do
      (mid, ready) <- runStagesObserved (observeStrict observe) initial value
      Just <$> endTermObserved (observeStrict observe) mid ready

-- | Evaluation failure before the next observation.
evaluation :: Either EvalError a -> Either (TermStop x) a
evaluation = either (Left . TermFailed) Right

-- | Observation failure stops the shared walk immediately.
observation :: Either x a -> Either (TermStop x) a
observation = either (Left . ObservationStopped) Right

-- | One observation point of both entrances: the forced environment, then the observation, then
-- its fold value to weak head normal form before the walk goes on, so that a fold value never
-- holds an earlier snapshot through an unevaluated application of the observation.
observeStrict :: (o -> Snapshot m -> Either x o)
              -> ()
              -> o
              -> Snapshot m
              -> Either x o
observeStrict observe forced out point = forced `seq` case observe out point of
  Left stop  -> Left stop
  Right next -> next `seq` Right next

-- | The unchecked callback has no observation failure value.
unobserved :: Either (TermStop Void) a -> Either EvalError a
unobserved result = case result of
  Left (TermFailed failure)       -> Left failure
  Left (ObservationStopped void) -> absurd void
  Right value                    -> Right value

-- | Evaluates every term of a run while folding observations (Definition 2.2).
runAll :: forall m o. Sig m
       => Spec m
       -> Run (TermT m)
       -> (o -> Snapshot m -> o)
       -> o
       -> Either EvalError (o, Boundary m)
runAll spec run observe initial = initialWorld spec run >>= go initial
  where
    go :: o -> Boundary m -> Either EvalError (o, Boundary m)
    go acc world = do
      result <- runTerm observe acc world
      case result of
        Nothing              -> Right (acc, world)
        Just (nextAcc, next) -> go nextAcc next

-- | Replays supplied term-boundary record derivations for one agent using its actual rank and
-- term coordinates (Definitions 2.2 and 4.4). Only record field rules at 'AtTermStart' and
-- 'AtTermEnd' are replayed; values an t'Update' computes after a stage are environment
-- values, not record fields, and are not replayed. Supplied snapshots must already have passed
-- numeric-domain validation; replay does not revalidate them (Remark 3.9).
replayRecords :: forall m. Sig m => Spec m
              -> Run (TermT m)
              -> [(At, StageView m)]
              -> KeyT m
              -> RecordT m Val
              -> Either EvalError [RecordT m Val]
replayRecords spec = replayRecordsOf spec . plainRun

-- | 'replayRecords' under a whole run setting. Every supplied view is read with this setting in
-- place of the one it carries ('viewRun'), so the replayed rules read the setting whose seed
-- derives their generators. The given source is forced once, before the first derivation
-- ('forceGiven'). @'replayRecords' spec run@ is @'replayRecordsOf' spec ('plainRun' run)@.
replayRecordsOf :: forall m. Sig m => Spec m
                -> RunOf m
                -> [(At, StageView m)]
                -> KeyT m
                -> RecordT m Val
                -> Either EvalError [RecordT m Val]
replayRecordsOf (Spec input) run snapshots key initial = do
  validateRun (runBase run)
  forceGiven run
  (agentIx, parameters) <- case ( Map.lookupIndex key (msAgents input)
                               , Map.lookup key (msAgents input) ) of
    (Just ix, Just parameters) -> Right (AgentIx ix, parameters)
    _ -> Left (EvalInvariant $ Located Nothing
                                             Nothing
                                             (Just (Text.pack (show key)))
                                             Nothing
                                             "replay key is not an agent in the specification")
  (_, _, _, output) <- foldl' (step agentIx parameters)
    (Right (fst (runTerms (runBase run)), TermIx 0, initial, [])) snapshots
  pure (reverse output)
  where
    step :: AgentIx
         -> AgentParamsT m
         -> Either EvalError (TermT m, TermIx, RecordT m Val, [RecordT m Val])
         -> (At, StageView m)
         -> Either EvalError (TermT m, TermIx, RecordT m Val, [RecordT m Val])
    step agentIx parameters acc (at, view) = do
      (term, termIx, record, output) <- acc
      next <- locating term
                       Nothing
                       (Just (Text.pack (show key)))
           $ deriveAt (msRecord input)
                      at
                      (AgentView view { viewRun = run } key parameters agentIx)
                      term
                      (deriveGenKit (runSeed (runBase run))
                                    termIx
                                    (slotIndex (scheduleLength input) (SlotDerive at))
                                    agentIx)
                      record
      let (followingTerm, followingIx) = case at of
            AtTermEnd -> (nextTerm term, TermIx (termIxValue termIx + 1))
            _         -> (term, termIx)
      pure (followingTerm, followingIx, next, next : output)

------------------------------------------------------------------
-- * Internals
------------------------------------------------------------------

-- | Fully evaluates the given source of draws of a run setting. Every entrance that starts from a
-- t'RunOf' ('initialWorldOf', 'replayRecordsOf') calls it once, after 'validateRun' and before the
-- opening entries or the first replayed derivation (a model's @checkRunWith@ reads the setting
-- earlier, at the standard entrances), so the agents of a parallel strategy share an evaluated
-- value, and a source that cannot be evaluated stops the run at its start rather than in a later
-- term. The setting never changes during a run, so the terms do not force it again.
forceGiven :: Sig m => RunOf m -> Either EvalError ()
forceGiven run = runGiven run `deepseq` Right ()

-- | Shared execution coordinates and the common value for stage and derivation evaluation.
data Execution m = Execution (Spec m) (RunOf m) (TermT m) TermIx (CommonT m)

-- | Forces the indexes of both ledgers, with the changes by pending postings, and the common value
-- before sparks share them. This happens only before the agents of a parallel strategy. The
-- journals and the component views stay unevaluated, so the cost does not grow with retained
-- history.
forceShared :: Sig m => Ledgers m -> CommonT m -> ()
forceShared ledgers common =
  Indexed.forceIndexes (accountLedger ledgers)
    `seq` Indexed.forceIndexes (contractLedger ledgers)
    `seq` common `deepseq` ()

-- | Forces the values in parallel and returns them in their order. One spark forces the values of
-- each group.
forceInGroups :: NFData value => [value] -> [value]
forceInGroups values = runEval $ do
  sparks <- mapM (rpar . rnf) (roundRobin evaluationGroups values)
  mapM_ rseq sparks
  pure values

-- | An agent's position and inputs at the entrance to a stage or derivation. Groups of agents hold
-- these inputs and not the results, so that a result can be released before the next agent runs.
data AgentInput m e = AgentInput !AgentIx (KeyT m) (AgentParamsT m) (RecordT m Val) e

-- | Pairs the agents of the three maps by key and numbers them in ascending key order.
agentInputs :: forall m e. Sig m
            => ModelSpec m
            -> Map (KeyT m) (RecordT m Val)
            -> Map (KeyT m) e
            -> [AgentInput m e]
agentInputs input records env =
    [ AgentInput (AgentIx i) key parameters record environment
    | (i, (key, (parameters, (record, environment)))) <- zip [0 ..] (Map.toAscList paired) ]
  where
    paired :: Map (KeyT m) (AgentParamsT m, (RecordT m Val, e))
    paired = Map.intersectionWith (,) (msAgents input) (Map.intersectionWith (,) records env)

-- | The callback of a stage or derivation. Both take the same inputs and differ in their results.
type AgentAction m e a = StageView m
                      -> e
                      -> TermT m
                      -> AgentIx
                      -> StdGen
                      -> KeyT m
                      -> AgentParamsT m
                      -> RecordT m Val
                      -> Either EvalError a

-- | Runs the callback for one agent. The generator follows the agent's position, and a failure
-- carries the agent's key.
runAgent :: forall m e a. Sig m
         => Execution m
         -> Int
         -> Ledgers m
         -> Int
         -> AgentAction m e a
         -> AgentInput m e
         -> Either EvalError a
runAgent (Execution spec run term termIx common) ix ledgers slot callback = act
  where
    view :: StageView m
    view = viewOf spec run ledgers common

    act :: AgentInput m e -> Either EvalError a
    act (AgentInput position key parameters record environment) =
      locating term (Just (StageIx ix)) (Just label)
        $ callback view environment term position generator key parameters record
      where
        label = Text.pack (show key)
        generator = deriveGenKit seed termIx slot position
        seed = runSeed (runBase run)

-- | Evaluates what the agents share before any of them runs. Sequential evaluation needs only the
-- common value; parallel agents also need evaluated indexes, so that they do not compete to add up
-- the pending postings. The map of a component is still built when an agent first reads it.
prepare :: Sig m => Evaluation -> Ledgers m -> CommonT m -> ()
prepare (EvaluateBy Sequential) _ common = rnf common
prepare _ ledgers common = forceShared ledgers common

-- | Evaluates all agents' derivations before selecting the first failure in ascending key order.
evaluateAgents :: forall m a e. (Sig m, NFData a)
               => Execution m
               -> Int
               -> Ledgers m
               -> Map (KeyT m) (RecordT m Val)
               -> Map (KeyT m) e
               -> Int
               -> AgentAction m e a
               -> Either EvalError (Map (KeyT m) a)
evaluateAgents context@(Execution (Spec input) _ _ _ common) ix ledgers records env slot callback =
  prepare (msPar input) ledgers common `pseq`
    evaluated `deepseq` (Map.fromAscList <$> sequence evaluated)
  where
    act :: AgentInput m e -> Either EvalError a
    act = runAgent context ix ledgers slot callback

    results :: [Either EvalError (KeyT m, a)]
    results = [ (key,) <$> act agent
              | agent@(AgentInput _ key _ _ _) <- agentInputs input records env ]

    evaluated :: [Either EvalError (KeyT m, a)]
    evaluated = case msPar input of
      EvaluateBy Sequential       -> results
      EvaluateBy (ParChunk chunk) -> results `using` parListChunk chunk rdeepseq
      EvaluateInGroups            -> forceInGroups results

-- | What a group of agents leaves behind: the position and cause of its first failure, or the
-- columns of its postings to each ledger and the writes of its agents.
data GroupResult m w
  = Failed !AgentIx !EvalError
  | Completed !(Entries.Encoded (BaseT m)) !(Entries.Encoded (CBaseT m)) ![(KeyT m, w)]

-- | Starts the columns of a group. New bases are numbered from the end of the ledger's dictionary.
startColumns :: Partition b => Ledger n b -> ST s (Entries.Builder s b)
startColumns (Ledger ledger) = Entries.newBuilder (Columns.knownBases ledger) (Columns.idOf ledger)

-- | Evaluates the agents of a group in turn. An agent's postings move to the columns before the
-- next agent runs, so a group holds the algebras of one agent at a time. After a failure the agents
-- are evaluated and encoded as before, so that an exception in a posted base does not depend on the
-- division of the agents.
evaluateGroup :: forall m e w. (Sig m, NFData w)
              => Ledgers m
              -> (AgentInput m e -> Either EvalError (StageOut m w))
              -> [AgentInput m e]
              -> GroupResult m w
evaluateGroup ledgers act agents = runST build
  where
    build :: forall s. ST s (GroupResult m w)
    build = do
      accounts  <- startColumns (accountLedger ledgers)
      contracts <- startColumns (contractLedger ledgers)
      let go :: [AgentInput m e]
             -> [(KeyT m, w)]
             -> Maybe (AgentIx, EvalError)
             -> ST s (GroupResult m w)
          go [] _ (Just (position, problem)) = pure (Failed position problem)
          go [] written Nothing = do
            left  <- Entries.finish accounts
            right <- Entries.finish contracts
            pure $! Completed left right (reverse written)
          go (agent@(AgentInput position key _ _ _) : rest) written failure =
            case act agent of
              Left problem -> problem `deepseq` case failure of
                Nothing -> go rest written (Just (position, problem))
                Just _  -> go rest written failure
              Right output@(StageOut ledger contract writes) -> key `deepseq` output `deepseq` do
                Entries.addAlgebra accounts (Posting.postingAlg ledger)
                Entries.addAlgebra contracts (Posting.postingAlg contract)
                let !entry = (key, writes)
                go rest (entry : written) failure
      go agents [] Nothing

-- | Splits the agents into runs of a given length. A length below one counts as one.
consecutive :: Int -> [a] -> [[a]]
consecutive _ [] = []
consecutive size agents = front : consecutive size rest
  where (front, rest) = splitAt (max 1 size) agents

-- | Evaluates one spark per group and waits for all of them. The division is finished before the
-- first spark, so that sparks do not compete to evaluate it.
parallelGroups :: forall a b. ([a] -> b) -> [[a]] -> [b]
parallelGroups evaluate groups = ready `pseq` runEval (do
    sparks <- mapM (rpar . evaluate) groups
    mapM_ rseq sparks
    pure sparks)
  where
    ready :: ()
    ready = foldl' (\_ members -> foldl' (\_ x -> x `seq` ()) () members) () groups

-- | Selects the failure of the agent at the least position.
firstFailure :: forall m w. [GroupResult m w] -> Maybe (AgentIx, EvalError)
firstFailure = foldl' earlier Nothing
  where
    earlier :: Maybe (AgentIx, EvalError) -> GroupResult m w -> Maybe (AgentIx, EvalError)
    earlier found (Completed _ _ _) = found
    earlier found (Failed position problem) = case found of
      Just (previous, _) | previous < position -> found
      _ -> Just (position, problem)

-- | Evaluates every agent against the stage entrance and returns the postings to each ledger and
-- the writes in ascending key order, or the failure of the least key. The division of the agents
-- does not show in the result: each strategy is paired with the inverse of its division, and new
-- bases are numbered in the order of the agents.
evaluateStage :: forall m e w. (Sig m, NFData w)
              => Execution m
              -> Int
              -> Ledgers m
              -> Map (KeyT m) (RecordT m Val)
              -> Map (KeyT m) e
              -> StageFn m e w
              -> Either EvalError
                   (Entries.Encoded (BaseT m), Entries.Encoded (CBaseT m), Map (KeyT m) w)
evaluateStage context@(Execution (Spec input) _ _ _ common) ix ledgers records env callback =
  prepare strategy ledgers common `pseq` case strategy of
    EvaluateBy Sequential       -> collect concat [evaluate agents]
    EvaluateBy (ParChunk size)  -> collect concat
                                 $ parallelGroups evaluate
                                 $ consecutive size agents
    EvaluateInGroups            -> collect fromRoundRobin
                                 $ parallelGroups evaluate
                                 $ roundRobin evaluationGroups agents
  where
    strategy = msPar input
    agents :: [AgentInput m e]
    agents = agentInputs input records env

    evaluate :: [AgentInput m e] -> GroupResult m w
    evaluate = evaluateGroup ledgers
             $ runAgent context ix ledgers (ix - 1) callback

    known :: Ledger n b -> Int
    known (Ledger ledger) = Columns.knownBases ledger

    separate :: ([Entries.Encoded (BaseT m)], [Entries.Encoded (CBaseT m)], [[(KeyT m, w)]])
             -> GroupResult m w
             -> ([Entries.Encoded (BaseT m)], [Entries.Encoded (CBaseT m)], [[(KeyT m, w)]])
    separate (left, right, writes) (Completed a c ws) = (a : left, c : right, ws : writes)
    separate done (Failed _ _) = done

    collect :: (forall a. [[a]] -> [a])
            -> [GroupResult m w]
            -> Either EvalError
                 (Entries.Encoded (BaseT m), Entries.Encoded (CBaseT m), Map (KeyT m) w)
    collect order results = case firstFailure results of
      Just (_, problem) -> Left problem
      Nothing ->
        let (left, right, writes) = foldl' separate ([], [], []) results
            accountStart  = known (accountLedger ledgers)
            contractStart = known (contractLedger ledgers)
            !written   = Map.fromDistinctAscList
                       $ order
                       $ reverse writes
            !accounts  = Entries.joinEncoded accountStart order (reverse left)
            !contracts = Entries.joinEncoded contractStart order (reverse right)
        in Right (accounts, contracts, written)

-- | Adds the postings of a stage to a ledger: term by term, or along the fixed tree.
commitColumns :: forall n b. (Note n, Partition b)
              => Commit
              -> n
              -> Entries.Encoded b
              -> Ledger n b
              -> Ledger n b
commitColumns method note encoded (Ledger ledger) = Ledger (apply ledger)
  where
    apply :: Columns.Ledger n b -> Columns.Ledger n b
    apply = case method of
      CommitSequential -> Columns.append note encoded
      CommitTree count -> Columns.appendTree count note encoded

-- | Commits the agents' postings in ascending key order, then patches the permitted record fields
-- (Definitions 4.5--4.6). By default the terms are added one at a time, preserving sequential index
-- rounding; under 'CommitTree' the index updates of groups of agents are added along a fixed tree.
-- Both ledgers are evaluated before the stage returns, so that nothing else refers to the stage's
-- postings. A derivation after the stage, when the behavior has one, runs on the returned ledgers
-- and records.
commitStage :: forall m e. Sig m
            => Execution m
            -> Int
            -> EventT m
            -> Stage m e
            -> Map (KeyT m) e
            -> Ledgers m
            -> Map (KeyT m) (RecordT m Val)
            -> Either EvalError (Ledgers m, Map (KeyT m) (RecordT m Val))
commitStage context@(Execution spec@(Spec input) run term _ common) ix event
            (StageWith entrance callback) env ledgers records = do
  -- One evaluation on the view every agent of the stage reads; a failure has no agent.
  value <- locating term
                    (Just (StageIx ix))
                    Nothing
                    (entrance (viewOf spec run ledgers common) term)
  -- Sequential agents share the value as one thunk; parallel agents receive it evaluated, as
  -- they receive the shared indexes ('prepare').
  let ready :: ()
      ready = case msPar input of
        EvaluateBy Sequential   -> ()
        EvaluateBy (ParChunk _) -> value `deepseq` ()
        EvaluateInGroups        -> value `deepseq` ()
  ready `pseq` commitStage context
                           ix
                           event
                           (Stage (callback value))
                           env
                           ledgers
                           records
commitStage context@(Execution (Spec input) _ term _ _) ix event
            (Stage (callback :: StageFn m e w)) env ledgers records = do
  (accounts, contracts, written) <- evaluateStage context ix ledgers records env callback
  let note :: NoteT m
      note = noteAt (Model event) term

      committed :: Ledgers m
      committed = Ledgers
        { accountLedger  = commitColumns (msCommit input) note accounts (accountLedger ledgers)
        , contractLedger = commitColumns (msCommit input) note contracts (contractLedger ledgers) }

      -- Apply only the statically permitted fields; the record is forced before it is shared.
      patched :: Map (KeyT m) (RecordT m Val)
      patched = Map.intersectionWith
        (\writes record -> forceRecord (patch writes record)) written records
  accountLedger committed `seq` contractLedger committed `seq` pure (committed, patched)

-- | Commits a stage in turn: the model's order gives the acting agents; each turn evaluates one
-- agent, commits its postings one by one in call order, and patches its record before the next turn
-- is evaluated. Every turn reads the entrance view of the stage through the readouts a simultaneous
-- stage has, and the ledgers as the earlier turns left them through 'viewTurn'. A turn reads the
-- acting agent's record as its earlier turns left it. The environment is that of the stage's
-- entrance and does not change between turns.
--
-- Generators: the order uses the stage's slot with agent index @-1@; turn @n@ uses the stage's
-- slot with agent index @n@, so an agent acting twice draws from two coordinates. The result
-- depends only on the run setting and the declared order; no agent is evaluated in parallel.
commitTurns :: forall m. Sig m
            => Execution m
            -> Int
            -> EventT m
            -> Turns m
            -> TurnStage m (EnvT m)
            -> Map (KeyT m) (EnvT m)
            -> Ledgers m
            -> Map (KeyT m) (RecordT m Val)
            -> Either EvalError (Ledgers m, Map (KeyT m) (RecordT m Val))
commitTurns (Execution spec@(Spec input) run term termIx common) ix event (Turns order)
            (TurnStage (callback :: TurnFn m (EnvT m) w)) env ledgers records = do
  keys <- locating term
                   (Just (StageIx ix))
                   Nothing
                   (order entrance term (turnGen (-1)))

  common `deepseq` foldM turn (ledgers, records) (zip [0..] keys)
  where
    entrance :: StageView m
    entrance = viewOf spec run ledgers common

    note :: NoteT m
    note = noteAt (Model event) term

    turnGen :: Int -> StdGen
    turnGen position = deriveGenKit (runSeed (runBase run))
                                    termIx
                                    (ix - 1)
                                    (AgentIx position)

    turn :: (Ledgers m, Map (KeyT m) (RecordT m Val))
         -> (Int, KeyT m)
         -> Either EvalError (Ledgers m, Map (KeyT m) (RecordT m Val))
    turn (current, currentRecords) (position, key) =
      locating term
               (Just (StageIx ix))
               (Just (Text.pack (show key))) $ do
        (parameters, record, environment) <- acting currentRecords key

        output <- callback (turnView current)
                           environment
                           term
                           (AgentIx position)
                           (turnGen position)
                           key
                           parameters
                           record

        let committed :: Ledgers m
            committed = Ledgers
              { accountLedger  = foldl' (flip (Indexed.post note))
                                        (accountLedger current)
                                        (toLedger output)
              , contractLedger = foldl' (flip (Indexed.post note))
                                        (contractLedger current)
                                        (toContracts output) }

            patched :: Map (KeyT m) (RecordT m Val)
            patched = Map.insert key (forceRecord (patch (toWrites output) record)) currentRecords

        accountLedger committed `seq` contractLedger committed `seq` pure (committed, patched)

    -- The entrance view with the readouts of the ledgers the earlier turns committed.
    turnView :: Ledgers m -> StageView m
    turnView current = entrance
      { viewTurn = Just TurnView { turnLedger    = readersOf (accountLedger current)
                                 , turnContracts = readersOf (contractLedger current) } }

    -- An order may name only agents of the population.
    acting :: Map (KeyT m) (RecordT m Val)
           -> KeyT m
           -> Either EvalError (AgentParamsT m, RecordT m Val, EnvT m)
    acting currentRecords key =
      case (Map.lookup key (msAgents input), Map.lookup key currentRecords, Map.lookup key env) of
        (Just parameters, Just record, Just environment) -> Right (parameters, record, environment)
        _                                              ->
          invariant "a stage in turn names an agent outside the population"

-- | Traverses an ascending key map while supplying each zero-based AgentIx (Definition 2.2).
traverseWithIndex :: forall k a b e. Ord k
                  => (AgentIx -> k -> a -> Either e b) -> Map k a -> Either e (Map k b)
traverseWithIndex f values = Map.fromAscList <$> traverse apply (zip [0..] (Map.toAscList values))
  where
    apply :: (Int, (k, a)) -> Either e (k, b)
    apply (ix, (key, value)) = (key,) <$> f (AgentIx ix) key value

-- | Returns the zero-based integer carried by a run-relative TermIx (Definition 2.2).
termIxValue :: TermIx -> Int
termIxValue (TermIx value) = value
