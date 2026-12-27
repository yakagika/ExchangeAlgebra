{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The model value, the standard run of a 'ModelSig' instance, and its long-format rows.
--
-- = Idea
--
-- Writing a model is writing one 'ModelSig' instance; this module exports the class with its
-- assembly methods ('setup', 'checkRun', 'stageOf', 'initialState', 'records', 'settlement',
-- 'sharedUpdate', 'retention'), so a module that writes an instance imports it.
-- 'mkModel', the only public way to build a t'Model', runs the instance's 'setup' and fills the
-- rest from its methods; 'withParallelAgents', 'withParallel', 'withTreeCommit', and
-- 'withRetention' change how to run on the model value.
-- Observations are values composed with '<>' ('observeAgents', 'observeTotal', 'observeFields',
-- the checked 'observeAgentsChecked', and the choice 'finalJournals'), written as rows of a fixed
-- long format (type t'Obs'). 'runModel' builds and runs any model from its input;
-- 'streamModel' hands each term's rows (and, when chosen, entries) to a driver's sink. A model that
-- needs another output shape folds snapshots through 'simulate'. Drivers that step terms
-- themselves reach the evaluator's entrances through 'specOf' and 'startModel'.
--
-- = Layer and dependencies
--
-- Generic layer, above "ExchangeAlgebra.Simulation.Eval" and "ExchangeAlgebra.Simulation.Context".
-- Imports "ExchangeAlgebra.Simulation.Internal" (the class and the model's types),
-- "ExchangeAlgebra.Simulation.Eval" (the per-term entrances and snapshots), and
-- "ExchangeAlgebra.Simulation.Types"; used by models (their instances), drivers, and tests.
--
-- = Order of the checks of a run
--
-- 'setup' ('SetupRejected'), the construction checks of the model ('SimulationFailed' with
-- 'InvalidModel'), the library's run range and the model's 'checkRun' ('RunRejected'), the opening
-- entries and the initial states, then the terms ('SimulationFailed' with 'RunFailed', or
-- 'ObservationFailed' at the first failed checked row). The first failure wins.
--
-- Reading order: t'Model' and 'mkModel', 'specOf' and 'startModel', 'simulate', then t'Obs',
-- t'Observation' and its combinators, 'runModel', and 'streamModel'.
module ExchangeAlgebra.Simulation.Model
  ( -- * Model signature (with the assembly methods)
    ModelSig(..)
  , SharedUpdate
    -- * Model value
  , Model
  , mkModel
  , modelSetup
  , withParallelAgents
  , withParallel
  , withTreeCommit
  , withRetention
    -- * Evaluator entrances of a model value
  , specOf
  , startModel
  , startModelOf
  , RunOf(..)
  , plainRun
    -- * Snapshots
  , When(..)
  , Snapshot
  , snapWhen
  , snapTerm
  , snapAccounts
  , snapContracts
  , snapRecords
  , snapAgents
  , snapShared
  , snapObserved
  , snapJournal
  , snapContractJournal
    -- * General run
  , Failure(..)
  , simulate
  , simulateOf
    -- * Standard observation
  , Obs(..)
  , ObsValue(..)
  , ObservableRecord
  , Observation
  , observeAgents
  , observeAgentsChecked
  , ObsFailure(..)
  , observeTotal
  , observeTotalChecked
  , observeAgentsContract
  , observeAgentsContractChecked
  , observeTotalContract
  , observeTotalContractChecked
  , observeFields
  , finalJournals
    -- * Standard run
  , Journals(..)
  , Report(..)
  , RunError(..)
  , runModel
  , runModelWith
  , ChunkContent(..)
  , TermChunk(..)
  , streamModel
  , streamModelWith
  , streamModelWithOf
  ) where

import Control.DeepSeq (rnf)
import qualified Data.Text as Text
import Data.Binary (Binary)
import Data.Bifunctor (first)
import Data.Foldable (toList)
import Data.List ((\\))
import Data.Proxy (Proxy(..))
import qualified Data.Sequence as Seq
import Data.Void (Void, absurd)
import System.Random (StdGen)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import GHC.Generics ( (:*:)(..)
                    , C
                    , D
                    , Generic(..)
                    , K1(..)
                    , M1(..)
                    , S
                    , Selector(..)
                    , U1(..) )

import ExchangeAlgebra.Journal (Journal)
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Algebra as Algebra
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed

import ExchangeAlgebra.Simulation.Eval ( Boundary
                     , Par(..)
                     , Spec )
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import ExchangeAlgebra.Simulation.Record.Internal (RecordSpec(..))
import ExchangeAlgebra.Simulation.Internal ( Agent(..)
                         , AgentView(..)
                         , Ctx(..)
                         , Frame(..)
                         , Ledgers(..)
                         , StageView(..)
                         , Behavior
                         , Initial
                         , ModelSig(..)
                         , NoteT
                         , RecordRules(..)
                         , Run(..)
                         , RunOf(..)
                         , plainRun
                         , SettlementSpec
                         , Setup(..)
                         , SharedUpdate
                         , Sig
                         , Snapshot
                         , When(..)
                         , snapAccounts
                         , snapAgents
                         , snapContractJournal
                         , snapContracts
                         , snapJournal
                         , snapObserved
                         , snapRecords
                         , snapShared
                         , snapTerm
                         , snapWhen )
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy)
import ExchangeAlgebra.Simulation.Random (Label)
import ExchangeAlgebra.Simulation.Record (Val)
import ExchangeAlgebra.Simulation.Types ( EvalError(..)
                      , NumericFailure(..)
                      , Readers
                      , Signed(..)
                      , SpecError
                      , KitEvent(Carryover) )

------------------------------------------------------------------
-- * Model value
------------------------------------------------------------------

-- | A model as data, built from one 'ModelSig' instance. Abstract: the constructor and the fields
-- are not exported, so 'mkModel' is the only way to build one and no field is replaced from
-- outside except through 'withParallelAgents', 'withParallel', 'withTreeCommit', and
-- 'withRetention'. Every other field holds the result of one method; the input itself is not kept.
data Model m = Model
  { builtSetup      :: Setup m                    -- ^ What the model's 'setup' returned.
  , builtBehavior   :: EventT m -> Behavior m     -- ^ 'stageOf' of the setup's parameters.
  , builtInitial    :: Initial m (RecordT m Val)  -- ^ 'initialState'.
  , builtRecords    :: RecordRules m              -- ^ 'records'.
  , builtSettlement :: SettlementSpec m           -- ^ 'settlement'.
  , builtShared     :: SharedUpdate m             -- ^ 'sharedUpdate'.
  , builtRunCheck   :: RunOf m -> Either (SetupErrorT m) () -- ^ 'checkRunWith' of the input.
  , builtRetention  :: LedgerPolicy               -- ^ 'retention', or 'withRetention'.
  , builtParallel   :: Eval.Evaluation            -- ^ 'withParallelAgents' or 'withParallel'.
  , builtCommit     :: Eval.Commit                -- ^ How stages commit ('withTreeCommit').
  }

-- | Builds a model from its raw input: runs the model's 'setup', then fills every field from the
-- instance's methods ('stageOf' applied once to the setup's parameters, 'checkRun' applied to
-- the input). The only public way to build a t'Model', so every model value went through its own
-- 'setup': the guarantee is that the model's user cannot bypass it, not that 'setup' checks
-- enough. Execution is sequential until 'withParallelAgents' or 'withParallel' changes it.
--
-- Failure: an input rejection of 'setup'. 'InputT' is not injective, so a caller
-- names the model: @mkModel \@M input@.
mkModel :: forall m. Sig m => InputT m -> Either (SetupErrorT m) (Model m)
mkModel input = do
  prepared <- setup @m input
  let proxy :: Proxy m
      proxy = Proxy

  pure Model
    { builtSetup      = prepared
    , builtBehavior   = stageOf @m (setupParams prepared)
    , builtInitial    = initialState @m
    , builtRecords    = records @m
    , builtSettlement = settlement @m
    , builtShared     = sharedUpdate proxy
    , builtRunCheck   = checkRunWith proxy input
    , builtRetention  = retention proxy
    , builtParallel   = Eval.EvaluateBy Sequential
    , builtCommit     = Eval.CommitSequential }

-- | The setup the model was built from (its endogenous parameters, agents, shared state, and
-- opening entries), for drivers and observations. A reader only.
modelSetup :: Model m -> Setup m
modelSetup = builtSetup

-- | Evaluates the agents of simultaneous stages in parallel, for example
-- @runModelWith withParallelAgents@. By default the agents are evaluated one at a time, on one
-- core. With this setting the library divides them into groups, so you choose only the number of
-- cores, for example with @+RTS -N6@ in a program linked with @-threaded@.
--
-- The agents are assigned to the groups round-robin, in key order. A few busy neighbors, such as
-- the banks among many households, can therefore be evaluated on several cores. A later version may
-- divide the agents in another way.
--
-- For the same model, run, and commit setting, the results are bit-for-bit identical to those of
-- the sequential evaluation, for every number of cores. When several agents of a stage fail, the
-- run reports the failure with the smallest key, as the sequential evaluation does.
--
-- This holds when the computations of the model terminate, raise no exception, and signal a failure
-- as a 'Left'. A parallel stage evaluates the whole value of
-- 'ExchangeAlgebra.Simulation.Context.stageWith' before the agents act, including the parts that no
-- agent reads. If the evaluation of such a part raises an exception or never ends, the run gives no
-- result, even when the sequential evaluation would.
--
-- Starting parallel work takes time. When the agents of a stage have little to do, for example in a
-- model with few agents, a run can take longer than with the sequential evaluation.
--
-- This setting and 'withParallel' replace each other: the one applied last takes effect. Neither
-- changes stages in turn ('ExchangeAlgebra.Simulation.Context.stageInTurn'), which evaluate one
-- turn at a time.
withParallelAgents :: Model m -> Model m
withParallelAgents built = built { builtParallel = Eval.EvaluateInGroups }

-- | Changes the execution strategy. A choice of how to run, not a property of the model, so it is
-- set on the model value; sequential and chunked runs agree bit for bit (the evaluator's law) when
-- the computations of the model meet the condition in 'withParallelAgents'. Use that setting to let
-- the library divide the agents.
withParallel :: Par -> Model m -> Model m
withParallel strategy built = built { builtParallel = Eval.EvaluateBy strategy }

-- | Adds the postings of simultaneous stages along a fixed tree, for example
-- @runModelWith (withTreeCommit . withParallelAgents)@. By default the evaluator adds the postings
-- of a stage to the ledgers one agent at a time. With this setting it assigns the agents, in key
-- order, round-robin to 61 groups, sums the entries of each group, adds neighboring groups in
-- pairs, level by level, and adds the total to the ledgers. Both ways add the postings on one core;
-- 'withParallelAgents' and 'withParallel' choose how the agents are evaluated.
--
-- The group of an agent depends only on its position in key order. For the same build, model, and
-- run, the results are therefore bit-for-bit identical for every number of cores (@+RTS -N@) and
-- for every way of evaluating the agents: one at a time, with 'withParallelAgents', or with a valid
-- 'withParallel' strategy. The computations of the model must meet the condition in
-- 'withParallelAgents'. A later version that groups the agents differently could change the
-- rounding of the results, and the ChangeLog would say so.
--
-- They can differ from the results of the default commit, because the rounding of floating-point
-- sums depends on the order of addition (law IX-12 of "ExchangeAlgebra.Simulation.Ledger.Indexed"):
--
-- * If the agents make the same postings under both commits, the journals receive the same entries
--   in the same order. Net balances, side totals, and flows can round differently. Both commits
--   satisfy the same error bound (IX-2 and IX-8b), which grows with the sum of the absolute
--   entries. After large entries cancel, the difference can therefore be large relative to the
--   balance that remains, and one commit can leave zero where the other does not.
-- * The difference can change the amounts of the closing entries, which are read from the flows,
--   and which balances a carryover drops as exactly zero. Through the balances that the agents
--   read, it can also change their later decisions.
-- * The amounts are equal when every partial sum is exact. For a base, this holds, for example,
--   when all of its entries, including earlier ones, are integers whose absolute values sum to less
--   than @2^53@.
--
-- This setting does not change stages in turn
-- ('ExchangeAlgebra.Simulation.Context.stageInTurn'), which commit one turn at a time, or the
-- carryover at the end of a term.
withTreeCommit :: Model m -> Model m
withTreeCommit built = built { builtCommit = Eval.CommitTree Eval.treeGroups }

-- | Changes how much ledger history the run keeps. As 'withParallel', a choice of how to run: the
-- readouts and the observed rows do not depend on it as long as the retained window covers every
-- reading; the journals an observation reads ('snapJournal', 'finalJournals') do.
withRetention :: LedgerPolicy -> Model m -> Model m
withRetention policy built = built { builtRetention = policy }

------------------------------------------------------------------
-- * Evaluator entrances of a model value
------------------------------------------------------------------

-- | The validated specification of a model value, for drivers that step terms themselves
-- ('ExchangeAlgebra.Simulation.Eval.runTerm', 'ExchangeAlgebra.Simulation.Eval.runTermChecked') and
-- read stage numbers ('ExchangeAlgebra.Simulation.Eval.specEventIndex'). It runs the construction
-- checks of 'ExchangeAlgebra.Simulation.Eval.Internal.mkSpec' on the model's behavior as applied to
-- its parameters, so the active events, their stage numbers, and the writer checks come from one
-- set of events.
specOf :: forall m. Sig m => Model m -> Either SpecError (Spec m)
specOf built = Eval.mkSpec description
  where
    description :: Eval.ModelSpec m
    description = (Eval.modelSpec (builtSetup built) record
                                  (builtBehavior built) (builtSettlement built))
      { Eval.msCommonBoundary = builtShared built
      , Eval.msLedgerPolicy   = builtRetention built
      , Eval.msPar            = builtParallel built
      , Eval.msCommit         = builtCommit built }

    record :: RecordSpec (AgentView m) (TermT m) (KeyT m) (RecordT m)
    record = case builtRecords built of
      RecordRules rules -> RecordSpec { rsRules = rules, rsInit = initialize }

    initialize :: StdGen -> TermT m -> AgentView m -> Either EvalError (RecordT m Val)
    initialize gen term (AgentView view key parameters index) =
      let Ctx action = builtInitial built
      in fst <$> action Frame
        { frameAccounts  = viewLedger view
        , frameContracts = viewContracts view
        , frameShared    = viewCommon view
        , frameParams    = viewParams view
        , frameAgents    = viewAgents view
        , frameTerm      = term
        , frameEnv       = emptyEnv (Proxy :: Proxy m)
        , frameFocus     = Agent key parameters () index gen
        , frameTurn      = Nothing
        , frameRun       = viewRun view }

-- | The boundary before the first term of a run of a model value, after every check a run makes
-- before its first term, in the order of the module header: the construction checks, the library's
-- run range ('ExchangeAlgebra.Simulation.Eval.Internal.validateRun'), the model's 'checkRun', the
-- opening entries, and the initial states. Every run of a model value starts here ('simulate',
-- 'runModel', 'streamModel'), and so does a driver that steps terms itself.
startModel :: Sig m => Model m -> Run (TermT m) -> Either (RunError m) (Spec m, Boundary m)
startModel built = startModelOf built . plainRun

-- | 'startModel' under a whole run setting: the library's t'Run' and the source of draws given from
-- outside the model (the type t'ExchangeAlgebra.Simulation.Types.RunSettingT'). The checks and
-- their order are those of 'startModel', with the model's 'checkRunWith' in place of 'checkRun';
-- the boundary carries the setting, so every later term of the run reads it.
-- @'startModel' built run@ is @'startModelOf' built ('plainRun' run)@.
startModelOf :: Sig m => Model m -> RunOf m -> Either (RunError m) (Spec m, Boundary m)
startModelOf built setting = do
  specification <- first (SimulationFailed . InvalidModel) (specOf built)
  first (SimulationFailed . RunFailed) (Eval.validateRun (runBase setting))
  first RunRejected (builtRunCheck built setting)
  world <- first (SimulationFailed . RunFailed) (Eval.initialWorldOf specification setting)
  pure (specification, world)

------------------------------------------------------------------
-- * General run
------------------------------------------------------------------

-- | Why a run did not complete: the model failed its construction checks, or the evaluation
-- failed.
data Failure
  = InvalidModel SpecError -- ^ A construction check of 'specOf'.
  | RunFailed EvalError    -- ^ The library's run range, the opening, or a term.
  deriving stock (Eq, Show)

-- | Runs a model value ('startModel'), then folds every snapshot of the run in order. Pure: the
-- same model, run, and fold give the same result, so an outer optimizer may call it as an
-- objective. The general entrance: 'runModel' is its standard form with the library's rows, and a
-- model that needs another output shape uses this. It never returns 'SetupRejected' or
-- 'ObservationFailed'.
simulate :: forall m o. Sig m
         => Model m
         -> Run (TermT m)
         -> (o -> Snapshot m -> o)
         -> o
         -> Either (RunError m) o
simulate built = simulateOf built . plainRun

-- | 'simulate' under a whole run setting ('startModelOf'). @'simulate' built run@ is
-- @'simulateOf' built ('plainRun' run)@.
simulateOf :: forall m o. Sig m
           => Model m
           -> RunOf m
           -> (o -> Snapshot m -> o)
           -> o
           -> Either (RunError m) o
simulateOf built setting observe initial = do
  (_, world) <- startModelOf built setting
  go initial world
  where
    go :: o -> Boundary m -> Either (RunError m) o
    go out world = case Eval.runTermChecked (\acc point -> Right (observe acc point)) out world of
      Left (Eval.TermFailed problem) -> Left (SimulationFailed (RunFailed problem))
      Left (Eval.ObservationStopped impossible) -> absurd (impossible :: Void)
      Right Nothing -> Right out
      Right (Just (nextOut, next)) -> go nextOut next

------------------------------------------------------------------
-- * Standard observation
------------------------------------------------------------------

-- | One observed value in the library's long format: where and when, whose ('Nothing' for
-- a whole-model total), the name, and the value. The library fixes this row, so a model
-- declares no row
-- type. 'Snapshot' is the separate read-only value passed to observation callbacks.
data Obs m = Obs
  { obsWhen  :: When (EventT m) -- ^ Observation point.
  , obsTerm  :: TermT m         -- ^ Term of the snapshot (the next term at @NextBoundary@).
  , obsAgent :: Maybe (KeyT m)  -- ^ The agent, or 'Nothing' for a total.
  , obsName  :: Label           -- ^ Name; a 'Map' field adds its key as a suffix.
  , obsValue :: Double          -- ^ Value.
  }
  deriving stock (Generic)

deriving stock instance (Show (EventT m), Show (TermT m), Show (KeyT m)) => Show (Obs m)

deriving stock instance (Eq (EventT m), Eq (TermT m), Eq (KeyT m)) => Eq (Obs m)

deriving anyclass instance (Binary (EventT m), Binary (TermT m), Binary (KeyT m)) => Binary (Obs m)

-- | Conversion of a record field's value into observed values: pairs of a name suffix (empty for
-- the value itself) and a number. 'observeFields' writes every field through it, so a field whose
-- type has no instance stops at compile time.
--
-- Laws. Object: 'toObsValues'. Premise: none. Relations:
--
-- * @toObsValues x = [("", x)]@ for 'Double'; the same after 'fromIntegral' for 'Int' and after
--   'getSigned' for t'Signed'.
-- * @toObsValues Nothing = []@ and @toObsValues (Just x) = toObsValues x@.
-- * @toObsValues table = [(keySuffix k <> s, v) | (k, x) <- Map.toAscList table,
--   (s, v) <- toObsValues x]@ with @keySuffix k = "[" <> show k <> "]"@: entries in ascending key
--   order.
-- * @toObsValues () = []@.
--
-- Observed: the list itself. Tolerance: exact ('fromIntegral' is exact below 2^53 in magnitude).
-- Instances: all of those below.
class ObsValue a where
  -- | The suffixes and values of one field value, in order.
  toObsValues :: a -> [(Label, Double)]

-- | One value, no suffix.
instance ObsValue Double where
  toObsValues value = [("", value)]

-- | One value, no suffix.
instance ObsValue Int where
  toObsValues count = [("", fromIntegral count)]

-- | One value (the signed index readout), no suffix.
instance ObsValue Signed where
  toObsValues net = [("", getSigned net)]

-- | No row when absent.
instance ObsValue a => ObsValue (Maybe a) where
  toObsValues = maybe [] toObsValues

-- | The rows of every entry in ascending key order, each suffixed with its key.
instance (Show k, ObsValue v) => ObsValue (Map k v) where
  toObsValues table = [ (keySuffix key <> suffix, value)
                      | (key, entry) <- Map.toAscList table
                      , (suffix, value) <- toObsValues entry ]

-- | No row: a unit field.
instance ObsValue () where
  toObsValues () = []

-- | Name suffix of a map key.
keySuffix :: Show k => k -> Label
keySuffix key = "[" <> Text.pack (show key) <> "]"

-- | Generic traversal of a record for 'observeFields': fields in declaration order, each named by
-- its selector. Not exported.
class GObsFields f where
  -- | The named values of every field, in declaration order.
  gObsFields :: f p -> [(Label, Double)]

-- | The data type: its constructor's fields.
instance GObsFields f => GObsFields (M1 D meta f) where
  gObsFields (M1 inner) = gObsFields inner

-- | The (single) constructor: its fields.
instance GObsFields f => GObsFields (M1 C meta f) where
  gObsFields (M1 inner) = gObsFields inner

-- | One field: its values, named by the selector and the suffix.
instance (Selector meta, GObsFields f) => GObsFields (M1 S meta f) where
  gObsFields field@(M1 inner) = [ (Text.pack (selName field) <> suffix, value)
                                | (suffix, value) <- gObsFields inner ]

-- | The field's value, through 'ObsValue'.
instance ObsValue a => GObsFields (K1 i a) where
  gObsFields (K1 value) = toObsValues value

-- | Left fields, then right fields.
instance (GObsFields f, GObsFields g) => GObsFields (f :*: g) where
  gObsFields (left :*: right) = gObsFields left <> gObsFields right

-- | A record without fields ('ExchangeAlgebra.Simulation.Types.NoRecord').
instance GObsFields U1 where
  gObsFields U1 = []

-- | A state record whose every field has an 'ObsValue' instance, so 'observeFields' can write
-- it. A record with a sum type or a field of another type does not satisfy it.
type ObservableRecord m = GObsFields (Rep (RecordT m Val))

-- | What a standard run returns: rows of the library's format, and the choice of the last journals
-- ('finalJournals'). Built from 'observeAgents', 'observeTotal', 'observeFields', their contract
-- and checked forms, and the choice, composed with '<>'. Abstract: rows are read only through
-- t'Report' and t'TermChunk'. Whether a chunk carries its term's entries is an argument of
-- 'streamModel' ('ChunkContent'), since only a stream has chunks.
--
-- At each observation point, the standard runs check the readings first. If a check fails, the run
-- stops there. Otherwise it evaluates every row, even if you never read it. If the computation of a
-- row raises an exception, the run therefore raises it at the observation point.
--
-- Laws. Object: the rows and the choice of an observation. Premise: none. Relations: the 'Monoid'
-- laws; the choice of @a <> b@ is that of @a@ or of @b@ (so composition is idempotent on it); the
-- rows of @a <> b@ at a snapshot fail with the first failure of @a@, else of @b@. Row order over a
-- run: observation points in run order, then the operands in composition order, then (within one
-- operand) agents in ascending key order, fields in declaration order, and map keys in ascending
-- order. Observed: the rows of 'reportRows' (and of 'chunkRows' term by term), 'reportJournals',
-- and the 'ObservationFailed' error. Tolerance: exact (rows are values read, not sums).
-- Instances: this one.
data Observation m = Observation
  { observeRows       :: Snapshot m -> Either (ObsFailure m) [Obs m] -- ^ Rows of one snapshot.
  , keepFinalJournals :: Bool                   -- ^ Return the last journals ('finalJournals').
  }

-- | Rows of the left, then rows of the right (the first failure wins); a choice made by either is
-- made.
instance Semigroup (Observation m) where
  left <> right = Observation { observeRows       = \snapshot -> (<>) <$> observeRows left snapshot
                                                                     <*> observeRows right snapshot
                              , keepFinalJournals = keepFinalJournals left
                                                 || keepFinalJournals right }

-- | No row and no choice.
instance Monoid (Observation m) where
  mempty = Observation { observeRows       = const (Right [])
                       , keepFinalJournals = False }

-- | Why a checked row could not be read: where, when, whose, which name, and the numeric cause.
-- The standard runs stop at the first one ('ObservationFailed').
data ObsFailure m = ObsFailure
  { failedWhen  :: When (EventT m) -- ^ Observation point.
  , failedTerm  :: TermT m         -- ^ Term of the snapshot.
  , failedAgent :: Maybe (KeyT m)  -- ^ The agent, or 'Nothing' for a total.
  , failedName  :: Label           -- ^ Name of the row.
  , failedCause :: EvalError       -- ^ The numeric failure, as
                                   -- @ExchangeAlgebra.Simulation.Context.checked@ turns it.
  }

deriving stock instance (Show (EventT m), Show (TermT m), Show (KeyT m)) => Show (ObsFailure m)

-- | Rows taken only at one observation point.
atPoint :: forall m. Sig m
        => When (EventT m)
        -> (Snapshot m -> Either (ObsFailure m) [Obs m])
        -> Observation m
atPoint point rows = mempty { observeRows = selected }
  where
    -- The rows at the chosen point, nothing elsewhere.
    selected :: Snapshot m -> Either (ObsFailure m) [Obs m]
    selected snapshot
      | snapWhen snapshot == point = rows snapshot
      | otherwise                  = Right []

-- | One row of a snapshot.
rowOf :: Snapshot m -> Maybe (KeyT m) -> (Label, Double) -> Obs m
rowOf snapshot agent (name, value) = Obs { obsWhen  = snapWhen snapshot
                                         , obsTerm  = snapTerm snapshot
                                         , obsAgent = agent
                                         , obsName  = name
                                         , obsValue = value }

-- | One row per agent at the point: the value the function reads for that agent, given its key
-- and its endogenous parameters, from the frozen accounting readouts.
observeAgents :: forall m. Sig m
              => When (EventT m)
              -> Label
              -> (KeyT m -> AgentParamsT m -> Readers (NoteT m) (BaseT m) -> Double)
              -> Observation m
observeAgents point name reading = atPoint point (Right . rows)
  where
    -- One row per agent, in key order.
    rows :: Snapshot m -> [Obs m]
    rows snapshot = [ rowOf snapshot (Just agent) (name, reading agent params book)
                    | let book = snapAccounts snapshot
                    , (agent, params) <- Map.toAscList (snapAgents snapshot) ]

-- | The row of one reading that may fail, or its failure with the snapshot's coordinates, the
-- agent ('Nothing' for a total), and the name.
checkedRow :: NumericFailure e
           => Snapshot m
           -> Maybe (KeyT m)
           -> Label
           -> Either e Double
           -> Either (ObsFailure m) (Obs m)
checkedRow snapshot agent name reading = case reading of
  Left cause  -> Left ObsFailure { failedWhen  = snapWhen snapshot
                                 , failedTerm  = snapTerm snapshot
                                 , failedAgent = agent
                                 , failedName  = name
                                 , failedCause = EvalNumeric (numericLocation cause) }
  Right value -> Right (rowOf snapshot agent (name, value))

-- | 'observeAgents' for a reading that returns either a numeric failure or the value.
-- The standard runs stop at the first failure in agent key order and return its point, term,
-- agent, and name ('ObservationFailed'). They evaluate no later row, point, or term.
observeAgentsChecked :: forall m e. (Sig m, NumericFailure e)
                     => When (EventT m)
                     -> Label
                     -> (KeyT m -> AgentParamsT m -> Readers (NoteT m) (BaseT m) -> Either e Double)
                     -> Observation m
observeAgentsChecked point name reading = atPoint point rows
  where
    -- One row per agent, in key order; the first failure in key order.
    rows :: Snapshot m -> Either (ObsFailure m) [Obs m]
    rows snapshot = traverse (row snapshot) (Map.toAscList (snapAgents snapshot))

    -- The agent's row, or its failure with coordinates.
    row :: Snapshot m -> (KeyT m, AgentParamsT m) -> Either (ObsFailure m) (Obs m)
    row snapshot (agent, params) =
      checkedRow snapshot (Just agent) name (reading agent params (snapAccounts snapshot))

-- | 'observeTotal' for a reading that may fail, with the failure of 'observeAgentsChecked'.
observeTotalChecked :: forall m e. (Sig m, NumericFailure e)
                    => When (EventT m)
                    -> Label
                    -> (Readers (NoteT m) (BaseT m) -> Either e Double)
                    -> Observation m
observeTotalChecked point name reading = atPoint point row
  where
    -- The single row, without an agent, or its failure.
    row :: Snapshot m -> Either (ObsFailure m) [Obs m]
    row snapshot = pure <$> checkedRow snapshot Nothing name (reading (snapAccounts snapshot))

-- | 'observeAgentsChecked' on the contract ledger.
observeAgentsContractChecked
  :: forall m e. (Sig m, NumericFailure e)
  => When (EventT m)
  -> Label
  -> (KeyT m -> AgentParamsT m -> Readers (NoteT m) (CBaseT m) -> Either e Double)
  -> Observation m
observeAgentsContractChecked point name reading = atPoint point rows
  where
    -- One row per agent, in key order; the first failure in key order.
    rows :: Snapshot m -> Either (ObsFailure m) [Obs m]
    rows snapshot = traverse (row snapshot) (Map.toAscList (snapAgents snapshot))

    -- The agent's row, or its failure with coordinates.
    row :: Snapshot m -> (KeyT m, AgentParamsT m) -> Either (ObsFailure m) (Obs m)
    row snapshot (agent, params) =
      checkedRow snapshot (Just agent) name (reading agent params (snapContracts snapshot))

-- | 'observeTotalChecked' on the contract ledger.
observeTotalContractChecked :: forall m e. (Sig m, NumericFailure e)
                            => When (EventT m)
                            -> Label
                            -> (Readers (NoteT m) (CBaseT m) -> Either e Double)
                            -> Observation m
observeTotalContractChecked point name reading = atPoint point row
  where
    -- The single row, without an agent, or its failure.
    row :: Snapshot m -> Either (ObsFailure m) [Obs m]
    row snapshot = pure <$> checkedRow snapshot Nothing name (reading (snapContracts snapshot))

-- | One row at the point for the whole model: the value the function reads from the frozen
-- accounting readouts.
observeTotal :: forall m. Sig m
             => When (EventT m)
             -> Label
             -> (Readers (NoteT m) (BaseT m) -> Double)
             -> Observation m
observeTotal point name reading = atPoint point (Right . row)
  where
    -- The single row, without an agent.
    row :: Snapshot m -> [Obs m]
    row snapshot = [rowOf snapshot Nothing (name, reading (snapAccounts snapshot))]

-- | 'observeAgents' on the contract ledger (orders, backlogs, cohorts).
observeAgentsContract :: forall m. Sig m
                      => When (EventT m)
                      -> Label
                      -> (KeyT m -> AgentParamsT m -> Readers (NoteT m) (CBaseT m) -> Double)
                      -> Observation m
observeAgentsContract point name reading = atPoint point (Right . rows)
  where
    -- One row per agent, in key order.
    rows :: Snapshot m -> [Obs m]
    rows snapshot = [ rowOf snapshot (Just agent) (name, reading agent params book)
                    | let book = snapContracts snapshot
                    , (agent, params) <- Map.toAscList (snapAgents snapshot) ]

-- | 'observeTotal' on the contract ledger.
observeTotalContract :: forall m. Sig m
                     => When (EventT m)
                     -> Label
                     -> (Readers (NoteT m) (CBaseT m) -> Double)
                     -> Observation m
observeTotalContract point name reading = atPoint point (Right . row)
  where
    -- The single row, without an agent.
    row :: Snapshot m -> [Obs m]
    row snapshot = [rowOf snapshot Nothing (name, reading (snapContracts snapshot))]

-- | Every field of every agent's state at the point, through 'ObsValue': agents in key order,
-- fields in declaration order, named by the field (and the key of a 'Map' field). A model without
-- state ('ExchangeAlgebra.Simulation.Types.NoRecord') writes no row.
observeFields :: forall m. (Sig m, ObservableRecord m) => When (EventT m) -> Observation m
observeFields point = atPoint point (Right . rows)
  where
    -- Field rows of every agent, in key order.
    rows :: Snapshot m -> [Obs m]
    rows snapshot = [ rowOf snapshot (Just agent) named
                    | (agent, record) <- Map.toAscList (snapRecords snapshot)
                    , named <- gObsFields (from record) ]

-- | Choice: the run also returns the journals of both ledgers at its end ('reportJournals'). They
-- hold every entry under 'ExchangeAlgebra.Simulation.Ledger.KeepAll' and only the recent window
-- under 'ExchangeAlgebra.Simulation.Ledger.CarryoverAfter'. Not chosen by default, since the whole
-- history may be large.
finalJournals :: Observation m
finalJournals = mempty { keepFinalJournals = True }

------------------------------------------------------------------
-- * Standard run
------------------------------------------------------------------

-- | Journals of both ledgers, as 'snapJournal' and
-- 'snapContractJournal' materialize them.
data Journals m = Journals
  { accountJournal  :: Journal (NoteT m) Double (BaseT m)  -- ^ Accounting ledger.
  , contractJournal :: Journal (NoteT m) Double (CBaseT m) -- ^ Contract ledger.
  }
  deriving stock (Generic)

deriving anyclass instance ( Binary (Journal (NoteT m) Double (BaseT m))
                           , Binary (Journal (NoteT m) Double (CBaseT m)) )
                           => Binary (Journals m)

-- | What 'runModel' returns.
data Report m = Report
  { reportRows     :: [Obs m]            -- ^ Every row, in the order of t'Observation'.
  , reportJournals :: Maybe (Journals m) -- ^ The last journals, when 'finalJournals' is chosen.
  }

-- | Why a standard run did not complete: the model's 'setup' rejected the input, the model's
-- 'checkRun' rejected the run, the construction checks or the evaluation failed, or a checked
-- observation failed.
data RunError m
  = SetupRejected (SetupErrorT m)    -- ^ From 'mkModel'.
  | RunRejected (SetupErrorT m)      -- ^ From 'checkRun', before the opening entries.
  | SimulationFailed Failure         -- ^ Construction checks, run range, opening, or a term.
  | ObservationFailed (ObsFailure m) -- ^ The first failed checked row; the run stopped there.

deriving stock instance ( Show (SetupErrorT m)
                        , Show (EventT m)
                        , Show (TermT m)
                        , Show (KeyT m) )
                        => Show (RunError m)

-- | The standard run: builds the model from its input ('mkModel'), runs it term by term through
-- the evaluator's checked entrance ('ExchangeAlgebra.Simulation.Eval.runTermChecked'), and returns
-- the rows of the observation (and the last journals when chosen). Pure. A model writes no run
-- function: @runModel \@Leontief input run observation@. The checks come in the order of the module
-- header; the first failure wins, and a failed checked row stops the run there (no later point or
-- term is evaluated). Rows are accumulated in a t'Data.Sequence.Seq', so collecting them takes time
-- linear in their number. They are evaluated at their observation points (type t'Observation'), so
-- no unevaluated reading keeps the ledger of a past term in memory.
runModel :: forall m. Sig m
         => InputT m
         -> Run (TermT m)
         -> Observation m
         -> Either (RunError m) (Report m)
runModel = runModelWith id

-- | 'runModel' with a change of how to run applied to the built model, for example
-- @runModelWith (withRetention KeepAll . withParallel strategy)@.
runModelWith :: forall m. Sig m
             => (Model m -> Model m)
             -> InputT m
             -> Run (TermT m)
             -> Observation m
             -> Either (RunError m) (Report m)
runModelWith change input run observation = case mkModel @m input of
  Left rejected -> Left (SetupRejected rejected)
  Right built   -> observedRun (change built) run observation

-- | Runs a built model term by term through 'ExchangeAlgebra.Simulation.Eval.runTermChecked',
-- collecting the rows of each snapshot, and stops at the first failed row. Not a fold over
-- 'simulate': a pure fold cannot stop the evaluation.
observedRun :: forall m. Sig m
            => Model m
            -> Run (TermT m)
            -> Observation m
            -> Either (RunError m) (Report m)
observedRun built run observation = do
  (_, world) <- startModel built run
  go Seq.empty world
  where
    go :: Seq.Seq (Obs m) -> Boundary m -> Either (RunError m) (Report m)
    go rows world = do
      result <- first termFailure (Eval.runTermChecked observe rows world)
      case result of
        Nothing -> Right (Report (toList rows) (lastJournals observation world))
        Just (nextRows, next) -> nextRows `seq` go nextRows next

    observe :: Seq.Seq (Obs m) -> Snapshot m -> Either (ObsFailure m) (Seq.Seq (Obs m))
    observe rows snapshot = (rows Seq.><) . Seq.fromList <$> evaluatedRows observation snapshot

-- | The rows of a snapshot, or the first failed checked row. The fields of the rows are evaluated,
-- because an unevaluated field can keep the ledgers of the snapshot in memory. For an agent,
-- evaluating the constructor is not enough: a key from @turnsBy@ can contain unevaluated parts.
evaluatedRows :: forall m. Sig m
              => Observation m
              -> Snapshot m
              -> Either (ObsFailure m) [Obs m]
evaluatedRows observation snapshot = do
  rows <- observeRows observation snapshot
  foldr (seq . evaluated) () rows `seq` pure rows
  where
    evaluated :: Obs m -> ()
    evaluated (Obs point term agent name value) =
      point `seq` name `seq` rnf (term, agent, value)

-- | The checked evaluator's two failure classes at the standard entrance.
termFailure :: Eval.TermStop (ObsFailure m) -> RunError m
termFailure (Eval.TermFailed problem) = SimulationFailed (RunFailed problem)
termFailure (Eval.ObservationStopped problem) = ObservationFailed problem

-- | Materialize final journals only when selected, including an empty run's opening.
lastJournals :: forall m. Sig m => Observation m -> Boundary m -> Maybe (Journals m)
lastJournals observation world
  | keepFinalJournals observation = Just Journals
      { accountJournal  = Indexed.journal (accountLedger ledgers)
      , contractJournal = Indexed.journal (contractLedger ledgers) }
  | otherwise = Nothing
  where
    ledgers :: Ledgers m
    ledgers = Eval.boundaryLedgers world

-- | What each chunk of 'streamModel' carries: the term's rows only, or also the entries posted in
-- that term (the opening's in the first term), taken after the settlement and before the
-- carryover, so the carryover's own entries are in no chunk. A choice of the stream, not of the
-- observation: 'runModel' has no chunk.
--
-- Law (exact): with 'RowsAndEntries', the chunks' journals of a nonempty run together hold every
-- entry the run posted except carryover entries; under 'ExchangeAlgebra.Simulation.Ledger.KeepAll'
-- they equal the run's last journals. An empty run emits no chunk; 'finalJournals' returns its
-- opening.
data ChunkContent
  = RowsOnly       -- ^ Rows only.
  | RowsAndEntries -- ^ Rows and the term's entries of both ledgers.
  deriving stock (Eq, Show)

-- | What 'streamModel' hands to the sink after each term. Its rows are those of the term's
-- observation points, including @NextBoundary@, whose rows carry the next term ('obsTerm'). A
-- driver writes it with 'Binary' and reads it back with 'Data.Binary.decode'; the file layout is
-- the driver's. The 'Binary' encoding follows the field types (a 'Label' as its UTF-8 byte count
-- and bytes) and is not kept stable across versions of the library, so a build reads back only the
-- chunks it wrote.
data TermChunk m = TermChunk
  { chunkTerm     :: TermT m            -- ^ The completed term.
  , chunkRows     :: [Obs m]            -- ^ The term's rows, in the order of t'Observation'.
  , chunkJournals :: Maybe (Journals m) -- ^ The term's entries, with 'RowsAndEntries'.
  }
  deriving stock (Generic)

deriving anyclass instance (Binary (TermT m), Binary (Obs m), Binary (Journals m))
                           => Binary (TermChunk m)

-- | The standard run with sequential output: as 'runModel', but after each term
-- the term's chunk goes to the sink, in term order, and the run keeps no row. Evaluation stays
-- pure (the chunks come from the evaluator's per-term entrance); the sink is the only IO. With
-- 'ExchangeAlgebra.Simulation.Ledger.CarryoverAfter' retention (through 'streamModelWith'), memory
-- holds the recent window only, the chunks hold every entry ('RowsAndEntries'), and balances stay
-- exact through the carryover. Returns the last journals when 'finalJournals' is chosen. A rejected
-- input or run writes no chunk; a failed term or checked row returns 'Left' after the chunks of the
-- completed terms (no chunk of the failed term). The sink receives only evaluated rows, so an
-- exception in the computation of a row is raised before the chunk of its term reaches the sink.
-- With KeepAll and RowsAndEntries, scanning retained journals costs quadratic time in the number of
-- terms for a bounded number of entries per term; CarryoverAfter bounds that scan.
--
-- Contract with the driver: an exception of the sink propagates as an IO exception and ends the
-- run; the chunks of the terms before it were handed over complete, and what the failing call
-- wrote is the sink's responsibility (write to a temporary file and rename, or truncate to the
-- last complete chunk). A run whose sink failed is run again from the start; there is no resume.
streamModel :: Sig m
            => InputT m
            -> Run (TermT m)
            -> Observation m
            -> ChunkContent
            -> (TermChunk m -> IO ())
            -> IO (Either (RunError m) (Maybe (Journals m)))
streamModel = streamModelWith id

-- | 'streamModel' with a change of how to run applied to the built model.
streamModelWith :: forall m. Sig m
                => (Model m -> Model m)
                -> InputT m
                -> Run (TermT m)
                -> Observation m
                -> ChunkContent
                -> (TermChunk m -> IO ())
                -> IO (Either (RunError m) (Maybe (Journals m)))
streamModelWith change input = streamModelWithOf change input . plainRun

-- | 'streamModelWith' under a whole run setting ('startModelOf'): the library's t'Run' and the
-- source of draws given from outside the model (the type
-- t'ExchangeAlgebra.Simulation.Types.RunSettingT'). The checks, the chunks, and the contract with
-- the driver are those of 'streamModelWith'. @'streamModelWith' change input run@ is
-- @'streamModelWithOf' change input ('plainRun' run)@.
streamModelWithOf :: forall m. Sig m
                  => (Model m -> Model m)
                  -> InputT m
                  -> RunOf m
                  -> Observation m
                  -> ChunkContent
                  -> (TermChunk m -> IO ())
                  -> IO (Either (RunError m) (Maybe (Journals m)))
streamModelWithOf change input setting observation content sink = case mkModel @m input of
  Left problem -> pure (Left (SetupRejected problem))
  Right built -> case startModelOf (change built) setting of
    Left problem -> pure (Left problem)
    Right (_, world) -> go True world
  where
    go :: Bool -> Boundary m -> IO (Either (RunError m) (Maybe (Journals m)))
    go firstTerm world = case Eval.runTermChecked (observe firstTerm world)
                                                 (Seq.empty, Nothing)
                                                 world of
      Left problem -> pure (Left (termFailure problem))
      Right Nothing -> pure (Right (lastJournals observation world))
      Right (Just ((rows, journals), next)) -> do
        sink TermChunk { chunkTerm     = fst (Eval.boundaryTerm world)
                       , chunkRows     = toList rows
                       , chunkJournals = journals }
        go False next

    observe :: Bool -> Boundary m -> (Seq.Seq (Obs m), Maybe (Journals m))
            -> Snapshot m -> Either (ObsFailure m) (Seq.Seq (Obs m), Maybe (Journals m))
    observe firstTerm world (rows, journals) snapshot = do
      added <- evaluatedRows observation snapshot
      let nextRows :: Seq.Seq (Obs m)
          nextRows = rows Seq.>< Seq.fromList added

          captured :: Maybe (Journals m)
          captured = case (content, snapWhen snapshot) of
            (RowsAndEntries, TermEnd) -> Just (termJournals firstTerm world snapshot)
            _ -> journals
      nextRows `seq` pure (nextRows, captured)

-- | The entries appended this term, with the complete opening in the first chunk.
-- Opening entries can share a note with later events. Within each base and side,
-- the old terms form a prefix. List difference removes the first matching occurrence
-- of each old term, leaving this term's additions in order even when values repeat.
termJournals :: forall m. Sig m => Bool -> Boundary m -> Snapshot m -> Journals m
termJournals firstTerm world snapshot = Journals
  { accountJournal = current (accountLedger before) (snapJournal snapshot)
  , contractJournal = current (contractLedger before) (snapContractJournal snapshot) }
  where
    before :: Ledgers m
    before = Eval.boundaryLedgers world

    current :: forall b. Indexed.Partition b
            => Indexed.Ledger (NoteT m) b -> Journal (NoteT m) Double b
            -> Journal (NoteT m) Double b
    current old journal
      | firstTerm = journal
      | otherwise = Journal.fromMap $ HashMap.mapWithKey appended
          (HashMap.filterWithKey
            (\(event, term) _ -> event /= Carryover && term == snapTerm snapshot)
                             (Journal.toMap journal))
      where
        oldEntries :: HashMap (NoteT m) (Algebra.Alg Double b)
        oldEntries = Journal.toMap (Indexed.journal old)
        appended :: NoteT m -> Algebra.Alg Double b -> Algebra.Alg Double b
        appended note entries = Algebra.fromList
          (Algebra.toList entries \\ maybe [] Algebra.toList (HashMap.lookup note oldEntries))
