{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DefaultSignatures #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The model signature and every type its methods name. Model authors import
-- "ExchangeAlgebra.Simulation.Types" (the class), "ExchangeAlgebra.Simulation.Eval" (the
-- evaluator's types), "ExchangeAlgebra.Simulation.Context" (the context), and
-- "ExchangeAlgebra.Simulation.Model" (the model value and the standard run), which re-export what
-- is public from here. This module exports every constructor, including those the public modules
-- keep abstract (namely t'Ctx', t'Agent', t'Books', 'Entries', t'Opening'); its API is outside the
-- stability promise of the public modules.
--
-- = Why one module
--
-- 'ModelSig' assembles a model from its methods ('setup', 'stageOf', 'initialState', 'records',
-- 'settlement', 'sharedUpdate', 'retention', 'checkRun'). Their types name the
-- evaluator's 'Behavior' and t'SettlementSpec', the context's 'Initial' and t'RecordRules', the
-- initialization's t'Setup', and the run's t'Run'; those types in turn name the class's associated
-- types ('EventT', 'KeyT', 'BaseT', ...). Types that refer to each other must be declared in one
-- module (or be split with a boot file), so the class moved here from
-- "ExchangeAlgebra.Simulation.Types", with the representations of the evaluator
-- ("ExchangeAlgebra.Simulation.Eval") and the context ("ExchangeAlgebra.Simulation.Context") it
-- names. The generic axes and errors stay below in @ExchangeAlgebra.Simulation.Types.Foundation@,
-- which "ExchangeAlgebra.Simulation.Record" and "ExchangeAlgebra.Simulation.Ledger" import instead
-- of "ExchangeAlgebra.Simulation.Types".
--
-- = Layer and dependencies
--
-- Generic layer. Imports @ExchangeAlgebra.Simulation.Types.Foundation@,
-- "ExchangeAlgebra.Simulation.Record", "ExchangeAlgebra.Simulation.Ledger",
-- "ExchangeAlgebra.Simulation.Ledger.Indexed", and ExchangeAlgebra; imported by
-- "ExchangeAlgebra.Simulation.Types", "ExchangeAlgebra.Simulation.Eval",
-- "ExchangeAlgebra.Simulation.Context", and "ExchangeAlgebra.Simulation.Model". It holds
-- declarations only: no evaluation, no adapter.
--
-- Reading order: 'ModelSig', 'Sig', the stage types and 'Behavior', t'SettlementSpec', t'Run',
-- t'Setup' and t'Opening', then t'Ctx' with its focus and output types, 'Entries', and
-- t'RecordRules'.
module ExchangeAlgebra.Simulation.Internal
  ( -- * Model signature
    ModelSig(..)
  , NoteT
  , Sig
  , SharedUpdate
    -- * Views
  , StageView(..)
  , TurnView(..)
  , AgentView(..)
    -- * Stage callbacks and behavior
  , StageOut(..)
  , StageFn
  , Stage(..)
  , Update(..)
  , Turns(..)
  , TurnOut(..)
  , TurnFn
  , TurnStage(..)
  , mergedStage
  , Behavior(..)
  , SettlementSpec(..)
  , noSettlement
    -- * Run settings and initialization
  , Run(..)
  , RunOf(..)
  , plainRun
  , Setup(..)
  , Opening(..)
    -- * Snapshots
  , Ledgers(..)
  , When(..)
  , Snapshot(..)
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
  , TermStop(..)
    -- * The context
  , Agent(..)
  , Frame(..)
  , Ctx(..)
  , Books(..)
  , Act
  , Look
  , Initial
  , Whole
  , Entries(..)
  , entriesPosting
  , RecordRules(..)
  ) where

import Control.DeepSeq (NFData(..))
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import Data.Kind (Type)
import Data.Map.Strict (Map)
import Data.Proxy (Proxy(..))
import Data.Sequence (Seq)
import qualified Data.Sequence as Seq
import Data.Typeable (Typeable)
import Data.Void (Void)
import GHC.Generics (Generic)
import System.Random (StdGen)

import ExchangeAlgebra.Algebra.Base (BasePart, HatBaseClass)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass)
import ExchangeAlgebra.Accounting.Closing (SettleRule, retainedEarningsRule)
import ExchangeAlgebra.Journal (Journal)
import ExchangeAlgebra.Algebra.Posting ( PostSide
                                       , Posting
                                       , entry
                                       , posted )
import ExchangeAlgebra.Journal.Core (PeriodOf)

import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Ledger, Partition(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Record.Internal ( AgentRecord
                       , RuleT
                       , SubRecord
                       , Val )
import ExchangeAlgebra.Simulation.Types.Foundation

------------------------------------------------------------------
-- * Model signature
------------------------------------------------------------------

-- | Associates a model marker with its types, its initialization, its behavior, and the overrides
-- of its assembly: one hole per concept, so the library assembles
-- every model the same way (@ExchangeAlgebra.Simulation.Model.mkModel@) and drivers and tests are
-- written without knowing the model. Writing a model is writing this one instance.
--
-- Where a value lives: every value given from outside is the input ('InputT'), read by 'setup'
-- and 'checkRun' only; values 'setup' computes and the run never changes are endogenous
-- parameters, of the whole model ('ParamsT', read with @param@) and of each agent
-- ('AgentParamsT', read with @own@ and @population@); values the run changes are state, of each
-- agent ('RecordT', read with @self@, first built by 'initialState', each field changed by its rule
-- in 'records') and of the whole model ('CommonT', read with @shared@, changed by 'sharedUpdate').
-- An endogenous parameter is not a field of the state record, so no stage patch and no rule can
-- write it.
--
-- Only 'EventT', 'KeyT', 'BaseT', and 'stageOf' lack a default. The defaults: 'CBaseT' is
-- 'BaseT', 'TermT' is t'Term', 'EnvT', 'CommonT',
-- 'ParamsT', 'AgentParamsT', and 'ObsEnvT' are @()@, 'RecordT' is t'NoRecord',
-- 'InputT' is t'Setup' and 'setup' accepts it as is, 'SetupErrorT' is 'Void', 'checkRun' accepts
-- every run, 'settlement' is 'noSettlement', 'sharedUpdate' keeps the shared state, 'retention' is
-- 'KeepAll', and 'emptyEnv' and 'emptyObsEnv' return @()@ when their type is @()@.
-- 'NoteT' is the library's synonym for
-- @(KitEvent (EventT m), TermT m)@, and posting values are 'Double'.
class ModelSig m where
  -- | Model events in execution order. Derive Enum and Bounded so the bounded enumeration
  -- contains every constructor exactly once. Show must distinguish constructors and must
  -- not return Init, Carryover, or Settlement. Construction checks repeated values and all
  -- Init/Carryover names; duplicate display names, including Settlement, are checked only
  -- among active events and the terminal settlement.
  --
  -- Definition: [State of a model]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
  type EventT m :: Type
  -- | Per-agent values passed between events; reset at the start of every term.
  --
  -- Definition: [State of a model]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
  type EnvT m :: Type
  type EnvT m = ()
  -- | Initial intra-term environment, independently assigned to each agent.
  emptyEnv :: Proxy m -> EnvT m
  default emptyEnv :: (EnvT m ~ ()) => Proxy m -> EnvT m
  emptyEnv _ = ()
  -- | Accounting base type.
  type BaseT m :: Type
  -- | Contract base type; a model without contracts leaves the
  -- second ledger on the accounting base.
  type CBaseT m :: Type
  type CBaseT m = BaseT m
  -- | Absolute term axis.
  type TermT m :: Type
  type TermT m = Term
  -- | Deterministically ordered agent identifier; a sum type when a model has
  -- several kinds of agent. It names the agent (and the accounts addressed to it) and fixes the
  -- commit order; values 'setup' resolves for an agent belong in 'AgentParamsT', not in the key.
  --
  -- Definition: [State of a model]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
  type KeyT m :: Type
  -- | State of the whole model: read by every agent, changed only at the term
  -- boundary ('sharedUpdate'). A whole-model value the run never changes belongs in 'ParamsT'.
  --
  -- Definition: [State of a model]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
  type CommonT m :: Type
  type CommonT m = ()
  -- | Endogenous parameters of the whole model: computed by 'setup', fixed for
  -- the run.
  type ParamsT m :: Type
  type ParamsT m = ()
  -- | Endogenous parameters of one agent: computed by 'setup', fixed for the run, and
  -- read with @own@ (the agent in focus) and @population@ (every agent). No stage patch can name
  -- them: they are not fields of 'RecordT'.
  type AgentParamsT m :: Type
  type AgentParamsT m = ()
  -- | Higher-kinded state of one agent: values that change during the
  -- run, each field with its rule ('records').
  --
  -- Definition: [State of a model]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
  type RecordT m :: Type -> Type
  type RecordT m = NoRecord
  -- | Model projection of derived environments for observations.
  type ObsEnvT m :: Type
  type ObsEnvT m = ()
  -- | Empty observation environment at the start of each term.
  emptyObsEnv :: Proxy m -> ObsEnvT m
  default emptyObsEnv :: (ObsEnvT m ~ ()) => Proxy m -> ObsEnvT m
  emptyObsEnv _ = ()
  -- | Initialization parameters: every value given from outside (numbers, policy functions,
  -- initial values), checked and turned into the model's values by 'setup'. Besides 'setup',
  -- only 'checkRun' reads them, once before the first term; no stage, rule, derivation, or
  -- observation sees them. A model without an input boundary takes its t'Setup' as is.
  type InputT m :: Type
  type InputT m = Setup m
  -- | Why 'setup' or 'checkRun' rejected an input; 'Void' when nothing is rejected.
  type SetupErrorT m :: Type
  type SetupErrorT m = Void
  -- | An external run setting alongside the library's t'Run': a source of draws, such as a
  -- recorded table, that the model reads in place of some or all of its own draws. Economic
  -- rules stay in 'InputT'. A run without a given source carries 'Nothing' ('plainRun'). The type
  -- does not keep functions or thresholds out. Review this declaration and the stages
  -- that read it. Read with @ExchangeAlgebra.Simulation.Context.runSetting@ in every context;
  -- forced once when a run starts. Default @()@.
  type RunSettingT m :: Type
  type RunSettingT m = ()

  -- | The model's initialization and its single input boundary, independent of the run: checks
  -- the input with the library's smart constructors and the model's own conditions, and returns the
  -- endogenous parameters, the shared state before the first term, and the opening entries as
  -- one t'Setup'. @ExchangeAlgebra.Simulation.Model.mkModel@ runs it on every model value, so no
  -- stage checks its input again. Failure: an input rejection, returned as 'Left' and reported by
  -- the standard runs as @SetupRejected@. Default: the input is the setup, accepted as is.
  setup :: InputT m -> Either (SetupErrorT m) (Setup m)
  default setup :: (InputT m ~ Setup m) => InputT m -> Either (SetupErrorT m) (Setup m)
  setup = Right

  -- | The model's checks of its input against a run: what 'setup' cannot check because it does
  -- not know the run (a demand addition dated outside the run's terms, for instance).
  -- @ExchangeAlgebra.Simulation.Model.mkModel@ keeps this check with the model value (the input
  -- itself is not kept), and every run of the model applies it once before the first term, after
  -- the library's run checks. Failure is @RunRejected@. The marker appears only under type
  -- families, so the method takes a t'Proxy'. Default: accepts every run.
  checkRun :: Proxy m -> InputT m -> Run (TermT m) -> Either (SetupErrorT m) ()
  checkRun _ _ _ = Right ()

  -- | 'checkRun' against the whole run setting: the library's t'Run' and the given source of draws
  -- ('RunSettingT'), for a check that reads both (a recorded table that only fits some inputs).
  -- @ExchangeAlgebra.Simulation.Model.mkModel@ keeps this check, not 'checkRun', with the model
  -- value; every run applies it once before the first term, and a failure is @RunRejected@. Define
  -- one of the two: a model whose check reads only the t'Run' defines 'checkRun'. Default:
  -- 'checkRun' on 'runBase'.
  checkRunWith :: Proxy m -> InputT m -> RunOf m -> Either (SetupErrorT m) ()
  checkRunWith marker input = checkRun marker input . runBase

  -- | The stage of each event, given the endogenous parameters of the model. The events are the
  -- model's enumeration, and their order is the order they run in within a term. The stage of an
  -- event is one action focused on one agent with its record
  -- (@ExchangeAlgebra.Simulation.Context.Act@) that every agent runs against the same frozen view
  -- (@ExchangeAlgebra.Simulation.Context.stage@), optionally followed by a derivation after the
  -- commit (@ExchangeAlgebra.Simulation.Context.stageThen@); an event the parameters make idle is
  -- 'Off'. An event has one stage: work that belongs to one event is written as one action, not as
  -- two stages.
  --
  -- > stageOf _ Sell    = stage sales        -- every agent runs sales on the view before Sell
  -- > stageOf _ Produce = stage production   -- then every agent runs production
  --
  -- @ExchangeAlgebra.Simulation.Model.mkModel@ applies it to the setup's parameters once, so one
  -- model value has one stage per event, and the construction checks see the events as this run has
  -- them.
  --
  -- There is no default: an instance that leaves it out stops at compile time
  -- (@-Wmissing-methods@ under @-Werror@).
  stageOf :: ParamsT m -> EventT m -> Behavior m

  -- | The state of one agent before the first term, run once per agent in key order after the
  -- opening entries. It reads the agent's key (@me@), the endogenous
  -- parameters of the model (@param@) and of the agent (@own@), the first
  -- term (@now@), the generator of the agent's coordinate (@generator@), and the view after the
  -- opening entries; not the input, and not a state (@self@ does not type-check in 'Initial').
  -- Failure: 'ExchangeAlgebra.Simulation.Context.failWith' or
  -- 'ExchangeAlgebra.Simulation.Context.checked', located by the evaluator at the agent and the
  -- first term.
  --
  -- The default is @pure NoRecord@ under @RecordT m ~ NoRecord@, so a model with state that
  -- leaves it out stops at compile time.
  initialState :: Initial m (RecordT m Val)
  default initialState :: (RecordT m ~ NoRecord) => Initial m (RecordT m Val)
  initialState = pure NoRecord

  -- | The rule of every field of the agent state. The default supplies the rules of t'NoRecord'
  -- under @RecordT m ~ NoRecord@.
  records :: RecordRules m
  default records :: (RecordT m ~ NoRecord) => RecordRules m
  records = RecordRules NoRecord

  -- | Terminal settlement, run exactly once after the last event of every term. Its selection
  -- reads the endogenous parameters of the model and the agent key, not the input. Default:
  -- 'noSettlement'. The core cannot default to a template's settlement, since it does not import
  -- templates.
  --
  -- Definition: [Periods]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
  settlement :: SettlementSpec m
  settlement = noSettlement

  -- | End-of-term update of the shared state, after the term-end record derivations and before
  -- the record updates and the carryover (the order of @ExchangeAlgebra.Simulation.Eval.endTerm@).
  -- The marker occurs only under type families, so the method takes a t'Proxy'. Default: the shared
  -- state unchanged.
  --
  -- Definition: [Periods]
  -- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
  sharedUpdate :: Proxy m -> SharedUpdate m
  sharedUpdate _ _ _ _ _ _ common = Right common

  -- | How much ledger history a run keeps, before @ExchangeAlgebra.Simulation.Model.withRetention@
  -- changes it on the model value. Retention is a choice of how to run: as long as the retained
  -- window covers every reading, readouts and observed rows do not depend on it. Default:
  -- 'KeepAll'.
  retention :: Proxy m -> LedgerPolicy
  retention _ = KeepAll

-- | Every journal note identifies a 'KitEvent' and an absolute term.
type NoteT m = (KitEvent (EventT m), TermT m)

-- | End-of-term update of the shared state: the endogenous parameters of
-- the model, the term that ends, the accounting readouts after settlement and before carryover,
-- every agent's state after the term-end derivations, and the shared state of the term that ends.
-- The generator is owned by the evaluator: run seed, the ending run-relative term index,
-- @slotIndex (scheduleLength input) SlotCommon@, and @AgentIx 0@. It is read after the term-end
-- derivations, before record boundary updates. The last argument is the ending shared state.
-- The callback returns a checked 'EvalError' for a failed update; the default preserves state.
-- It is not a context and does not receive the run setting (of type t'RunOf'):
-- besides the generator, neither the term range nor a given source of draws is visible to it.
type SharedUpdate m = ParamsT m
                   -> TermT m
                   -> Readers (NoteT m) (BaseT m)
                   -> Map (KeyT m) (RecordT m Val)
                   -> StdGen
                   -> CommonT m
                   -> Either EvalError (CommonT m)

-- | Constraint bundle required to evaluate every associated model type deterministically.
type Sig m =
  ( ModelSig m
  , TermNote (NoteT m), PeriodOf (NoteT m) ~ TermT m
  , TimeAxis (TermT m), Binary (TermT m), NFData (TermT m), Show (TermT m)
  , Partition (BaseT m), Partition (CBaseT m), ExBaseClass (BaseT m)
  , Show (BasePart (BaseT m)), Show (BasePart (CBaseT m))
  , NFData (NoteT m), NFData (BasePart (BaseT m)), NFData (BasePart (CBaseT m))
  , NFData (PartKey (BaseT m)), NFData (PartKey (CBaseT m))
  , NFData (Group (BaseT m)), NFData (Group (CBaseT m))
  , EventOf (NoteT m) ~ KitEvent (EventT m)
  , Ord (EventT m), Show (EventT m), Enum (EventT m), Bounded (EventT m)
  , Hashable (EventT m), Binary (EventT m), NFData (EventT m), Typeable (EventT m)
  , NFData (EnvT m)
  , Ord (KeyT m), Show (KeyT m), NFData (KeyT m)
  , NFData (CommonT m), NFData (ObsEnvT m), NFData (RunSettingT m)
  , AgentRecord (AgentView m) (TermT m) (RecordT m) )

------------------------------------------------------------------
-- * Views
------------------------------------------------------------------

-- | What a stage, a pipeline derivation, and a record rule see at one boundary:
-- the index readouts of the accounting and contract ledgers, the shared state, and the
-- parameters. It holds no journal and no ledger, so a callback cannot read either; observations
-- receive the ledgers in a separate argument.
data StageView m = StageView
  { -- | Index readouts of the accounting ledger at this boundary.
    viewLedger    :: !(Readers (NoteT m) (BaseT m))
  , -- | Index readouts of the contract ledger at this boundary.
    viewContracts :: !(Readers (NoteT m) (CBaseT m))
  , viewCommon    :: !(CommonT m)                         -- ^ Shared state at this boundary.
  , viewAgents    :: !(Map (KeyT m) (AgentParamsT m))     -- ^ The model population.
  , viewParams    :: !(ParamsT m)                         -- ^ Immutable run parameters.
  , viewTurn      :: !(Maybe (TurnView m))                -- ^ Turn readouts, otherwise 'Nothing'.
  , viewRun       :: !(RunOf m)                           -- ^ The run setting, fixed for the run.
  }

-- | What one turn of a stage in turn sees beyond the view of the stage's entrance: the index
-- readouts of both ledgers with the postings of the earlier turns of the same stage. The entrance
-- readouts of t'StageView' are unchanged, so an action that reads only them gets the values a
-- simultaneous stage would give it. The turn's position is not here: the evaluator passes it to the
-- callback beside the generator ('TurnFn').
data TurnView m = TurnView
  { -- | Accounting readouts including the earlier turns of this stage.
    turnLedger    :: !(Readers (NoteT m) (BaseT m))
  , -- | Contract readouts including the earlier turns of this stage.
    turnContracts :: !(Readers (NoteT m) (CBaseT m))
  }

-- | What a record rule and an initial record see at a term boundary: the stage view of that
-- boundary and the key of the agent the rule runs for. The key is the difference from
-- t'StageView': with it, a rule reads its agent through @ExchangeAlgebra.Simulation.Context.me@
-- instead of copying key data into the record. Built only by the evaluator; the view is frozen at
-- the boundary the rule runs at (the reading times are listed in
-- @ExchangeAlgebra.Simulation.Context@). The index is the one the evaluator derives the callback's
-- generator from, so the two agree by construction.
data AgentView m = AgentView
  { agentView  :: !(StageView m)    -- ^ Frozen view of the boundary.
  , agentKey   :: !(KeyT m)         -- ^ The agent the rule or initial record is for.
  , agentOwn   :: !(AgentParamsT m) -- ^ Immutable parameters of this agent.
  , agentIndex :: !AgentIx          -- ^ Last component of the generator's coordinate.
  }

------------------------------------------------------------------
-- * Stage callbacks and behavior
------------------------------------------------------------------

-- | Checked, unannotated entries and the only record fields this stage may write.
data StageOut m w = StageOut
  { soLedger    :: !(Posting Double (BaseT m))
  , soContracts :: !(Posting Double (CBaseT m))
  , soWrites    :: !w }

-- | Forces both posting spines and every proposed field before selecting failures.
instance NFData w => NFData (StageOut m w) where
  rnf (StageOut ledger contracts writes) = rnf ledger `seq` rnf contracts `seq` rnf writes

-- | Combines two posting-only outputs without adding notes.
instance Sig m => Semigroup (StageOut m ()) where
  StageOut a b () <> StageOut c d () = StageOut (a <> c) (b <> d) ()

-- | Empty output for stages that do not write record fields.
instance Sig m => Monoid (StageOut m ()) where
  mempty = StageOut mempty mempty ()

-- | Pure callback over a frozen view and its own typed derivation environment. The index is the
-- last component of the coordinate the generator is derived from: the agent's zero-based position
-- in ascending key order.
type StageFn m e w = StageView m
                  -> e
                  -> TermT m
                  -> AgentIx
                  -> StdGen
                  -> KeyT m
                  -> AgentParamsT m
                  -> RecordT m Val
                  -> Either EvalError (StageOut m w)

-- | A stage declares the exact partial-record type it can produce; the evaluator adds its event.
data Stage m e where
  Stage :: (Generic w, SubRecord w (RecordT m Val), NFData w)
        => { stRun :: StageFn m e w }
        -> Stage m e
  -- | A stage whose agents share one value of the stage's entrance: the evaluator evaluates the
  -- first function once, on the frozen view every agent of the stage reads and without an agent
  -- coordinate or a generator, and gives the value to the callback of every agent. The value is
  -- not stored; the next stage does not see it.
  StageWith :: (Generic w, SubRecord w (RecordT m Val), NFData w, NFData x)
            => (StageView m -> TermT m -> Either EvalError x)
            -> (x -> StageFn m e w)
            -> Stage m e

-- | Post-commit update of a per-agent environment.
-- All agents must succeed before upObs is folded in ascending agent-key order. Both the next
-- event and the current stage observation see the updated values. Randomness uses SlotAfter.
-- These structural order and reset laws apply to every Sig model with exact comparison,
-- without numeric tolerance; the model callbacks retain their own numeric laws and domains.
data Update m = Update
  { -- | Updates one agent after the stage commits; failure aborts the entire update. The index
    -- is the last component of the generator's coordinate, as in 'StageFn'.
    upRun :: StageView m
          -> EnvT m
          -> TermT m
          -> AgentIx
          -> StdGen
          -> KeyT m
          -> AgentParamsT m
          -> RecordT m Val
          -> Either EvalError (EnvT m)
  , -- | Projects each agent's whole successful environment, not a delta, into the current
    -- stage's observation values. Multiple updates may project the same retained value again.
    upObs :: EnvT m -> ObsEnvT m -> ObsEnvT m }

-- | The order of a stage in turn, declared by the model: from the view of the stage's entrance, the
-- term, and the generator of the order's coordinate, the agents that act, one turn each, first to
-- last. An agent may occur several times or not at all; the library supplies no default order.
newtype Turns m = Turns (StageView m -> TermT m -> StdGen -> Either EvalError [KeyT m])

-- | Output of one turn of a stage in turn: the postings in call order and the record fields the
-- turn writes. The evaluator commits every posting on its own, in this order, so a balance receives
-- the amounts in the order the action posted them; a simultaneous stage combines an agent's
-- postings into one (of type t'StageOut'), which fixes no such order.
data TurnOut m w = TurnOut
  { toLedger    :: ![Posting Double (BaseT m)]  -- ^ Accounting postings, first call first.
  , toContracts :: ![Posting Double (CBaseT m)] -- ^ Contract postings, first call first.
  , toWrites    :: !w                           -- ^ The record fields this turn writes.
  }

-- | The callback of one turn: the arguments of 'StageFn', with the postings kept apart. The
-- index is again the last component of the generator's coordinate, here the zero-based position
-- of the turn in the stage's order.
type TurnFn m e w = StageView m
                 -> e
                 -> TermT m
                 -> AgentIx
                 -> StdGen
                 -> KeyT m
                 -> AgentParamsT m
                 -> RecordT m Val
                 -> Either EvalError (TurnOut m w)

-- | A stage in turn declares the partial-record type it can produce, as t'Stage' does.
data TurnStage m e where
  TurnStage :: (Generic w, SubRecord w (RecordT m Val), NFData w)
            => { tsRun :: TurnFn m e w }
            -> TurnStage m e

-- | The simultaneous stage with the same callback, its postings combined: what the construction
-- checks of a stage read (the record type and the validation of the callback).
mergedStage :: forall m e. Sig m => TurnStage m e -> Stage m e
mergedStage (TurnStage (run :: TurnFn m e w)) = Stage combined
  where
    combined :: StageFn m e w
    combined view environment term index gen key parameters record =
      merged <$> run view
                     environment
                     term
                     index
                     gen
                     key
                     parameters
                     record

    merged :: TurnOut m w -> StageOut m w
    merged output = StageOut { soLedger    = mconcat (toLedger output)
                             , soContracts = mconcat (toContracts output)
                             , soWrites    = toWrites output }

-- | Assigns behavior to a model event without storing a second copy of its identity.
data Behavior m
  = Off                                            -- ^ Takes no stage number.
  | Perform (Stage m (EnvT m))                     -- ^ Commits and observes.
  | PerformThen (Stage m (EnvT m)) (Update m)      -- ^ Updates before observing.
  | PerformInTurn (Turns m) (TurnStage m (EnvT m)) -- ^ Commits every posting of every turn.

-- | Numeric-free settlement rule and component-local account selection.
data SettlementSpec m = SettlementSpec
  { ssRule :: SettleRule
  , ssSelect :: ParamsT m -> KeyT m -> AgentParamsT m -> [(PartKey (BaseT m), [BaseT m])] }

-- | Selects no base: the terminal stage still runs once and keeps its stage number, and posts
-- nothing. The default of 'settlement'. Its rule is the one the evaluator applies to an empty
-- selection (it reads no flow).
noSettlement :: SettlementSpec m
noSettlement = SettlementSpec
  { ssRule    = retainedEarningsRule
  , ssSelect  = \_ _ _ -> [] }

------------------------------------------------------------------
-- * Run settings and initialization
------------------------------------------------------------------

-- | Execution settings that are not part of the model: the inclusive term range and the root seed
-- for coordinate-derived generators. The same
-- t'ExchangeAlgebra.Simulation.Eval.Spec' may be run under many t'Run' values; each between-term
-- boundary carries the t'Run' it belongs to.
--
-- Definition: [State of a model]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
data Run t = Run
  { runTerms :: !(t, t) -- ^ Inclusive first and last absolute terms.
  , runSeed  :: !Int    -- ^ Root seed for coordinate-derived random generators.
  }
  deriving stock (Eq, Show, Generic)

-- | The whole run setting: the library's t'Run' (term range and root seed) and the external
-- source of draws, if any ('RunSettingT'). The same model value runs under many run settings.
-- Each between-term boundary carries its setting, so a run cut into
-- steps reads the same setting as the run in one piece. Every context reads it
-- (@ExchangeAlgebra.Simulation.Context.thisRun@, @ExchangeAlgebra.Simulation.Context.runSetting@),
-- and the model's 'checkRunWith' checks it against the input before the first term.
data RunOf m = RunOf
  { runBase  :: !(Run (TermT m))          -- ^ Term range and root seed.
  , runGiven :: !(Maybe (RunSettingT m))  -- ^ The given source of draws; 'Nothing' if none.
  }

-- | A run setting without a given source of draws: what every entrance that takes a plain t'Run'
-- passes, for every model.
plainRun :: Run (TermT m) -> RunOf m
plainRun run = RunOf { runBase = run, runGiven = Nothing }

-- | The immutable model parameters and population, initial shared state, and opening entries.
-- The model's input boundary owns these values. Each opening is evaluated once at run start,
-- before agent initialization; each pair is committed separately in supplied order.
--
-- Definition: [State of a model]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
data Setup m = Setup
  { setupParams    :: ParamsT m                         -- ^ Whole-model parameters.
  , setupAgents    :: Map (KeyT m) (AgentParamsT m)      -- ^ Agent parameters, in key order.
  , setupShared    :: CommonT m                         -- ^ Initial shared state.
  , setupAccounts  :: Opening m (BaseT m)               -- ^ Opening accounting entries.
  , setupContracts :: Opening m (CBaseT m)              -- ^ Opening contract entries.
  }

-- | Opening postings of one ledger, computed at the whole-model boundary before the first term
-- (the type of @setupAccounts@ and @setupContracts@). Abstract in the public modules:
-- @ExchangeAlgebra.Simulation.Context.openWith@ and @ExchangeAlgebra.Simulation.Context.atStart@
-- build it. It runs in the evaluator after run validation and before initial-state construction.
-- Each pair is one posting under its note, in order.
newtype Opening m b = Opening (Whole m [(NoteT m, Entries b)])

------------------------------------------------------------------
-- * Snapshots
------------------------------------------------------------------

-- | The accounting and contract ledgers at one point of a term. The evaluator alone holds them:
-- a stage, derivation, or record rule reads them only through the index readouts of a
-- t'StageView', and an observation receives them next to its view (for record-keeping reads such
-- as entry counts).
data Ledgers m = Ledgers
  { accountLedger  :: !(Ledger (NoteT m) (BaseT m))   -- ^ Accounting ledger.
  , contractLedger :: !(Ledger (NoteT m) (CBaseT m))  -- ^ Contract-cohort ledger.
  }

-- | Where a snapshot is taken, addressed by event instead of by stage number.
-- 'After' of an event that is 'Off' in the model value never occurs.
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
data When e
  = After e      -- ^ After the event's commit (and its derivation, for a derived stage).
  | TermEnd      -- ^ After settlement, before the term-end updates.
  | NextBoundary -- ^ After the term-end updates and the carryover, before the next term.
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary)

-- | What an observation reads at one point of a run: the point, the term, the frozen readouts of
-- both ledgers and their journals, every agent's state and endogenous parameters, the shared
-- state, and the observed environment values. Built by the evaluator only (the public modules do
-- not export the constructor); read with the accessors below. An observer names points by event
-- rather than by stage number. The journals are for observation only:
-- no stage sees them.
data Snapshot m = Snapshot
  { snapshotWhen     :: !(When (EventT m))                 -- ^ Observation point.
  , snapshotTerm     :: !(TermT m)                         -- ^ Next term at 'NextBoundary'.
  , snapshotView     :: !(StageView m)                     -- ^ Readouts and shared state.
  , snapshotLedgers  :: !(Ledgers m)                       -- ^ Both ledgers, for journals.
  , snapshotRecords  :: !(Map (KeyT m) (RecordT m Val))    -- ^ Every agent's state.
  , snapshotAgents   :: !(Map (KeyT m) (AgentParamsT m))   -- ^ Every agent's parameters.
  , snapshotObserved :: !(ObsEnvT m)                       -- ^ Observed environment values.
  }

-- | Position of the snapshot.
snapWhen :: Snapshot m -> When (EventT m)
snapWhen = snapshotWhen

-- | Term of the snapshot; the next term at 'NextBoundary' (drivers that print the completed term
-- subtract one, as they do today).
snapTerm :: Snapshot m -> TermT m
snapTerm = snapshotTerm

-- | Accounting readouts at the snapshot, with the three statements of
-- @ExchangeAlgebra.Simulation.Context.accounts@.
snapAccounts :: Snapshot m -> Readers (NoteT m) (BaseT m)
snapAccounts = viewLedger . snapshotView

-- | Contract readouts at the snapshot.
snapContracts :: Snapshot m -> Readers (NoteT m) (CBaseT m)
snapContracts = viewContracts . snapshotView

-- | Every agent's state at the snapshot, in key order.
snapRecords :: Snapshot m -> Map (KeyT m) (RecordT m Val)
snapRecords = snapshotRecords

-- | Every agent and its endogenous parameters (the model's setup), for readings that need them
-- (a producer's own good).
snapAgents :: Snapshot m -> Map (KeyT m) (AgentParamsT m)
snapAgents = snapshotAgents

-- | Shared state at the snapshot.
snapShared :: Snapshot m -> CommonT m
snapShared = viewCommon . snapshotView

-- | Observed environment values at the snapshot.
snapObserved :: Snapshot m -> ObsEnvT m
snapObserved = snapshotObserved

-- | Journal of the accounting ledger at the snapshot: every entry the retention policy keeps,
-- materialized by "ExchangeAlgebra.Simulation.Ledger.Indexed". For observation only.
snapJournal :: Sig m => Snapshot m -> Journal (NoteT m) Double (BaseT m)
snapJournal = Indexed.journal . accountLedger . snapshotLedgers

-- | Journal of the contract ledger at the snapshot, as 'snapJournal'.
snapContractJournal :: Sig m => Snapshot m -> Journal (NoteT m) Double (CBaseT m)
snapContractJournal = Indexed.journal . contractLedger . snapshotLedgers

-- | Why a checked term (@ExchangeAlgebra.Simulation.Eval.runTermChecked@) did not complete.
data TermStop x
  = TermFailed EvalError -- ^ The evaluation failed, with the error
                         -- @ExchangeAlgebra.Simulation.Eval.runTerm@ returns.
  | ObservationStopped x -- ^ An observation returned this; nothing after it was evaluated.
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * The context
------------------------------------------------------------------

-- | Focus on one agent: its key @k@, its parameters @p@, its record @r@ (@()@ while the record
-- is being built, see 'Initial'), and the last component and the generator of its coordinate.
-- The whole-model focus is @()@: its coordinate contains no agent and no generator. Built only by
-- the adapters of "ExchangeAlgebra.Simulation.Context", from the index and the generator the
-- evaluator passes together, so the two belong to the same coordinate by construction.
data Agent k p r = Agent k p r AgentIx StdGen

-- | What an action sees at one coordinate: the frozen index readouts of both ledgers, the shared
-- state, the parameters, the population, the term, the agent's environment,
-- and the focus @s@. Built only by the adapters of "ExchangeAlgebra.Simulation.Context" from what
-- the evaluator passes to its callbacks; the state it reads is owned by the evaluator (ledgers,
-- records, environments, shared state) or by the model value (parameters, population).
data Frame s m = Frame
  { frameAccounts  :: Readers (NoteT m) (BaseT m)  -- ^ Accounting readouts of the frozen view.
  , frameContracts :: Readers (NoteT m) (CBaseT m) -- ^ Contract readouts of the frozen view.
  , frameShared    :: CommonT m                    -- ^ Shared state of the term.
  , frameParams    :: ParamsT m                    -- ^ Immutable parameters.
  , frameAgents    :: Map (KeyT m) (AgentParamsT m)                 -- ^ Every agent, in key order.
  , frameTerm      :: TermT m                      -- ^ Absolute term of the coordinate.
  , frameEnv       :: EnvT m                       -- ^ The agent's environment.
  , frameFocus     :: s                            -- ^ The agent, or @()@ for the whole model.
  , frameTurn      :: Maybe (TurnView m)           -- ^ The turn of a stage in turn, if any.
  , frameRun       :: RunOf m                      -- ^ The run setting.
  }

-- | A pure computation at one coordinate with focus @s@: it reads the coordinate, accumulates an
-- output @o@ in order, and may fail with an 'EvalError'. The evaluator fills the coordinates the
-- error lacks (term, stage, and agent) and keeps the ones it carries
-- ('ExchangeAlgebra.Simulation.Context.fromEval'). The evaluator runs a simultaneous stage against
-- a frozen view, so nothing posted in that stage is visible to any agent before the commit. In a
-- stage in turn, entrance readers (@accounts@, @contracts@, @shared@) still return the entrance
-- values; only @latest@ and @latestContracts@ include earlier turns' postings. The current turn's
-- postings are not visible through any reader.
--
-- Laws (for every focus, output monoid, and model; exact equality, no numeric tolerance): the
-- 'Functor', 'Applicative', and 'Monad' laws, observed through the result, the output, and the
-- first failure. They hold exactly for the output because t'Books' keeps the postings of every
-- 'ExchangeAlgebra.Simulation.Context.post' as an ordered sequence; the association of the postings
-- themselves is fixed only when the adapter hands them to the evaluator
-- ('ExchangeAlgebra.Simulation.Context.stage'). A reader returns the same value wherever it occurs
-- in one run of an action.
newtype Ctx s o m a = Ctx (Frame s m -> Either EvalError (a, o))

-- | Maps the result; the output and the failure are unchanged.
instance Functor (Ctx s o m) where
  fmap f (Ctx run) = Ctx $ \frame -> do
    (value, output) <- run frame
    pure (f value, output)

-- | Runs left then right; the outputs are appended in that order; the first failure wins and the
-- right action is not run.
instance Monoid o => Applicative (Ctx s o m) where
  pure value = Ctx $ \_ -> Right (value, mempty)
  Ctx functions <*> Ctx arguments = Ctx $ \frame -> do
    (f, first) <- functions frame
    (value, second) <- arguments frame
    pure (f value, first <> second)

-- | Sequential composition with the output and failure order of 'Applicative'.
instance Monoid o => Monad (Ctx s o m) where
  Ctx run >>= next = Ctx $ \frame -> do
    (value, first) <- run frame
    let Ctx following = next value
    (result, second) <- following frame
    pure (result, first <> second)

-- | The checked postings of one agent in one stage, one sequence per ledger, in the order of the
-- 'ExchangeAlgebra.Simulation.Context.post' and 'ExchangeAlgebra.Simulation.Context.postContract'
-- calls that produced them. Nothing in it is committed until the evaluator commits the stage.
newtype Books m = Books (Seq (Posting Double (BaseT m)), Seq (Posting Double (CBaseT m)))

-- | Appends the sequences of both ledgers, left then right.
instance Semigroup (Books m) where
  Books (accountsBefore, contractsBefore) <> Books (accountsAfter, contractsAfter) =
    Books (accountsBefore <> accountsAfter, contractsBefore <> contractsAfter)

-- | No postings.
instance Monoid (Books m) where
  mempty = Books (Seq.empty, Seq.empty)

-- | A stage: one agent with its record, reading its coordinate and posting entries. Its result is
-- the record patch it writes (@()@ when it writes none).
type Act m = Ctx (Agent (KeyT m) (AgentParamsT m) (RecordT m Val)) (Books m) m

-- | A read-only computation of one agent with its record: an environment derivation or a record
-- rule. It cannot post: its output is @()@.
type Look m = Ctx (Agent (KeyT m) (AgentParamsT m) (RecordT m Val)) () m

-- | A read-only computation of one agent whose record does not exist yet: the initial record. It
-- reads 'ExchangeAlgebra.Simulation.Context.me', 'ExchangeAlgebra.Simulation.Context.now',
-- 'ExchangeAlgebra.Simulation.Context.param', 'ExchangeAlgebra.Simulation.Context.own',
-- 'ExchangeAlgebra.Simulation.Context.shared', 'ExchangeAlgebra.Simulation.Context.population',
-- 'ExchangeAlgebra.Simulation.Context.accounts', and
-- 'ExchangeAlgebra.Simulation.Context.generator'; 'ExchangeAlgebra.Simulation.Context.self' does
-- not type-check here.
type Initial m = Ctx (Agent (KeyT m) (AgentParamsT m) ()) () m

-- | A read-only computation at the whole-model boundary, with no agent. Opening entries use
-- this context. 'ExchangeAlgebra.Simulation.Context.me', 'ExchangeAlgebra.Simulation.Context.self',
-- 'ExchangeAlgebra.Simulation.Context.env', and 'ExchangeAlgebra.Simulation.Context.generator' do
-- not type-check here.
type Whole m = Ctx () () m

-- | Entries written with ExchangeAlgebra operators, unchecked until posted. The representation
-- (a binary tree of the concatenations as written) is private. The public API does not depend
-- on it.
-- Concatenation must not be quadratic in any nesting (left, right, balanced, or through
-- 'ExchangeAlgebra.Simulation.Context.sigma').
--
-- Laws: the 'Semigroup' and 'Monoid' laws hold as equality of posting multisets after
-- 'ExchangeAlgebra.Simulation.Context.post' (ExchangeAlgebra's @sameMultiset@), exactly and for
-- every base. 'ExchangeAlgebra.Simulation.Context.post' checks the entries in written order, and
-- the posting lists them in that order.
data Entries b
  = NoEntries                       -- ^ No entry.
  | Entry PostSide Double (BasePart b) -- ^ Side, unchecked value, and base.
  | Joined (Entries b) (Entries b)  -- ^ Left entries, then right entries.

-- | Joins in order.
instance Semigroup (Entries b) where
  (<>) = Joined

-- | No entries.
instance Monoid (Entries b) where
  mempty = NoEntries

-- | Visits entries in written order, checking values. The explicit work list
-- traverses either nesting without repeatedly appending prefixes.
entriesPosting :: forall b. HatBaseClass b => Entries b -> Either EvalError (Posting Double b)
entriesPosting entries = collect [entries] Seq.empty
  where
    -- Checked postings are kept in entry order until the final right-associated fold.
    collect :: [Entries b] -> Seq (Posting Double b) -> Either EvalError (Posting Double b)
    collect [] postings = Right (foldr (<>) mempty postings)
    collect (NoEntries : rest) postings = collect rest postings
    collect (Joined left right : rest) postings = collect (left : right : rest) postings
    collect (Entry side amount basePart : rest) postings = do
      value <- either (Left . EvalPosted . Located Nothing
                                                  Nothing
                                                  Nothing
                                                  Nothing) Right (posted amount)
      let posting = entry side value basePart
      collect rest (postings Seq.|> posting)

-- | Lifecycle rules only; the model's 'initialState' supplies the initial record separately.
newtype RecordRules m = RecordRules
  (RecordT m (RuleT (AgentView m) (TermT m) (RecordT m Val)))
