{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | The context in which a model author writes stages, environment derivations, record rules, and
-- initial records.
--
-- = Idea
--
-- t'Ctx' is a pure context for evaluator and record callbacks. An action reads its coordinate
-- through named readers ('me', 'now', 'param', 'own', 'env', 'accounts', 'generator', 'draw'),
-- fails with 'failWith' or 'checked', and posts stage entries in ExchangeAlgebra notation
-- ('post' with '(.@)', '(.+)', and 'sigma'). The evaluator attaches notes and error coordinates.
-- Checked postings and results from generic and template functions (ExchangeAlgebra's
-- 'Posting', @Either PostedError@, and @Either EvalError@) pass through 'postPosting',
-- 'postContractPosting', 'fromPosted', and 'fromEval' without rebuilding postings or
-- reclassifying failures.
--
-- The context names its focus in its type: one agent with its record ('Act', 'Look'), one agent
-- whose record does not exist yet ('Initial'), or the whole model ('Whole'). A reader that needs
-- an agent or its record does not type-check where there is none, and a read-only context
-- ('Look', 'Initial') has no output to post to.
--
-- = Layer and adapters
--
-- Generic layer, above "ExchangeAlgebra.Simulation.Eval". The functions adapt model actions for the
-- evaluator. 'stage' and 'stageThen' build a t'ExchangeAlgebra.Simulation.Eval.Behavior' from a
-- stage 'Act' (and a t'Derivation'), 'updateEach', 'recompute', and 'stageWritten' build a
-- t'ExchangeAlgebra.Simulation.Record.Rule', while the model's assembly adapts its 'Initial'
-- action. The evaluator determines the term shape, frozen views, key-order commits, generator
-- coordinates, and failure selection. The same model, input, and run give bit-for-bit identical
-- results under sequential and parallel evaluation, if the computations of the model meet the
-- condition in 'ExchangeAlgebra.Simulation.Model.withParallelAgents'.
--
-- = Reading times (which frozen view an action reads)
--
-- * A stage ('stage'): the view before the stage commits, the records as patched by the
--   earlier stages of the term, the environment as derived after the earlier stages; generator
--   slot of the stage.
-- * A derivation ('stageThen'): the view after the stage committed, the records after its
--   patches, the environment the stage read; generator slot after the stage.
-- * 'recompute' at 'ExchangeAlgebra.Simulation.Types.AtTermStart': the term-start view (current
--   flows cleared); at 'ExchangeAlgebra.Simulation.Types.AtTermEnd': the view after settlement
--   and before carryover. The record read by 'self' has the fields
--   declared before this one already recomputed at the same boundary.
-- * 'updateEach': the view after settlement and before carryover, with the shared state of the
--   term that ends (before the shared update); every field reads the same record, as it was
--   after the term-end recomputations.
-- * 'Initial': the view after the opening postings, with the initial shared state, at the run's
--   first term.
--
-- Outside a stage, 'env' reads 'ExchangeAlgebra.Simulation.Types.emptyEnv'.
--
-- = Reading order
--
-- t'Ctx' and its focus types, the readers, 'Entries' and 'post', 'stage', then the record rules
-- and opening entries.
module ExchangeAlgebra.Simulation.Context
  ( -- * The context
    Ctx
  , Agent
  , Books
  , Act
  , Look
  , Initial
  , Whole
    -- * Readers
  , me
  , self
  , own
  , now
  , param
  , env
  , shared
  , thisRun
  , runSetting
  , population
  , accounts
  , contracts
  , latest
  , latestContracts
  , balance
  , turn
  , generator
  , Label
  , draw
    -- * Failures
  , failWith
  , checked
  , fromEval
  , fromPosted
    -- * Entries in ExchangeAlgebra notation
  , Side(..)
  , Sided(..)
  , Entries
  , (.@)
  , (.+)
  , sigma
  , entriesPosting
  , post
  , postContract
  , postPosting
  , postContractPosting
    -- * Event behavior
  , Writes
  , off
  , stage
  , stageWith
  , stageThen
  , Turns
  , stageInTurn
  , shuffled
  , shuffledOf
  , turnsBy
  , turnsWith
  , shuffleWith
  , Derivation(..)
  , derive
    -- * Record rules and the initial record
  , RuleOf
  , updateEach
  , recompute
  , stageWritten
  , AllStageWritten
  , stageWrittenAll
  , RecordRules(..)
    -- * Opening entries
  , Opening
  , openWith
  , atStart
  ) where

import Data.Text (Text)
import Control.DeepSeq (NFData)
import Data.Foldable (toList)
import Data.List (sortOn)
import Data.Proxy (Proxy(..))
import qualified Data.Sequence as Seq
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Word (Word64)
import GHC.Generics (Generic(..))
import System.Random (StdGen, randoms)

import ExchangeAlgebra.Algebra.Base (BaseClass, BasePart, HatBase)
import ExchangeAlgebra.Algebra.Posting ( Posting
                                       , PostedError
                                       , PostSide(..) )

import ExchangeAlgebra.Simulation.Internal ( Act
                         , Agent(..)
                         , Books(..)
                         , Ctx(..)
                         , Entries(..)
                         , entriesPosting
                         , Frame(..)
                         , Initial
                         , Look
                         , Opening(..)
                         , RecordRules(..)
                         , Run
                         , RunOf(..)
                         , StageFn
                         , Turns(..)
                         , TurnOut(..)
                         , TurnStage(..)
                         , TurnView(..)
                         , Whole )
import ExchangeAlgebra.Simulation.Eval.Internal ( Behavior(..)
                     , Sig
                     , Stage(..)
                     , StageOut(..)
                     , Update(..)
                     , liftNumeric
                     , liftPosted )
import ExchangeAlgebra.Simulation.Random (Label, labelledGenerator)
import ExchangeAlgebra.Simulation.Record.Internal ( GStageWritten(..)
                       , Keep
                       , Rule(..)
                       , RuleT
                       , SubRecord
                       , TermField(..)
                       , Val )
import ExchangeAlgebra.Simulation.Types ( AgentIx(..)
                      , AgentView(..)
                      , At
                      , EvalError
                      , KitEvent(Init)
                      , ModelSig(..)
                      , NoteT
                      , NumericFailure
                      , Readers(..)
                      , Signed(..)
                      , StageView(..)
                      , invariant )

------------------------------------------------------------------
-- * The context
------------------------------------------------------------------

-- The context t'Ctx', its focus 'Agent', its output 'Books', and the aliases 'Act', 'Look',
-- 'Initial', and 'Whole' are declared in "ExchangeAlgebra.Simulation.Internal", because the model
-- signature names 'Initial'. This module exports them abstract and is the only one that builds
-- their values.

------------------------------------------------------------------
-- * Readers
------------------------------------------------------------------

-- Every reader, and every lift of a successful value ('checked', 'fromEval', 'fromPosted'), returns
-- its value with the empty output, so it requires 'Monoid' of the output (@Books m@ in 'Act', @()@
-- elsewhere). 'failWith' never succeeds and needs none.

-- | The key of the agent being evaluated.
me :: Monoid o => Ctx (Agent (KeyT m) p r) o m (KeyT m)
me = readFrame $ \frame -> case frameFocus frame of
  Agent key _ _ _ _ -> key

-- | The agent's record as of the frozen view (see the reading times in the module header).
self :: Monoid o => Ctx (Agent (KeyT m) p (RecordT m Val)) o m (RecordT m Val)
self = readFrame $ \frame -> case frameFocus frame of
  Agent _ _ record _ _ -> record

-- | Reads one endogenous parameter of the agent in focus, as 'param' reads one of the whole
-- model. A projection of the focus, which the evaluator builds from the agent's parameters
-- (the type t'ExchangeAlgebra.Simulation.Types.AgentParamsT'), so no lookup can fail and no 'Ord'
-- of the key is needed.
--
own :: Monoid o
    => (AgentParamsT m -> a)
    -> Ctx (Agent (KeyT m) (AgentParamsT m) r) o m a
own select = readFrame $ \frame -> case frameFocus frame of
  Agent _ parameters _ _ _ -> select parameters

-- | The absolute term being evaluated (the run's first term in an 'Initial' action).
now :: Monoid o => Ctx s o m (TermT m)
now = readFrame frameTerm

-- | Reads one parameter.
param :: Monoid o => (ParamsT m -> a) -> Ctx s o m a
param select = readFrame (select . frameParams)

-- | Reads the agent's intra-term environment; 'ExchangeAlgebra.Simulation.Types.emptyEnv' outside a
-- stage and its derivation.
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
env :: Monoid o => Ctx (Agent (KeyT m) p r) o m (EnvT m)
env = readFrame frameEnv

-- | Reads the shared state of this term (before the term-end shared update).
shared :: Monoid o => Ctx s o m (CommonT m)
shared = readFrame frameShared

-- | The library's part of the run setting: the term range and the root seed
-- ('ExchangeAlgebra.Simulation.Eval.Run'). The same value in every context of one run (initial
-- state, opening entries, term start, stage, turn order, term end), and in every step of a run cut
-- into steps. A model whose own sequence of draws starts from the run's seed reads
-- 'ExchangeAlgebra.Simulation.Eval.runSeed' here; a model that acts differently in its last term
-- reads the last term of 'ExchangeAlgebra.Simulation.Eval.runTerms'. Two callbacks are not contexts
-- and do not read the run setting: the term-end shared update (the type
-- t'ExchangeAlgebra.Simulation.Eval.SharedUpdate', a plain function) and an observation (it reads a
-- t'ExchangeAlgebra.Simulation.Model.Snapshot').
thisRun :: Monoid o => Ctx s o m (Run (TermT m))
thisRun = readFrame (runBase . frameRun)

-- | The source of draws given from outside the model (the type
-- t'ExchangeAlgebra.Simulation.Types.RunSettingT'), or 'Nothing' when the run is given none. The
-- same value in every context of one run, as 'thisRun'. A stage reads from it only the rows its own
-- coordinate (term, stage, agent, or the model's coordinate in the source) selects, so the draws a
-- stage reads do not depend on the order of evaluation or on the parallel setting.
runSetting :: Monoid o => Ctx s o m (Maybe (RunSettingT m))
runSetting = readFrame (runGiven . frameRun)

-- | Every agent of the model, in key order.
population :: Monoid o => Ctx s o m (Map (KeyT m) (AgentParamsT m))
population = readFrame frameAgents

-- | Frozen index readouts of the accounting ledger. Three statements, kept apart:
--
-- * Meaning: 'ExchangeAlgebra.Simulation.Types.readNet' of a base @k@ is the ExchangeAlgebra net
--   @norm (proj [Not:<k] j) - norm (proj [Hat:<k] j)@ of the frozen journal @j@;
--   'ExchangeAlgebra.Simulation.Types.readQuery' of a component and a query lists the same net for
--   every base of the component that matches the query's base, with one-way wildcards. The query's
--   hat is ignored.
-- * Numeric contract: within E1 of the exact readout of the journal (IX-2), and within E1 + E2
--   after a carryover (IX-8b), as "ExchangeAlgebra.Simulation.Ledger.Indexed" states.
-- * Summation order: the index adds each posting's entries sequentially in 'Double', in posting
--   order and, within one posting, in 'ExchangeAlgebra.Algebra.foldEntries' order. The adapters
--   pass the readouts the evaluator built, unchanged. Which posting a stage hands over is fixed
--   by 'post' and 'stage' deterministically.
--
-- Definition: [State of a model]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
accounts :: Monoid o => Ctx s o m (Readers (NoteT m) (BaseT m))
accounts = readFrame frameAccounts

-- | Frozen index readouts of the contract ledger, with the same three statements as 'accounts'.
--
-- Definition: [State of a model]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
contracts :: Monoid o => Ctx s o m (Readers (NoteT m) (CBaseT m))
contracts = readFrame frameContracts

-- | Index readouts of the accounting ledger including the postings of the earlier turns of the same
-- stage in turn. Outside a stage in turn it is 'accounts': no agent's posting of a simultaneous
-- stage is visible before the commit. The three statements of 'accounts' hold with the journal as
-- the earlier turns left it; the entries of the turn being evaluated are not included.
--
-- Definition: [Stages in turn]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#stages-in-turn)
latest :: Monoid o => Ctx s o m (Readers (NoteT m) (BaseT m))
latest = readFrame $ \frame -> maybe (frameAccounts frame) turnLedger (frameTurn frame)

-- | Index readouts of the contract ledger including the earlier turns, as 'latest'.
--
-- Definition: [Stages in turn]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#stages-in-turn)
latestContracts :: Monoid o => Ctx s o m (Readers (NoteT m) (CBaseT m))
latestContracts = readFrame $ \frame -> maybe (frameContracts frame) turnContracts (frameTurn frame)

-- | The net balance of one base in a frozen readout: 'ExchangeAlgebra.Simulation.Types.readNet' as
-- a 'Double'. Positive when the base's own side ('Not') exceeds its opposite side ('Hat'); zero for
-- a base with no entry. For any base: a money account and a quantity read the same way.
--
-- Law (exact): @balance book key == getSigned (readNet book key)@.
--
-- Definition: [State of a model]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#state-of-a-model)
balance :: Readers n b -> BasePart b -> Double
balance book key = getSigned (readNet book key)

-- | The last component of the generator's coordinate: in a
-- stage in turn, the zero-based position of the turn being evaluated in the stage's order; in
-- every other callback of an agent, the agent's zero-based position in ascending key order. Under
-- the ascending key order the two kinds of stage therefore give an agent the same value and the
-- same generator. The value is the index the evaluator derived 'generator' from, which
-- it passes to the callback with the generator; nothing is looked up in the population, so the
-- reader cannot fail and cannot disagree with the generator.
turn :: Monoid o => Ctx (Agent (KeyT m) p r) o m Int
turn = readFrame $ \frame -> case frameFocus frame of
  Agent _ _ _ (AgentIx position) _ -> position

-- | The generator of this coordinate, exactly the one the evaluator derives for the callback the
-- action runs in (@deriveGenKit seed term slot agent@). Calling it or not changes no other
-- stream.
generator :: Monoid o => Ctx (Agent (KeyT m) p r) o m StdGen
generator = readFrame $ \frame -> case frameFocus frame of
  Agent _ _ _ _ gen -> gen

-- | A named draw: applies the function to the generator derived from this coordinate and the
-- label ('ExchangeAlgebra.Simulation.Random.labelledGenerator' of the coordinate's generator), and
-- returns its result. The same label gives the same generator again, wherever the call occurs in
-- the action; a label that needs several values draws them in turn from the generator the function
-- receives. The derivation is deterministic; that different labels give different keys is checked
-- on finite test sets only, and that their streams are independent is an assumption on the
-- derivation. Calling it or not, and the order of calls, change no other stream: it does not
-- advance the coordinate's generator ('generator'). Only an agent focus has a coordinate: the
-- stages ('Act'), the derivations and record rules ('Look'), and the initial state ('Initial').
--
-- Definition: [Simultaneous stages]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#simultaneous-stages)
draw :: Monoid o => Label -> (StdGen -> a) -> Ctx (Agent (KeyT m) p r) o m a
draw label use = readFrame $ \frame -> case frameFocus frame of
  Agent _ _ _ _ gen -> use (labelledGenerator gen label)

-- | Reads a frozen coordinate without producing output.
readFrame :: Monoid o => (Frame s m -> a) -> Ctx s o m a
readFrame select = Ctx $ \frame -> Right (select frame, mempty)

------------------------------------------------------------------
-- * Failures
------------------------------------------------------------------

-- | Fails with an invariant message ('ExchangeAlgebra.Simulation.Types.EvalInvariant'); the
-- evaluator adds term, stage, and agent.
failWith :: Text -> Ctx s o m a
failWith message = Ctx $ \_ -> invariant message

-- | Turns a numeric failure of the model's own computation into a failure of the action
-- ('ExchangeAlgebra.Simulation.Types.EvalNumeric', located by
-- 'ExchangeAlgebra.Simulation.Types.numericLocation'); a success returns its value.
checked :: (Monoid o, NumericFailure e) => Either e a -> Ctx s o m a
checked = fromEval . liftNumeric

-- | Lifts an @Either EvalError@ from a callback helper. A 'Left' fails the action with the same
-- constructor, payload, source, and coordinates. The evaluator fills only the absent term,
-- stage, and agent. A 'Right' returns its value.
fromEval :: Monoid o => Either EvalError a -> Ctx s o m a
fromEval result = Ctx $ \_ -> fmap (\value -> (value, mempty)) result

-- | Lifts an @Either PostedError@ from a checked ExchangeAlgebra or template constructor.
-- A 'Left' fails with the error from 'ExchangeAlgebra.Simulation.Eval.liftPosted'
-- ('ExchangeAlgebra.Simulation.Types.EvalPosted' with no coordinate and no source). A 'Right'
-- returns its value.
fromPosted :: Monoid o => Either PostedError a -> Ctx s o m a
fromPosted = fromEval . liftPosted

------------------------------------------------------------------
-- * Entries in ExchangeAlgebra notation
------------------------------------------------------------------

-- | The two sides of one entry, using ExchangeAlgebra's notation. The '(.@)' operator takes
-- a 'Sided' base and excludes the query wildcard @HatNot@. Import these constructors from this
-- module when writing entries. 'ExchangeAlgebra.Algebra.Base.Hat' includes the wildcard.
data Side
  = Hat -- ^ The side opposite to the base's own.
  | Not -- ^ The base's own side.
  deriving stock (Eq, Show)

infix 7 :<

-- | A base on one side, written as in ExchangeAlgebra: @Hat :< (Cash, #, i, Dollar)@.
-- The constructor binds tighter than '(.@)', as in @q .@ Hat :< base@.
data Sided k = Side :< k
  deriving stock (Eq, Show)

infixr 6 .@

infixr 3 .+

-- | One value on a sided base, using ExchangeAlgebra notation: @q .@ Hat :< (Cash, #, i, Dollar)@.
-- 'post' checks the value.
(.@) :: BaseClass k => Double -> Sided k -> Entries (HatBase k)
(.@) amount (side :< base) = Entry postSide amount base
  where
    postSide :: PostSide
    postSide = case side of
      Hat -> HatSide
      Not -> NotSide

-- | Sum of entries, as ExchangeAlgebra's @(.+)@; the same as '(<>)'.
(.+) :: Entries b -> Entries b -> Entries b
(.+) = (<>)

-- | Sum over a collection in its 'Foldable' order, as a chain of '(.+)':
-- @sigma [x1, x2, x3] f@ has the entries of @f x1@, then @f x2@, then @f x3@, whatever the
-- collection's internal shape.
sigma :: Foldable t => t a -> (a -> Entries b) -> Entries b
sigma values f = foldMap f values

-- | Checks every entry and adds them, as one posting, to this stage's accounting output. The note
-- is the evaluator's @(event, term)@.
--
-- Checks each value with 'ExchangeAlgebra.Algebra.Posting.posted' in entry order
-- (finite, nonnegative, and below the posting bound). An invalid value fails with
-- 'ExchangeAlgebra.Simulation.Types.EvalPosted'.
-- The first failed entry decides the failure. A zero value adds nothing.
--
-- Adapter laws:
--
-- * Entries: the posting has the same multiset of checked nonzero entries as building them
--   with 'ExchangeAlgebra.Simulation.Posting.accountEntry' and joining them with '(<>)'. Compare
--   the postings with ExchangeAlgebra's @sameMultiset@ on
--   'ExchangeAlgebra.Algebra.Posting.postingAlg'. The index accumulates entries in posting order,
--   as described under 'accounts', and its readouts follow the numeric contract in
--   "ExchangeAlgebra.Simulation.Ledger.Indexed".
-- * Determinism: the posting is a function of the entries value alone, so sequential and parallel
--   runs hand the evaluator the same posting.
--
-- Nothing is committed here. In a simultaneous stage, the evaluator commits the stage's
-- postings per agent in key order after every agent ran (see 'stage'). In a stage in turn, after
-- the action returns and before the next turn, it commits each 'post' call's posting separately
-- in call order (see 'stageInTurn').
--
-- Definition: [Simultaneous stages]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#simultaneous-stages)
post :: Sig m => Entries (BaseT m) -> Act m ()
post entries = postPosting =<< fromEval (entriesPosting entries)

-- | 'post' for the contract ledger, with the same checks and laws.
--
-- Definition: [Simultaneous stages]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#simultaneous-stages)
postContract :: Sig m => Entries (CBaseT m) -> Act m ()
postContract entries = postContractPosting =<< fromEval (entriesPosting entries)

-- | Adds an already checked ExchangeAlgebra 'Posting' from a generic or template constructor
-- to the stage's accounting output. The posting keeps its structure and entry order without
-- further checks or splitting. The evaluator supplies the note @(event, term)@.
--
-- Adapter law: a stage whose only accounting output is @postPosting p@ hands the evaluator exactly
-- @p@; with several calls the rule of 'stage' combines them. 'post' and
-- 'postPosting' calls interleave in call order.
postPosting :: Sig m => Posting Double (BaseT m) -> Act m ()
postPosting posting = Ctx $ \_ -> Right ((), Books (Seq.singleton posting, Seq.empty))

-- | 'postPosting' for the contract ledger, using a template's checked posting constructors.
postContractPosting :: Sig m => Posting Double (CBaseT m) -> Act m ()
postContractPosting posting = Ctx $ \_ -> Right ((), Books (Seq.empty, Seq.singleton posting))

------------------------------------------------------------------
-- * Event behavior
------------------------------------------------------------------

-- | A record patch a stage may return: a named product whose fields occur in the record.
type Writes w m = (Generic w, SubRecord w (RecordT m Val), NFData w)

-- | Marks an event as idle. The evaluator assigns it neither a stage number nor a random slot.
-- The public interface keeps 'Behavior' abstract.
off :: Behavior m
off = Off

-- | The stage of one event: the action ('Act', focused on one agent with its record) that every
-- agent runs against the same frozen view, then the evaluator commits in key order. A model names
-- one stage per event in its 'ExchangeAlgebra.Simulation.Model.stageOf'. The adapter onto
-- 'ExchangeAlgebra.Simulation.Internal.Perform' and t'ExchangeAlgebra.Simulation.Internal.StageFn'.
--
-- Adapter laws, for every model, stage, and run; exact:
--
-- * One result per agent: the stage's postings on each ledger are the postings of its 'post' (or
--   'postContract') calls in call order, combined as @p1 <> (p2 <> (... <> mempty))@, and handed
--   to the evaluator with the patch as one 'ExchangeAlgebra.Simulation.Internal.StageOut'. A stage
--   that posts once hands exactly that posting.
-- * The frame is built from the callback's arguments without change: the stage view's readouts,
--   shared state, and parameters, the environment, the term, the index and the generator of the
--   coordinate, the key, and the record; 'own' and 'population' read the model value.
-- * Failures are 'Left' values forced with the result, so the evaluator's full evaluation of
--   every agent precedes selection of the first failure in key order. Sequential and parallel
--   runs agree.
--
-- Per agent, the evaluator forces only the 'NFData' of
-- 'ExchangeAlgebra.Simulation.Internal.StageOut', which is the spines of both postings and the
-- patch, and the coordinates of the posted bases, which it looks up in the ledgers. The
-- adapter holds no ledger, journal, or earlier term. Its work per agent depends on the stage's
-- entries and frame readers and is independent of the retained history (the type
-- t'ExchangeAlgebra.Simulation.Ledger.LedgerPolicy'). The frame's readouts are the evaluator's
-- index readers, which the evaluator forces before simultaneous stages with a parallel strategy
-- (@forceShared@: the indexes, not the journals).
--
-- Definition: [Simultaneous stages]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#simultaneous-stages)
stage :: (Sig m, Writes w m) => Act m w -> Behavior m
stage action = Perform (actionStage action)

-- | As 'stage', with one value of the stage's entrance shared by every agent: the evaluator runs
-- the first action once, on the frozen view every agent of the stage reads, and gives its result
-- to the action of every agent. Use it for a total, a mean or a map over the population that
-- every agent reads, so that the stage computes it once and not once per agent.
--
-- The first action has no agent, no generator and no environment; it reads what a 'Whole' reads
-- ('accounts', 'contracts', 'population', 'shared', 'param', 'now'). The value is not stored: it
-- is no state of the model, and the next stage does not see it.
--
-- Law (exact): let @g@ be an action that is both a 'Whole' and an 'Act' (it uses only the
-- readouts above and writes nothing), that succeeds, and whose value is total (its 'NFData'
-- terminates; the model's computations raise no exception and signal failure as a 'Left'). Then
-- @stageWith g f@ and @stage (g >>= f)@ give the same ledgers, records and observations, bit for
-- bit, in sequential and in parallel runs, and the same first failure of @f@, with its agent.
-- Generators: the agents' coordinates are those of 'stage'; the value has no coordinate.
--
-- Failure of the first action is a separate contract: it stops the stage before any agent is
-- evaluated. The evaluator supplies the term and the stage where the error has none, and adds no
-- agent; a coordinate the error already carries is kept ('fromEval'). @stage (g >>= f)@ would
-- name the first agent in key order instead. A 'Left' inside the value (a value of type
-- @Either e a@) is a value, not a failure of the stage.
--
-- What is forced: with a parallel strategy the whole value is evaluated ('NFData') before the
-- agents, also a part no agent reads; in a sequential run the agents share it as one unevaluated
-- value, so a part no agent reads is not computed. For a value that is not total the two
-- settings can therefore differ, which is why the law asks for a total value. To skip work on a
-- stage that needs none, return a value that says so (a 'Maybe') and not a part left unread.
--
-- Definition: [Simultaneous stages]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#simultaneous-stages)
stageWith :: (Sig m, Writes w m, NFData x) => Whole m x -> (x -> Act m w) -> Behavior m
stageWith entrance action = Perform (StageWith (readEntrance entrance) (actionRun . action))

-- | As 'stage', then derives every agent's environment from the committed view (key order,
-- all agents before any observation), then observes. The adapter onto
-- 'ExchangeAlgebra.Simulation.Internal.PerformThen' and
-- 'ExchangeAlgebra.Simulation.Internal.Update', with the laws of 'stage'. The derivation's result
-- is forced as the evaluator forces an environment ('NFData' of 'EnvT'), again without touching
-- retained history.
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
stageThen :: (Sig m, Writes w m) => Act m w -> Derivation m -> Behavior m
stageThen action derivation = PerformThen (actionStage action) Update
  { upRun = \view environment term index gen key parameters record ->
      fst <$> runContext (deriveEnv derivation)
                         (stageFrame view
                                     environment
                                     term
                                     index
                                     gen
                                     key
                                     parameters
                                     record)
  , upObs = observeAs derivation }

-- | The stage of one event, run in turn: the order names the acting agents; each runs the action
-- once per occurrence, and the evaluator commits its postings one by one, for each ledger in call
-- order, and patches its record before the next turn. The model declares the order ('shuffled',
-- 'shuffledOf', 'turnsBy'); there is no default. The order is evaluated once, at the stage's
-- entrance, and must be finite. On successful completion the stage is observed once, after the
-- turns (also under an empty order), and every turn reads the environment of the stage's
-- entrance. The adapter onto 'ExchangeAlgebra.Simulation.Internal.PerformInTurn'.
--
-- Laws (same build, spec, run, and initial world; a statement about a turn assumes that no
-- earlier turn failed):
--
-- * Entrance readers: in every turn 'accounts', 'contracts', and 'shared' return the values of
--   the stage's entrance.
-- * Latest readers: in turn @n@, 'latest' and 'latestContracts' read the entrance ledgers plus
--   the postings of turns @0@ to @n - 1@ in call order; the postings of turn @n@ are not included.
-- * Record: 'self' in turn @n@ is the agent's record as its earlier turns left it; no turn
--   changes another agent's record.
-- * Generators: turn @n@ draws from the coordinate (seed, term, stage, @n@) and the order from
--   (seed, term, stage, @-1@); 'turn' returns @n@.
-- * Agreement with 'stage': under the ascending key order with every agent once, an action that
--   reads neither 'latest' nor 'latestContracts' and hands each ledger at most one posting per
--   turn gives the ledgers and records of 'stage' bit for bit. An action that posts to one account
--   several times in a turn need not: 'stage' combines an agent's postings into one, which can
--   change the scalar summation order.
-- * Composition: the result is the composition, in the order's sequence, of the turns'
--   transitions from the stage's entrance; it depends only on the run setting and the
--   declarations, not
--   on the parallel setting.
-- * Orders: an empty order changes neither ledger nor any record; an agent the order omits keeps
--   its record; an agent occurring @k@ times acts @k@ times; a key outside the population fails
--   at its turn, and the error returned is that of the first failing turn.
-- * Balance: if the entrance ledger balances and the accounting postings of every turn balance,
--   the ledger balances after every turn (in 'Double', up to rounding).
--
-- Definition: [Stages in turn]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#stages-in-turn)
stageInTurn :: (Sig m, Writes w m) => Turns m -> Act m w -> Behavior m
stageInTurn order action = PerformInTurn order (actionTurn action)

-- | Every agent once, in an order drawn from the generator of the order's coordinate:
-- 'shuffledOf' of the population's keys.
--
-- Definition: [Stages in turn]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#stages-in-turn)
shuffled :: Sig m => Turns m
shuffled = shuffledOf (Map.keys <$> population)

-- | The agents a whole-model action returns, in an order drawn from the generator of the order's
-- coordinate. Each element is paired with one 64-bit draw and
-- the pairs are sorted by the draw; equal draws keep the list's order. The list may repeat or
-- omit agents, as in 'turnsBy'.
shuffledOf :: forall m. Sig m => Whole m [KeyT m] -> Turns m
shuffledOf action = Turns $ \view term gen -> shuffleWith gen <$> readEntrance action view term

-- | The permutation 'shuffledOf' applies: each element is paired with one 64-bit draw of the
-- generator, and the pairs are sorted by the draw; equal draws keep the list's order. With the
-- generator 'turnsWith' passes, @'turnsWith' (\\gen -> 'shuffleWith' gen '<$>' action)@ gives the
-- order of @'shuffledOf' action@ by construction, so an order that chooses between a drawn and a
-- given order inside one 'turnsWith' draws the same order as 'shuffledOf' when it draws.
shuffleWith :: StdGen -> [a] -> [a]
shuffleWith gen items = snd <$> sortOn fst (zip (randoms gen :: [Word64]) items)

-- | The order a whole-model action returns: any list of agents of the population, with
-- repetitions and omissions as the model needs. The action reads the view of the stage's
-- entrance and the term; it has no generator (a whole-model focus has no coordinate), so a random
-- order derives its draws from the parameters and the term.
--
-- Definition: [Stages in turn]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#stages-in-turn)
turnsBy :: Sig m => Whole m [KeyT m] -> Turns m
turnsBy action = Turns $ \view term _ -> readEntrance action view term

-- | The order a whole-model action returns, given the generator of the order's coordinate
-- (seed, term, stage, @-1@): the generator 'shuffledOf' sorts with. The action reads the view of
-- the stage's entrance and the term, as in 'turnsBy'; the list may repeat or omit agents. For an
-- order that draws agents itself (a sample with replacement, a random subset).
--
-- Laws (same build, spec, run, and initial world):
--
-- * Generator: the function receives the generator of the coordinate (seed, term, stage, @-1@),
--   whatever the parallel setting.
-- * 'turnsBy': @turnsWith (const action)@ gives the order of @turnsBy action@.
-- * 'shuffledOf': @turnsWith (\\gen -> sorted gen \<$\> action)@, with @sorted@ the sort of
--   'shuffledOf' (one 64-bit draw per element, stable), gives the order of @shuffledOf action@.
-- * Turns: the order is evaluated once, at the stage's entrance; the generator of turn @n@
--   (coordinate (seed, term, stage, @n@)) does not depend on how many draws the order takes.
turnsWith :: Sig m => (StdGen -> Whole m [KeyT m]) -> Turns m
turnsWith order = Turns $ \view term gen -> readEntrance (order gen) view term

-- | Runs an action without an agent on the view of a stage's entrance: the value of 'stageWith',
-- and the finite occurrence list of an order of turns.
readEntrance :: forall m x. Sig m => Whole m x -> StageView m -> TermT m -> Either EvalError x
readEntrance action view term =
  fst <$> runContext action Frame { frameAccounts  = viewLedger view
                                  , frameContracts = viewContracts view
                                  , frameShared    = viewCommon view
                                  , frameParams    = viewParams view
                                  , frameAgents    = viewAgents view
                                  , frameTerm      = term
                                  , frameEnv       = emptyEnv (Proxy :: Proxy m)
                                  , frameFocus     = ()
                                  , frameTurn      = Nothing
                                  , frameRun       = viewRun view }

-- | Post-commit environment update and its projection into the observation environment.
data Derivation m = Derivation
  { deriveEnv :: Look m (EnvT m)                  -- ^ The agent's new environment.
  , observeAs :: EnvT m -> ObsEnvT m -> ObsEnvT m -- ^ Folds one agent's environment in.
  }

-- | A derivation that is not observed.
derive :: Look m (EnvT m) -> Derivation m
derive action = Derivation action (\_ observation -> observation)

-- | Runs an action without retaining any coordinate between callbacks.
runContext :: Ctx s o m a -> Frame s m -> Either EvalError (a, o)
runContext (Ctx run) = run

-- | Builds a read-only frame from the evaluator's frozen view and callback arguments. The index
-- and the generator are the pair the evaluator passed, kept together in the focus.
stageFrame :: StageView m
           -> EnvT m
           -> TermT m
           -> AgentIx
           -> StdGen
           -> KeyT m
           -> AgentParamsT m
           -> r
           -> Frame (Agent (KeyT m) (AgentParamsT m) r) m
stageFrame view environment term index gen key parameters record = Frame
  { frameAccounts  = viewLedger view
  , frameContracts = viewContracts view
  , frameShared    = viewCommon view
  , frameParams    = viewParams view
  , frameAgents    = viewAgents view
  , frameTerm      = term
  , frameEnv       = environment
  , frameFocus     = Agent key parameters record index gen
  , frameTurn      = viewTurn view
  , frameRun       = viewRun view }

-- | Adapts one agent's output to the evaluator's existing commit unit.
actionStage :: (Sig m, Writes w m) => Act m w -> Stage m (EnvT m)
actionStage action = Stage (actionRun action)

-- | The callback of one agent of a simultaneous stage.
actionRun :: (Sig m, Writes w m) => Act m w -> StageFn m (EnvT m) w
actionRun action view environment term index gen key parameters record = do
  (writes, Books (accountPostings, contractPostings)) <-
    runContext action $ stageFrame view
                                   environment
                                   term
                                   index
                                   gen
                                   key
                                   parameters
                                   record
  pure StageOut
    { soLedger    = foldr (<>) mempty accountPostings
    , soContracts = foldr (<>) mempty contractPostings
    , soWrites    = writes }

-- | Adapts one agent's output to the evaluator's commit unit of a turn: the postings stay apart,
-- in call order.
actionTurn :: (Sig m, Writes w m) => Act m w -> TurnStage m (EnvT m)
actionTurn action = TurnStage $ \view environment term index gen key parameters record -> do
  (writes, Books (accountPostings, contractPostings)) <-
    runContext action $ stageFrame view
                                   environment
                                   term
                                   index
                                   gen
                                   key
                                   parameters
                                   record
  pure TurnOut
    { toLedger    = toList accountPostings
    , toContracts = toList contractPostings
    , toWrites    = writes }

-- | Supplies the empty intra-term environment to a record callback at a boundary.
recordFrame :: forall m r. ModelSig m
            => AgentView m
            -> TermT m
            -> StdGen
            -> r
            -> Frame (Agent (KeyT m) (AgentParamsT m) r) m
recordFrame view term gen record = stageFrame (agentView view)
                                              (emptyEnv (Proxy :: Proxy m))
                                              term
                                              (agentIndex view)
                                              gen
                                              (agentKey view)
                                              (agentOwn view)
                                              record

------------------------------------------------------------------
-- * Record rules and the initial record
------------------------------------------------------------------

-- | The lifecycle rule of one record field of a model; its callbacks see an t'AgentView'.
type RuleOf m x = Rule (AgentView m) (TermT m) (RecordT m Val) x

-- | The field is replaced at term end from its previous value, all fields simultaneously.
--
-- Adapter law (exact): every field of one agent reads the same record
-- through 'self', the record before any 'updateEach' of that term end ran, whatever the field
-- order.
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
updateEach :: Sig m => (x -> Look m x) -> RuleOf m x
updateEach f = UpdateEach $ \view term gen record value ->
  fst <$> runContext (f value) (recordFrame view
                                            term
                                            gen
                                            record)

-- | The field is derived at one boundary; its value is blanked at term start.
--
-- Adapter law (exact): fields derive in declaration order, and 'self'
-- reads the record with every earlier field of the same boundary already derived.
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
recompute :: (Sig m, TermField x) => At -> Look m x -> RuleOf m x
recompute at action = Recompute at blank $ \view term gen record ->
  fst <$> runContext action (recordFrame view
                                         term
                                         gen
                                         record)

-- | The field is written by stages: only a stage's record patch changes it. 'Keep' carries its
-- value into the next term, 'ExchangeAlgebra.Simulation.Record.Blank' installs
-- 'ExchangeAlgebra.Simulation.Record.blank' at term start. The rule does not list its writers: they
-- are the active stages whose patch type contains the field. Model construction rejects a patch
-- field whose rule is not this one ('ExchangeAlgebra.Simulation.Types.UndeclaredStageWrite') and a
-- field of this rule that no active
-- stage writes ('ExchangeAlgebra.Simulation.Types.UnwrittenStageField').
--
-- Definition: [Periods]
-- (https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html#periods)
stageWritten :: TermField x => Keep -> RuleOf m x
stageWritten keep = StageWritten keep blank

-- | The records whose rules 'stageWrittenAll' can build: the rule record is 'Generic' and each
-- of its fields is a rule of a 'TermField' value.
type AllStageWritten m =
  ( Generic (RecordT m (RuleT (AgentView m) (TermT m) (RecordT m Val)))
  , GStageWritten (Rep (RecordT m (RuleT (AgentView m) (TermT m) (RecordT m Val)))) )

-- | The rules of a record whose every field is written by stages, all with the same 'Keep':
-- @records = stageWrittenAll Keep@. It is not the default of
-- 'ExchangeAlgebra.Simulation.Model.records': a model states that its record has no derived field.
--
-- Law (exact): the value equals the rule record that writes @'stageWritten' keep@ in every
-- field, so model construction accepts and rejects the same models
-- ('ExchangeAlgebra.Simulation.Types.UndeclaredStageWrite',
-- 'ExchangeAlgebra.Simulation.Types.UnwrittenStageField'). A record without fields gives the empty
-- rule record.
stageWrittenAll :: forall m. AllStageWritten m => Keep -> RecordRules m
stageWrittenAll keep = RecordRules (to (gStageWritten keep))

------------------------------------------------------------------
-- * Opening entries
------------------------------------------------------------------

-- | The general opening of one ledger: an action at the whole-model boundary returning notes and
-- entries. The evaluator runs it once per run, after checking the run and before the initial
-- states; 'now' is the run's first term, so notes and keys may depend on it (@prevTerm start@).
-- Each pair becomes one posting under its note, in order, with the checks of 'post'.
-- The evaluator reserves @Carryover@ notes and rejects them in an opening. A failure
-- ('failWith', 'checked', a value 'post' rejects, or a @Carryover@ note) gets the evaluator's
-- opening coordinate (the first term, no stage, no agent). The model's @setup@ builds it, so it
-- may close over input values.
openWith :: Whole m [(NoteT m, Entries b)] -> Opening m b
openWith = Opening

-- | The common case of 'openWith': every batch becomes one posting under the first term's
-- initialization note. This note always uses 'Init' and is allowed in the opening.
-- @atStart []@ opens nothing.
atStart :: forall b m. [Entries b] -> Opening m b
atStart batches = openWith (initial <$> now)
  where
    -- One posting per batch, all under (Init, first term).
    initial :: TermT m -> [(NoteT m, Entries b)]
    initial start = [((Init, start), batch) | batch <- batches]
