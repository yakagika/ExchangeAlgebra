{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Core axes, numeric conversion, errors, and index readouts. This is the
-- generic foundation layer; every other ExchangeAlgebra.Simulation module depends on it, most of
-- them through "ExchangeAlgebra.Simulation.Types", which re-exports it.
--
-- The model signature (the class t'ExchangeAlgebra.Simulation.Types.ModelSig') is not here: its
-- methods refer to the evaluator's and the context's types, which refer back to its associated
-- types, so all of them live in one module above this one ("ExchangeAlgebra.Simulation.Internal").
-- "ExchangeAlgebra.Simulation.Record" and "ExchangeAlgebra.Simulation.Ledger" import this module
-- directly, because "ExchangeAlgebra.Simulation.Internal" imports them.
--
-- Read the generic axes and errors first, then the index readouts.
module ExchangeAlgebra.Simulation.Types.Foundation
  ( -- * Generic quantities and axes
    FieldName
  , AgentId(..)
  , StageIx(..)
  , TermIx(..)
  , AgentIx(..)
  , At(..)
  , Slot(..)
  , slotIndex
  , TimeAxis(..)
  , Term
  , mkTerm
  , toTerm
  , unTerm
  , WindowLength
  , mkWindowLength
  , unWindowLength
  , singleTermWindow
  , TermNote(..)
  , KitEvent(..)
  , signedDomain
  , fromSigned
  , fromSignedFloor
  , toSigned
  , addSignedQuantity
    -- * Generic errors and model bindings
  , TypesError(..)
  , IdentifierError(..)
  , NumericError(..)
  , ReadoutError(..)
  , named
  , renamed
  , NumericFailure(..)
  , SpecError(..)
  , EvalError(..)
  , Located(..)
  , invariant
  , NoRecord(..)
    -- * Stage views
  , Signed(..)
  , Readers(..)
  , readersOf
  , ascendingComponent
  , ascendingSides
  ) where

import Control.Monad (when)
import Control.DeepSeq (NFData(..))
import Data.Binary (Binary(..))
import Data.Hashable (Hashable(..))
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Kind (Type)
import Data.List (sortBy)
import Data.Ord (comparing)
import Data.Proxy (Proxy(..))
import Data.Text (Text)
import Data.Typeable (Typeable)
import Data.Word (Word32)
import GHC.Generics (Generic)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)

import ExchangeAlgebra.Algebra.Base (BaseClass, BasePart, Element(..))
import ExchangeAlgebra.Journal (Note(..))
import ExchangeAlgebra.Journal.Core (HasNotePeriod(..))
import ExchangeAlgebra.Algebra.Posting (PostSide, PostedError)
import ExchangeAlgebra.Journal.Transfer.Rule (CarryError)

import ExchangeAlgebra.Simulation.Ledger.Indexed ( Ledger
                               , Partition(..)
                               , Signed(..)
                               , component
                               , componentsOf
                               , flowIn
                               , netAt
                               , queryIn
                               , sidesIn)

------------------------------------------------------------------
-- * Generic quantities and axes
------------------------------------------------------------------

-- | Stable selector name used to validate record schedules and writes (Definitions 4.3--4.6).
type FieldName        = Text

-- | Integer identity for a model agent (Definition 1.3).
newtype AgentId = AgentId Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, NFData, Hashable)

-- | Zero-based position of a stage in the validated schedule (Definition 4.3).
newtype StageIx = StageIx Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Zero-based run-relative term coordinate used for generator derivation (Definition 2.2).
newtype TermIx = TermIx Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Zero-based ascending agent coordinate used for generator derivation (Definition 2.2).
newtype AgentIx = AgentIx Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Term boundary at which a record field rule may derive its value (Definitions 4.3--4.4). A
-- value derived right after a stage is not a record field: it is an event
-- 'ExchangeAlgebra.Simulation.Internal.Update' passed to the later stages as their environment
-- (Definition 4.5).
data At
  = AtTermStart -- ^ Boundary before the first stage (Definition 4.3).
  | AtTermEnd   -- ^ Boundary after the final stage (Definition 4.3).
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Random-generator namespace of the evaluator's callbacks (Definition 2.2). With @s@ the
-- schedule length (active events plus the settlement), 'slotIndex' gives every slot its own
-- number, except one documented alias: 'SlotTermEnd' and @'SlotDerive' 'AtTermEnd'@ name the
-- same number, because both name the term-end derivation (the evaluator's term end and the
-- record replay use one name each and must draw the same generator).
data Slot
  = SlotStage StageIx  -- ^ Per-stage callback namespace (Definition 2.2).
  | SlotAfter StageIx  -- ^ Environment update right after the indexed stage (Definition 2.2).
  | SlotDerive At      -- ^ Record-derivation namespace for one term boundary (Definition 2.2).
  | SlotTermEnd        -- ^ Term-end record derivation; alias of @'SlotDerive' 'AtTermEnd'@.
  | SlotUpdate         -- ^ End-of-term update namespace (Definition 2.2).
  | SlotInit           -- ^ Initial-record construction namespace (Definition 2.2).
  | SlotCommon         -- ^ End-of-term update of the shared state.
  deriving stock (Eq, Show)

-- | Encodes a generator slot as an integer beyond all stage indices (Definition 2.2).
--
-- Law (subject 'slotIndex'; preconditions: @1 <= s <= (maxBound - 4) `div` 2@ (so that no
-- number overflows 'Int'), @1 <= i <= s@ for @'SlotStage' i@ and
-- @1 <= i <= s - 1@ for @'SlotAfter' i@, the ranges the evaluator uses; relation: two slots
-- have equal numbers only if they are equal or are the alias pair of 'Slot'; observation: the
-- 'Int'; exact).
slotIndex :: Int -> Slot -> Int
slotIndex _ (SlotStage (StageIx i))  = i - 1
slotIndex s (SlotAfter (StageIx i))  = s + i
slotIndex s (SlotDerive AtTermStart) = 2 * s
slotIndex s (SlotDerive AtTermEnd)   = 2 * s + 1
slotIndex s SlotTermEnd              = 2 * s + 1
slotIndex s SlotUpdate               = 2 * s + 2
slotIndex s SlotInit                 = 2 * s + 3
slotIndex s SlotCommon               = 2 * s + 4

-- | Supplies successor, distance, and domain validation for an absolute time axis (Definition 1.3).
class Ord t => TimeAxis t where
  -- | Returns the immediate successor on the valid axis (Definition 1.3).
  nextTerm :: t -> t
  -- | Returns the exact number of successor steps between two terms.
  termDiff :: t -> t -> Integer
  -- | Returns the immediate predecessor on the valid axis.
  prevTerm :: t -> t
  -- | Reports whether a term, including the final sentinel, belongs to the model domain
  -- (Definition 1.3).
  termInDomain :: t -> Bool
  termInDomain _ = True

-- | Validated absolute model period excluding the reserved sentinel (Definition 1.3). The
-- constructor is not exported and the type has no 'Generic' instance, so a term outside the
-- library is built by 'mkTerm' or the 'TimeAxis' steps only.
newtype Term = Term Int
  deriving stock (Eq, Ord, Show)

-- | Forces the period number.
instance NFData Term where
  rnf (Term n) = rnf n

-- | Hashes the period number alone.
instance Hashable Term where
  hashWithSalt salt (Term n) = hashWithSalt salt n

-- | Stores the period number alone. Decoding restores the number unchecked. The evaluator stores
-- the wildcard and plank sentinel
-- (the value t'Term' 'minBound') and the successor of the last term, which lie outside 'mkTerm'.
instance Binary Term where
  put (Term n) = put n
  get = Term <$> get

-- | Largest permitted absolute Term magnitude before the reserved sentinel (Definition 1.3).
termLimit :: Int
termLimit = 2 ^ (40 :: Int)

-- | Validates an absolute period against both bounds and the sentinel (Definition 1.3).
mkTerm :: Int -> Either TypesError Term
mkTerm n
  | abs (toInteger n) <= toInteger termLimit = Right (Term n)
  | otherwise                                = Left (TermOutOfDomain n)

-- | Builds a Term from a non-negative period below 2^32 (Definition 1.3). Total: every Word32 lies
-- inside the 'termLimit' bound of 2^40, so no check is needed. Use 'mkTerm' only for an Int that
-- comes from outside input and may be negative or out of range.
toTerm :: Word32 -> Term
toTerm = Term . fromIntegral

-- | Returns the absolute integer represented by a validated Term (Definition 1.3).
unTerm :: Term -> Int
unTerm (Term n) = n

-- | Advances and measures validated absolute Terms while rejecting the sentinel (Definition 1.3).
instance TimeAxis Term where
  nextTerm (Term n)     = Term (n + 1)
  termDiff (Term a) (Term b) = toInteger b - toInteger a
  prevTerm (Term n)     = Term (n - 1)
  termInDomain (Term n) = abs (toInteger n) <= toInteger termLimit

-- | Supplies the reserved minimum-bound wildcard for ExchangeAlgebra term matching
-- (Definition 3.2).
instance Element Term where wildcard = Term minBound

-- | Declares Term as an ExchangeAlgebra journal base axis (Definition 3.2).
instance BaseClass Term

-- | Uses the reserved minimum-bound Term as the ExchangeAlgebra plank note (Definition 3.2).
instance Note Term where plank = Term minBound

-- | Strictly positive number of terms used for demand-window capacity (Definition 6.4.1),
-- retention windows, and carryover intervals (Definition 3.2).
-- The constructor is not exported and the type has no 'Generic' instance.
newtype WindowLength = WindowLength Int
  deriving stock (Eq, Ord, Show)

-- | Forces the window length.
instance NFData WindowLength where
  rnf (WindowLength n) = rnf n

-- | Stores the length alone and decodes through
-- 'mkWindowLength', so a decoded length is positive.
instance Binary WindowLength where
  put (WindowLength n) = put n
  get = get >>= either (fail . show) pure . mkWindowLength

-- | Rejects zero or negative demand-window capacities (Definition 6.4.1), retention windows,
-- and carryover intervals (Definition 3.2).
mkWindowLength :: Int -> Either TypesError WindowLength
mkWindowLength n
  | n >= 1    = Right (WindowLength n)
  | otherwise = Left (WindowLengthNotPositive n)

-- | Returns the positive term count for a demand-window capacity (Definition 6.4.1),
-- retention window, or carryover interval (Definition 3.2).
unWindowLength :: WindowLength -> Int
unWindowLength (WindowLength n) = n

-- | The window of exactly one term, valid by construction; the retention default of models whose
-- readers only need the current term (Definition 3.2).
singleTermWindow :: WindowLength
singleTermWindow = WindowLength 1

-- | Note types the evaluator can build without knowing a model's event vocabulary
-- (Definition 3.2).
-- The note type alone determines how an event and a term combine and which note marks a
-- retained-balance carryover, so this is a class rather than a value passed with every model.
--
-- Laws: @periodOf (noteAt e t) == t@ and @periodOf (carryoverNote t) == t@ for
-- every event @e@ and in-domain term @t@.
class HasNotePeriod n => TermNote n where
  -- | Event vocabulary carried by the note (Definition 3.2).
  type EventOf n :: Type
  -- | Pairs an event with the absolute term it occurred in (Definition 3.2).
  noteAt        :: EventOf n -> PeriodOf n -> n
  -- | Note of the balance entry that replaces expired history at a cut-off term (Definition 3.2).
  carryoverNote :: PeriodOf n -> n
  -- | Recognizes reserved initialization notes, excluded from settlement flows.
  isInitialNote :: n -> Bool
  -- | Recognizes reserved initialization and carryover events in a note vocabulary.
  reservedEvent :: Proxy n -> EventOf n -> Bool

-- | Lifecycle events surrounding a model's own vocabulary (Definition 3.2).
-- Laws: for every lawful event type, Show preserves model names exactly, and Ord orders
-- Init before all Model values, then Carryover, then Settlement. Binary round trips preserve
-- equality for all values; these laws require no numeric tolerance.
data KitEvent e
  = Init         -- ^ Initial-world posting (Definitions 3.2 and 6.9).
  | Model e      -- ^ Posting of a model-defined intra-term event.
  | Carryover    -- ^ Retained balance replacing expired history (Definition 3.2).
  | Settlement   -- ^ Term-end closing into retained earnings (Definition 6.6.1).
  deriving stock (Eq, Ord, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Keeps model event names unchanged in observations and diagnostic messages.
instance Show e => Show (KitEvent e) where
  show Init       = "Init"
  show (Model e)  = show e
  show Carryover  = "Carryover"
  show Settlement = "Settlement"

-- | Uses initialization as ExchangeAlgebra's plank while retaining concrete event equality.
instance (Show e, Ord e, Hashable e, Typeable e) => Note (KitEvent e) where
  plank = Init

-- | Notes over any lawful model enumeration and term axis (Definition 3.2).
instance (Show e, Ord e, Hashable e, Typeable e, Note t)
      => TermNote (KitEvent e, t) where
  type EventOf (KitEvent e, t) = KitEvent e
  noteAt = (,)
  carryoverNote term = (Carryover, term)
  isInitialNote (event, _) = event == Init
  reservedEvent _ event = event == Init || event == Carryover

-- | Exact Rational bound of the model's conversion domain (Definition 3.3).
doubleBound :: Rational
doubleBound = 2 ^ (1000 :: Int)

-- | Tests an exact Rational against the Double conversion domain (Definition 3.2).
signedDomain :: Rational -> Bool
signedDomain r = abs r <= doubleBound

-- | Converts an exact signed value to Double using nearest-even rounding (Definition 3.2).
fromSigned :: Rational -> Either NumericError Double
fromSigned r
  | not (signedDomain r)   = Left (OutOfDomain r)
  | isInfinite x || isNaN x = Left (Unrepresentable r)
  | otherwise             = Right x
  where
    -- Rounded Double candidate before validating its finite representation.
    x :: Double
    x = fromRational r

-- | Converts to the greatest Double no larger than the exact input (Definition 3.2).
fromSignedFloor :: Rational -> Either NumericError Double
fromSignedFloor r = do
  x <- fromSigned r
  pure $ if toRational x <= r then x else predecessor x

-- | Recovers the exact Rational represented by a finite Double, including -0.0 as zero
-- (Definition 3.2).
toSigned :: Double -> Either NumericError Rational
toSigned x
  | isInfinite x || isNaN x = Left NotFinite
  | otherwise             = Right (toRational x)

-- | Adds a finite signed change exactly, rejecting a negative total before one nearest-even
-- conversion. Inputs must be finite; the resulting exact total must fit 'signedDomain'.
addSignedQuantity :: Double -> Double -> Either NumericError Double
addSignedQuantity base addition = do
  baseValue <- toSigned base
  additionValue <- toSigned addition
  let total :: Rational
      total = baseValue + additionValue
  when (total < 0) (Left (OutOfDomain total))
  fromSigned total

-- | Returns the immediately preceding finite Double across binade boundaries (Definition 3.3).
predecessor :: Double -> Double
predecessor x
  | x == 0 = castWord64ToDouble 0x8000000000000001
  | x > 0 = castWord64ToDouble (castDoubleToWord64 x - 1)
  | otherwise = castWord64ToDouble (castDoubleToWord64 x + 1)

------------------------------------------------------------------
-- * Generic errors and model bindings
------------------------------------------------------------------

-- | A negative concrete identifier rejected before ExchangeAlgebra can treat it as a wildcard.
newtype IdentifierError a = NegativeIdentifier a
  deriving stock (Eq, Show)

-- | Reports invalid absolute terms or non-positive window lengths (Definition 1.3).
data TypesError
  = TermOutOfDomain Int          -- ^ Absolute period violates the Term domain (Definition 1.3).
  | WindowLengthNotPositive Int  -- ^ Demand-window capacity is not positive (Definition 6.4.1).
  deriving stock (Eq, Show)

-- | Reports non-finite, out-of-domain, or unrepresentable numeric values (Definition 3.3).
data NumericError
  = NotFinite                          -- ^ A floating input is NaN or infinite (Definition 3.3).
  | -- | Exact magnitude exceeds the target numeric domain (Definition 3.3).
    OutOfDomain Rational
  | -- | Exact value cannot satisfy the conversion contract (Definition 3.3).
    Unrepresentable Rational
  | -- | HatNot cannot participate in signed debit-credit aggregation (Definition 3.3).
    InvalidHat
  | -- | A wildcard account title cannot participate in valued balance aggregation (Definition 3.8).
    InvalidTitle
  deriving stock (Eq, Show)

-- | Identifies the public readout that encountered a numeric failure while preserving its cause.
data ReadoutError = ReadoutError
  { readoutName  :: !Text         -- ^ Public readout in which the failure occurred.
  , readoutCause :: !NumericError -- ^ Underlying numeric-domain failure.
  }
  deriving stock (Eq, Show)

-- | Attaches a public readout name to a primitive numeric computation.
named :: Text -> Either NumericError a -> Either ReadoutError a
named name = either (Left . ReadoutError name) Right

-- | Replaces an inner readout name with the outermost public readout name.
renamed :: Text -> Either ReadoutError a -> Either ReadoutError a
renamed name = either (\err -> Left err { readoutName = name }) Right

-- | Converts numeric failures to evaluator locations without execution coordinates.
--
-- Laws: @numericLocation error@ preserves the underlying 'NumericError'. A primitive
-- 'NumericError' has @locSource = Nothing@, while a t'ReadoutError' has
-- @locSource = Just (readoutName error)@. These laws apply to both instances below,
-- for every error value, observed through 'locPayload' and 'locSource', with exact equality.
-- Neither instance supplies term, stage, or agent coordinates.
class NumericFailure e where
  numericLocation :: e -> Located NumericError

instance NumericFailure NumericError where
  numericLocation problem = Located Nothing
                                    Nothing
                                    Nothing
                                    Nothing
                                    problem

instance NumericFailure ReadoutError where
  numericLocation problem = Located Nothing
                                    Nothing
                                    Nothing
                                    (Just (readoutName problem))
                                    (readoutCause problem)

-- | Attaches source, absolute term, stage, and agent coordinates to an error (Definition 4.6).
data Located a = Located
  { -- | Absolute model term rendered through its Show instance (Definition 4.6).
    locTerm    :: !(Maybe Text)
  , -- | One-based stage coordinate, when applicable (Definition 4.6).
    locStage   :: !(Maybe StageIx)
  , -- | Agent key rendered through its Show instance (Definition 4.6).
    locAgent   :: !(Maybe Text)
  , -- | Readout or field source responsible for the failure (Definition 4.6).
    locSource  :: !(Maybe Text)
  , locPayload :: !a                 -- ^ Underlying numeric or invariant error (Definition 4.6).
  }
  deriving stock (Eq, Show)

-- | Distinguishes located numeric failures from located evaluator invariant failures
-- (Definition 4.6).
data EvalError
  = -- | Located numeric-domain failure (Definitions 3.3 and 4.6).
    EvalNumeric (Located NumericError)
  | -- | Located schedule or posting invariant failure (Definition 4.6).
    EvalInvariant (Located Text)
  | EvalPosted (Located PostedError) -- ^ Checked entry construction failed.
  | EvalCarry (Located CarryError) -- ^ Exact carryover failed its numeric precondition.
  | EvalSettlementNonFinite (Located Text) -- ^ Core NonFiniteNet, with its displayed base.
  | -- | Core InvalidSettleTarget, with its displayed violation.
    EvalSettlementInvalidTarget (Located Text)
  deriving stock (Eq, Show)

-- | Forces callback failures before deterministic parallel failure selection.
instance NFData EvalError where
  rnf problem = rnf (show problem)

-- | Reports an invariant failure without coordinates; the evaluator fills execution coordinates.
invariant :: Text -> Either EvalError a
invariant = Left . EvalInvariant . Located Nothing
                                           Nothing
                                           Nothing
                                           Nothing

-- | Reports population, range, and schedule errors in a specification
-- (Definitions 4.3--4.6).
data SpecError
  = EmptyPopulation                    -- ^ Specification contains no agents (Definition 2.2).
  | -- | A record rule or model assembly names a stage absent from the schedule (Definition 4.3).
    StageNotScheduled Text
  | -- | Two scheduled stages share a name, so name-based resolution would be ambiguous
    -- (Definition 4.3).
    DuplicateStage Text
  | -- | The bounded enumeration repeats a value; reports the first repeated value.
    EventEnumerationRepeats Text
  | -- | A model event displays the reserved name Init or Carryover.
    ReservedStageEvent Text
  | -- | A parallel chunk must contain a positive number of agents, and a tree commit must have a
    -- positive number of groups.
    InvalidParallelChunk Int
  | -- | A stage's record patch names fields whose rule is not "written by a stage"; stage index,
    -- event, and the offending field names in declaration order.
    UndeclaredStageWrite StageIx Text [FieldName]
  | -- | A field whose rule is "written by a stage" occurs in no active stage's record patch (an
    -- 'Off' event may remove its only writer).
    UnwrittenStageField FieldName
  | -- | Extension for construction checks in small user models; never returned by the library.
    -- Use a model-specific error type when callers need to distinguish failure kinds.
    OtherSpecError Text
  deriving stock (Eq, Show)

-- | Default record of a model that keeps nothing per agent: a higher-kinded product without
-- fields. Its generic representation is 'GHC.Generics.U1', which the record traversal of
-- "ExchangeAlgebra.Simulation.Record" accepts as the empty record (its rules are v'NoRecord' too:
-- there is no field to give a rule).
data NoRecord f = NoRecord
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

------------------------------------------------------------------
-- * Stage views
------------------------------------------------------------------

-- | The index readouts of one ledger, each partially applied to the ledger at one boundary.
-- These functions expose balances, components, side totals, and current-term flows. The journal
-- and the ledger itself remain inaccessible through these functions. Readouts returning
-- a list are in ascending key order; the two returning a 'HashMap' have unspecified order, so
-- a caller folding them uses 'ascendingComponent' or 'ascendingSides'.
data Readers n b = Readers
  { -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.netAt': Not minus Hat of one base, zero when
    -- absent.
    readNet        :: BasePart b -> Signed
  , -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.component': indexed net bases of one component.
    -- Bases posted since the last carryover and nonzero bases at carryover are included.
    readComponent  :: PartKey b -> HashMap (BasePart b) Signed
  , -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.componentsOf': every component ever posted in a
    -- group.
    readComponents :: Group b -> [PartKey b]
  , -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.queryIn': the matching bases of one component
    -- with their nets.
    readQuery      :: PartKey b -> b -> [(BasePart b, Signed)]
  , -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.sidesIn': (Not, Hat) totals of one component's
    -- current entries.
    readSides      :: PartKey b -> HashMap (BasePart b) (Double, Double)
  , -- | 'ExchangeAlgebra.Simulation.Ledger.Indexed.flowIn': one note's flow on one side since the
    -- term started.
    readFlow       :: n -> PartKey b -> PostSide -> b -> [(BasePart b, Double)]
  }

-- | Partially applies the six index readouts to one ledger.
readersOf :: (Note n, Partition b) => Ledger n b -> Readers n b
readersOf ledger = Readers { readNet        = netAt ledger
                           , readComponent  = component ledger
                           , readComponents = componentsOf ledger
                           , readQuery      = queryIn ledger
                           , readSides      = sidesIn ledger
                           , readFlow       = flowIn ledger }

-- | The nets of one component in ascending base order, the order in which every caller folds
-- them.
ascendingComponent :: Ord (BasePart b) => Readers n b -> PartKey b -> [(BasePart b, Double)]
ascendingComponent readers key =
  sortBy (comparing fst)
    [ (coordinates, getSigned value)
    | (coordinates, value) <- HashMap.toList (readComponent readers key) ]

-- | The (Not, Hat) side totals of one component in ascending base order.
ascendingSides :: Ord (BasePart b)
               => Readers n b
               -> PartKey b
               -> [(BasePart b, (Double, Double))]
ascendingSides readers key = sortBy (comparing fst)
                           $ HashMap.toList
                           $ readSides readers key
