{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE EmptyDataDeriving #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE KindSignatures #-}
{-# LANGUAGE AllowAmbiguousTypes #-}
{-# LANGUAGE MultiParamTypeClasses #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Field lifecycle representation and generic traversal for higher-kinded agent records.
-- This exposed internal module supports evaluator implementations and tests. Its additional
-- constructors and traversal functions are outside the public PVP compatibility guarantee.
-- Names re-exported by "ExchangeAlgebra.Simulation.Record" retain their public type, law, and
-- instance guarantees. Read 'Rule' and t'RecordSpec' before the generic traversal machinery, then
-- finish with 'schedule'. Definitions 4.1--4.6 and Law 4.7 specify the lifecycle implemented here.
module ExchangeAlgebra.Simulation.Record.Internal
  ( -- * Lifecycle rules and record specification
    Keep(..)
  , Rule(..)
  , RuleShape(..)
  , isIntra
  , resetEach
  , Val
  , RuleT
  , HK
  , TermField(..)
  , computed
  , RecordSpec(..)
    -- * Generic record traversal
  , Leaf
  , AgentRecord
  , GRecord
  , SubRecord(..)
  , normalize
  , boundary
  , deriveAt
  , schedule
  , forceRecord
    -- * Stage-written rules for a whole record
  , GStageWritten(..)
  ) where

import Data.Text (Text)
import qualified Data.Text as Text
import Control.DeepSeq (NFData, force)
import Control.Monad (foldM)
import Data.Kind (Constraint, Type)
import Data.Proxy (Proxy(..))
import GHC.Generics
import GHC.TypeLits ( ErrorMessage(..)
                    , KnownSymbol
                    , Symbol
                    , TypeError
                    , symbolVal )
import System.Random (StdGen)

import ExchangeAlgebra.Simulation.Types.Foundation

------------------------------------------------------------------
-- * Lifecycle rules and record specification
------------------------------------------------------------------

-- | Selects blanking or prior-value retention for a stage-written field at term start
-- (Definition 4.4).
data Keep
  = Blank -- ^ Install the field's blank value at term start (Definition 4.4).
  | Keep  -- ^ Carry the preceding term's value into the new term (Definition 4.4).
  deriving (Eq, Show)

-- | Lifecycle rule governing one HKD record field's resets, derivations, updates, and stage writes
-- (Definitions 4.3--4.6).
data Rule view t self x
  = Carry        -- ^ Preserve a field without lifecycle recomputation (Definition 4.4).
  | UpdateEach   -- ^ Update a field simultaneously at term end (Definition 4.4).
      { -- | Simultaneous boundary update (Definition 4.4).
        ruUpdate :: view
                 -> t
                 -> StdGen
                 -> self
                 -> x
                 -> Either EvalError x
      }
  | Recompute    -- ^ Derive a field sequentially at one declared boundary (Definition 4.5).
      { -- | Stage boundary at which derivation occurs (Definition 4.5).
        ruAt     :: At
      , -- | Explicit within-term blank value (Definition 4.5).
        ruBlank  :: x
      , -- | Sequential field derivation (Definition 4.5).
        ruDerive :: view
                 -> t
                 -> StdGen
                 -> self
                 -> Either EvalError x
      }
  | StageWritten -- ^ Permit stage patches to replace the field (Definition 4.6).
      { -- | Whether the value survives the term boundary (Definition 4.4).
        ruKeep    :: Keep
      , -- | Value installed when the field is blanked (Definition 4.4).
        ruBlank   :: x
      }

-- | Schedule-only description of a field rule without its callback implementation (Definition 4.3).
data RuleShape
  = ShCarry                                -- ^ Erased carry rule (Definition 4.4).
  | ShUpdateEach                           -- ^ Erased end-update rule (Definition 4.4).
  | ShRecompute At                         -- ^ Erased derivation boundary (Definition 4.5).
  | -- | Erased stage-write retention mode (Definition 4.6).
    ShStageWritten Keep
  deriving (Eq, Show)

-- | Reports whether a rule derives within a term rather than only at its boundaries
-- (Definition 4.3).
isIntra :: Rule view t self x -> Bool
isIntra Recompute{}                    = True
isIntra StageWritten{ruKeep = Blank}   = True
isIntra _                              = False

-- | Creates a field rule reset to a fixed value at every term start (Definition 4.4).
resetEach :: TermField x => x -> Rule view t self x
resetEach x = Recompute AtTermStart blank (\_ _ _ _ -> Right x)

-- | HKD tag selecting concrete stored field values (Definition 4.1).
data Val

-- | HKD tag selecting lifecycle Rule values for every record field (Definition 4.1).
data RuleT view t self

-- | Maps an HKD tag and field type to either a stored value or lifecycle rule (Definition 4.1).
type family HK f x where
  HK Val x = x
  HK (RuleT view t self) x = Rule view t self x

-- | Supplies the blank value used when a field is reset for a new term (Definition 4.4).
class TermField x where
  -- | Returns the explicit within-term blank value (Definition 4.2).
  blank :: x

-- | Uses 'Nothing' as the explicit within-term blank for optional fields.
instance TermField (Maybe x) where
  blank = Nothing

-- | Requires an optional field to have been computed before it is read.
computed :: Text -> Maybe x -> Either EvalError x
computed name = maybe (invariant (name <> " read before it is computed")) Right

-- | Initial HKD record plus per-field lifecycle schedule for each agent (Definition 4.2).
data RecordSpec view t k a = RecordSpec
  { -- | Lifecycle rule attached to every HKD field (Definition 4.2).
    rsRules :: a (RuleT view t (a Val))
  , -- | Validated initial record builder for an agent identified by the supplied view.
    rsInit :: StdGen
           -> t
           -> view
           -> Either EvalError (a Val) }

------------------------------------------------------------------
-- * Generic record traversal
------------------------------------------------------------------

-- | A named product whose fields occur with identical types in another named product.
--
-- Law: @patch writes record@ changes exactly the fields named by @writes@, preserving every
-- other field of @record@. The law uses exact equality and applies to the instance below.
class SubRecord w r where
  -- | Replaces only fields named by the write record.
  patch :: w -> r -> r

  -- | Lists the write record's field names in constructor order.
  subRecordFields :: proxy w -> proxy' r -> [FieldName]

instance {-# OVERLAPPING #-} (Generic r, GNamedRecord (Rep r)) => SubRecord () r where
  patch () = id
  subRecordFields _ _ = []

instance {-# OVERLAPPABLE #-}
  ( Generic w, Generic r, GNamedRecord (Rep r), GSubRecord (Rep w) (Rep r) )
      => SubRecord w r where
  patch writes record = to (gPatch (from writes) (from record))
  subRecordFields _ _ = gSubFields (Proxy :: Proxy (Rep w)) (Proxy :: Proxy (Rep r))

-- | Looks up a named selector in a generic product, reporting an absent field at compile time.
type family FieldType (name :: Symbol) (rep :: Type -> Type) :: Type where
  FieldType name (M1 D meta rep) = FieldType name rep
  FieldType name (M1 C meta rep) = FieldType name rep
  FieldType name (left :*: right) = FieldTypeBranch (HasField name left) name left right
  FieldType name (M1 S ('MetaSel ('Just name) su ss ds) (K1 i value)) = value
  FieldType name (M1 S meta (K1 i value)) =
    TypeError ('Text "SubRecord: unknown field " ':<>: 'ShowType name)
  FieldType name U1 = TypeError ('Text "SubRecord: unknown field " ':<>: 'ShowType name)

-- | Tests whether a generic product contains a selector name.
type family HasField (name :: Symbol) (rep :: Type -> Type) :: Bool where
  HasField name (M1 D meta rep) = HasField name rep
  HasField name (M1 C meta rep) = HasField name rep
  HasField name (left :*: right) = Or (HasField name left) (HasField name right)
  HasField name (M1 S ('MetaSel ('Just name) su ss ds) (K1 i value)) = 'True
  HasField name (M1 S meta (K1 i value)) = 'False
  HasField name U1 = 'False

-- | Boolean disjunction for the product lookup.
type family Or (left :: Bool) (right :: Bool) :: Bool where
  Or 'True right = 'True
  Or 'False right = right

-- | Selects the first product branch containing a field.
type family FieldTypeBranch (inLeft :: Bool) (name :: Symbol)
                            (left :: Type -> Type) (right :: Type -> Type) :: Type where
  FieldTypeBranch 'True name left right = FieldType name left
  FieldTypeBranch 'False name left right = FieldType name right

-- | Gives a useful type error when a same-named field has a different type.
type family MatchingField (name :: Symbol) (writes :: Type) (record :: Type) :: Constraint where
  MatchingField name value value = ()
  MatchingField name writes record = TypeError
    ('Text "SubRecord: field " ':<>: 'ShowType name ':<>: 'Text " has type "
      ':<>: 'ShowType writes ':<>: 'Text ", expected " ':<>: 'ShowType record)

-- | Traverses the write product and applies each leaf to its destination selector.
class GSubRecord (writes :: Type -> Type) (record :: Type -> Type) where
  gPatch :: writes p -> record p -> record p
  gSubFields :: Proxy writes -> Proxy record -> [FieldName]

instance GSubRecord U1 record where
  gPatch U1 = id
  gSubFields _ _ = []

instance (GSubRecord left record, GSubRecord right record)
      => GSubRecord (left :*: right) record where
  gPatch (left :*: right) = gPatch right . gPatch left
  gSubFields _ record = gSubFields (Proxy :: Proxy left) record
                     ++ gSubFields (Proxy :: Proxy right) record

instance GSubRecord writes record => GSubRecord (M1 D meta writes) record where
  gPatch (M1 writes) = gPatch writes
  gSubFields _ record = gSubFields (Proxy :: Proxy writes) record

instance GSubRecord writes record
      => GSubRecord (M1 C ('MetaCons name fixity 'True) writes) record where
  gPatch (M1 writes) = gPatch writes
  gSubFields _ record = gSubFields (Proxy :: Proxy writes) record

instance ( KnownSymbol name
         , MatchingField name value (FieldType name record)
         , GSetField name value record )
      => GSubRecord (M1 S ('MetaSel ('Just name) su ss ds) (K1 i value)) record where
  gPatch (M1 (K1 value)) = gSetField @name value
  gSubFields _ _ = [Text.pack (symbolVal (Proxy :: Proxy name))]

-- | Locates one destination selector without changing other product branches.
class GSetField (name :: Symbol) value (record :: Type -> Type) where
  gSetField :: value -> record p -> record p

instance GSetField name value inner => GSetField name value (M1 D meta inner) where
  gSetField value (M1 inner) = M1 (gSetField @name value inner)

instance GSetField name value inner
      => GSetField name value (M1 C ('MetaCons constructor fixity 'True) inner) where
  gSetField value (M1 inner) = M1 (gSetField @name value inner)

instance (GSetBranch (HasField name left) name value left right)
      => GSetField name value (left :*: right) where
  gSetField value = gSetBranch @(HasField name left) @name value

instance GSetField name value (M1 S ('MetaSel ('Just name) su ss ds) (K1 i value)) where
  gSetField value _ = M1 (K1 value)

-- | Routes a field update to the branch selected by its type-level name.
class GSetBranch (inLeft :: Bool) (name :: Symbol) value
                 (left :: Type -> Type) (right :: Type -> Type) where
  gSetBranch :: value -> (left :*: right) p -> (left :*: right) p

instance GSetField name value left => GSetBranch 'True name value left right where
  gSetBranch value (left :*: right) = gSetField @name value left :*: right

instance GSetField name value right => GSetBranch 'False name value left right where
  gSetBranch value (left :*: right) = left :*: gSetField @name value right

-- | Admits a single record constructor with only named selector products.
class GNamedRecord (record :: Type -> Type)

instance GNamedRecord inner => GNamedRecord (M1 D meta inner)

instance GNamedRecord inner
      => GNamedRecord (M1 C ('MetaCons constructor fixity 'True) inner)

-- | An empty constructor has no unnamed fields; in particular, this admits v'NoRecord'.
instance GNamedRecord (M1 C ('MetaCons constructor fixity 'False) U1)

instance (GNamedRecord left, GNamedRecord right) => GNamedRecord (left :*: right)

instance GNamedRecord (M1 S ('MetaSel ('Just name) su ss ds) (K1 i value))

instance GNamedRecord U1

-- | Strictness constraint required of each HKD field
-- (Definition 4.1).
type Leaf x = NFData x

-- | Generic product traversal that normalizes, derives, and describes HKD fields
-- (Definitions 4.3--4.5).
class GRecord view t self (fv :: Type -> Type) (fr :: Type -> Type) where
  -- | Blanks intra-term fields while preserving carry fields (Definition 4.3).
  gNormalize  :: fr p -> fv p -> fv p
  -- | Applies simultaneous end-of-term field updates (Definition 4.4).
  gBoundary   :: fr p
              -> view
              -> t
              -> StdGen
              -> self
              -> fv p
              -> Either EvalError (fv p)
  -- | Derives one named field so declaration order is observable (Definition 4.5).
  gDeriveAt   :: fr p
              -> Maybe FieldName
              -> At
              -> view
              -> t
              -> StdGen
              -> self
              -> fv p
              -> Either EvalError (fv p)
  -- | Reflects lifecycle rules into the validated schedule (Definition 4.3).
  gSchedule   :: Proxy fv -> fr p -> [(FieldName, RuleShape)]

-- | Traverses a genuinely empty record without inventing a field.
instance GRecord view t self U1 U1 where
  gNormalize U1 U1 = U1
  gBoundary U1 _ _ _ _ U1 = Right U1
  gDeriveAt U1 _ _ _ _ _ _ U1 = Right U1
  gSchedule _ U1 = []

-- | Traverses both branches of a generic record product in selector order (Definitions 4.3--4.6).
instance (GRecord view t self af ar, GRecord view t self bf br)
      => GRecord view t self (af :*: bf) (ar :*: br) where
  gNormalize (ar :*: br) (av :*: bv) =
    gNormalize @view @t @self ar av :*: gNormalize @view @t @self br bv
  gBoundary (ar :*: br) view t gen self (av :*: bv) =
    (:*:) <$> gBoundary ar
                        view
                        t
                        gen
                        self
                        av <*> gBoundary br
                                         view
                                         t
                                         gen
                                         self
                                         bv
  gDeriveAt (ar :*: br) target at view t gen self (av :*: bv) =
    (:*:)
      <$> gDeriveAt ar
                    target
                    at
                    view
                    t
                    gen
                    self
                    av
      <*> gDeriveAt br
                    target
                    at
                    view
                    t
                    gen
                    self
                    bv
  gSchedule _ (ar :*: br) = gSchedule @view @t @self (Proxy :: Proxy af) ar
                         <> gSchedule @view @t @self (Proxy :: Proxy bf) br

-- | Passes HKD traversal through generic datatype and constructor metadata (Definitions 4.3--4.6).
instance {-# OVERLAPPABLE #-} GRecord view t self f r
      => GRecord view t self (M1 i c f) (M1 j d r) where
  gNormalize (M1 r) (M1 v) = M1 (gNormalize @view @t @self r v)
  gBoundary (M1 r) view t gen self (M1 v) = M1 <$> gBoundary r
                                                             view
                                                             t
                                                             gen
                                                             self
                                                             v
  gDeriveAt (M1 r) target at view t gen self (M1 v) = M1 <$> gDeriveAt r
                                                                       target
                                                                       at
                                                                       view
                                                                       t
                                                                       gen
                                                                       self
                                                                       v
  gSchedule _ (M1 r) = gSchedule @view @t @self (Proxy :: Proxy f) r

-- | Applies a lifecycle rule at one named generic record selector (Definitions 4.3--4.6).
instance {-# OVERLAPPING #-} (Selector s, Leaf x)
      => GRecord view t self (M1 S s (K1 i x)) (M1 S s (K1 j (Rule view t self x))) where
  gNormalize (M1 (K1 rule)) (M1 (K1 x)) = M1 (K1 (normalizeLeaf rule x))
  gBoundary (M1 (K1 rule)) view t gen self (M1 (K1 x)) =
    M1 . K1 <$> boundaryLeaf rule
                             view
                             t
                             gen
                             self
                             x
  gDeriveAt meta target at view t gen self (M1 (K1 x))
    | target == Just (Text.pack (selName meta)) = M1 . K1 <$> deriveLeaf (unRule meta)
                                                                         at
                                                                         view
                                                                         t
                                                                         gen
                                                                         self
                                                                         x
    | otherwise = Right (M1 (K1 x))
  gSchedule _ meta = [(Text.pack (selName meta), shape (unRule meta))]

-- | Applies term-start blanking or retention to one field value (Definition 4.4).
normalizeLeaf :: Rule view t self x -> x -> x
normalizeLeaf Recompute{ruBlank = x} _ = x
normalizeLeaf StageWritten{ruKeep = Blank, ruBlank = x} _ = x
normalizeLeaf _ x = x

-- | Runs a term-start or term-end lifecycle callback for one field (Definition 4.4).
boundaryLeaf :: Rule view t self x
             -> view
             -> t
             -> StdGen
             -> self
             -> x
             -> Either EvalError x
boundaryLeaf Carry _ _ _ _ x = Right x
boundaryLeaf UpdateEach{ruUpdate = f} view t gen self x = f view
                                                            t
                                                            gen
                                                            self
                                                            x
boundaryLeaf Recompute{ruBlank = x} _ _ _ _ _ = Right x
boundaryLeaf StageWritten{ruKeep = Keep} _ _ _ _ x = Right x
boundaryLeaf StageWritten{ruBlank = x} _ _ _ _ _ = Right x

-- | Runs one field's recomputation callback only at its declared boundary (Definition 4.5).
deriveLeaf :: Rule view t self x
           -> At
           -> view
           -> t
           -> StdGen
           -> self
           -> x
           -> Either EvalError x
deriveLeaf Recompute{ruAt = target, ruDerive = f} at view t gen self x
  | target == at = f view
                     t
                     gen
                     self
  | otherwise    = Right x
deriveLeaf _ _ _ _ _ _ x = Right x

-- | Extracts a field lifecycle rule from its generic selector wrapper (Definition 4.1).
unRule :: M1 S s (K1 i (Rule view t self x)) p -> Rule view t self x
unRule (M1 (K1 r)) = r

-- | Erases callbacks from a lifecycle rule for static schedule validation (Definition 4.3).
shape :: Rule view t self x -> RuleShape
shape Carry = ShCarry
shape UpdateEach{} = ShUpdateEach
shape Recompute{ruAt = at} = ShRecompute at
shape StageWritten{ruKeep = keep} = ShStageWritten keep

-- | Constraint bundle for generic product-only HKD agent records (Definition 4.1).
type AgentRecord view t a =
  ( Generic (a Val), Generic (a (RuleT view t (a Val)))
  , GRecord view t (a Val) (Rep (a Val)) (Rep (a (RuleT view t (a Val))))
  , NFData (a Val) )

-- | Applies term-start blank-or-carry behavior to every agent record field (Definition 4.4).
normalize :: forall view t a k. AgentRecord view t a => RecordSpec view t k a -> a Val -> a Val
normalize spec = to . gNormalize @view @t @(a Val) (from (rsRules spec)) . from

-- | Runs every applicable term-boundary callback over an HKD record (Definition 4.4).
boundary :: forall view t a k. AgentRecord view t a => RecordSpec view t k a
         -> view
         -> t
         -> StdGen
         -> a Val
         -> Either EvalError (a Val)
boundary spec view t gen self = do
  -- Traverse every field rule against the same boundary view and generator coordinate.
  result <- to <$> gBoundary (from (rsRules spec))
                             view
                             t
                             gen
                             self
                             (from self)
  -- Force the complete HKD record before it crosses the evaluator boundary.
  let forced :: a Val
      forced = forceRecord result
  forced `seq` Right forced

-- | Runs all record recomputations scheduled at a specific intra-term boundary (Definition 4.5).
deriveAt :: forall view t a k. AgentRecord view t a => RecordSpec view t k a
         -> At
         -> view
         -> t
         -> StdGen
         -> a Val
         -> Either EvalError (a Val)
deriveAt spec at view t gen initial = do
  -- Apply recomputations sequentially in their declared record order.
  result <- foldM deriveOne initial targets

  -- Force the derived record before making it visible to the next stage.
  let forced :: a Val
      forced = forceRecord result
  forced `seq` Right forced
  where
    targets :: [FieldName]
    targets = [name | (name, ShRecompute target) <- schedule spec, target == at]

    -- Recompute one named field from the record produced by earlier rules.
    deriveOne :: a Val -> FieldName -> Either EvalError (a Val)
    deriveOne self name = to
      <$> gDeriveAt (from (rsRules spec))
                    (Just name)
                    at
                    view
                    t
                    gen
                    self
                    (from self)

-- | Returns field names paired with erased lifecycle-rule shapes (Definition 4.3).
schedule :: forall view t a k. AgentRecord view t a => RecordSpec view t k a
         -> [(FieldName, RuleShape)]
schedule spec = gSchedule @view @t @(a Val) (Proxy :: Proxy (Rep (a Val))) (from (rsRules spec))

-- | Fully evaluates an HKD record before it crosses an evaluator boundary (Law 4.7).
forceRecord :: NFData (a Val) => a Val -> a Val
forceRecord = force

------------------------------------------------------------------
-- * Stage-written rules for a whole record
------------------------------------------------------------------

-- | Builds the rule 'StageWritten' with the field's 'blank' for every field of a rule record:
-- the generic traversal behind 'ExchangeAlgebra.Simulation.Context.stageWrittenAll'. Every field
-- gets the same t'Keep'. A record without fields builds the empty rule record.
class GStageWritten (rules :: Type -> Type) where
  -- | The rule record whose every field is 'StageWritten' with the given t'Keep'.
  gStageWritten :: Keep -> rules p

-- | A record without fields has no rule.
instance GStageWritten U1 where
  gStageWritten _ = U1

-- | Both halves take the same t'Keep'.
instance (GStageWritten left, GStageWritten right) => GStageWritten (left :*: right) where
  gStageWritten keep = gStageWritten keep :*: gStageWritten keep

-- | Metadata does not change the rules.
instance GStageWritten rules => GStageWritten (M1 i c rules) where
  gStageWritten keep = M1 (gStageWritten keep)

-- | One field: written by stages, blank value from 'TermField'.
instance TermField x => GStageWritten (K1 i (Rule view t self x)) where
  gStageWritten keep = K1 (StageWritten keep blank)
