{- |
Module      : ExchangeAlgebra.Journal.Transfer.Rule
Description : Note-preserving transfer and carry entries across notes.

Use a qualified import to distinguish these functions from the Algebra API:

> import qualified ExchangeAlgebra.Journal.Transfer.Rule as Transfer

The additional-entry operations return entries to add to the input journal.
'carryBefore' instead returns the complete journal after replacing selected
notes. Transfer lifts Definition 9 over notes. Read the additional-entry
section before the complete-result section.
-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE ScopedTypeVariables #-}

module ExchangeAlgebra.Journal.Transfer.Rule
    ( -- * Additional entries
      carryEntries
      -- * Complete results
    , carryBefore
      -- * Side totals
    , SideTotals(..)
    , sideTotal
    , CarryError(..)
    , sideTotalsBy
    ) where

import Data.Foldable (foldl')
import qualified Data.HashMap.Strict as Map
import qualified Data.Map.Strict as OrderedMap
import qualified Data.Sequence as Seq
import ExchangeAlgebra.Algebra.Core.Representation ( Alg(Zero)
                                                   , pattern AsMap
                                                   , Pair(HatOne, NotOne, PairSeq)
                                                   , foldMapEntries
                                                   , foldPair
                                                   , foldlHashMapByHash
                                                   , hasHashCollision
                                                   , mkAlgFromMap
                                                   )
import ExchangeAlgebra.Algebra.Core ( Alg( (:@) )
                                    , (.@)
                                    , Redundant((.^))
                                    )
import qualified ExchangeAlgebra.Algebra.Core as Algebra
import ExchangeAlgebra.Algebra.Base.Representation (Hat(..), HatBaseClass(..))
import ExchangeAlgebra.Algebra.Value.Class (HatVal(..), isErrorValue)
import qualified ExchangeAlgebra.Algebra.Value.Class as Value
import ExchangeAlgebra.Journal.Core ( Journal
                                    , Note
                                    , (.|)
                                    , toMap
                                    )
import qualified ExchangeAlgebra.Journal.Core as Journal
import           ExchangeAlgebra.Algebra.Posting (PostSide(..))

-- * Additional entries

-- | Retain the highest-priority input error across notes.
-- In descending priority, failures are 'WildcardSide', 'NonFiniteValue',
-- 'NegativeValue', and 'ResultOutOfRange'. The callers check for HatNot
-- and set 'WildcardSide' before validating the value. 'carryNetEntries'
-- skips zero terms first. 'sideTotalsBy' checks even zero terms.
-- Only after input validation succeeds do the callers check the rounded
-- results for 'ResultOutOfRange'.
validate :: HatVal v => Maybe CarryError -> v -> Maybe CarryError
validate failure value = case valueError value of
    Just Value.NonFiniteValue | failure /= Just WildcardSide -> Just NonFiniteValue
    Just Value.NegativeValue  | Nothing <- failure           -> Just NegativeValue
    _                                                        -> failure

-- | Check a note without projecting keys or adding invalid values.
validatePairs :: HatVal v => Maybe CarryError -> Map.HashMap k (Pair v) -> Maybe CarryError
validatePairs = Map.foldl' (foldPair validate validate)

-- | Buffer consecutive singleton notes in reverse traversal order.
data Nets k v = Nets
    !(Maybe CarryError)        -- ^ Highest-priority input error so far.
    !(Map.HashMap k (Accum v)) -- ^ Exact nets by base for the processed notes.
    ![(k, Accum v)]            -- ^ Pending singleton nets, newest first.

-- | Keep canceling pairs until the representative key and bucket order are settled.
pairNet :: forall v. HatVal v => Pair v -> Maybe (Accum v)
pairNet (HatOne value)
    | isZeroValue value = Nothing
    | otherwise         = Just
                        $ negateAccum
                        $ addAccum value emptyAccum
pairNet (NotOne value)
    | isZeroValue value = Nothing
    | otherwise         = Just (addAccum value emptyAccum)
pairNet (PairSeq hats nots)
    | all isZeroValue hats && all isZeroValue nots = Nothing
    | otherwise                                    = Just (foldl' add negativeHats nots)
  where
    negativeHats :: Accum v
    negativeHats = negateAccum (foldl' add emptyAccum hats)

    -- A decimal zero can otherwise increase the scale of the result.
    add :: Accum v -> v -> Accum v
    add total value
        | isZeroValue value = total
        | otherwise         = addAccum value total

-- | Round selected complete-base nets once and attach the carry note.
-- Each complete base's Not and Hat values are accumulated exactly with the
-- 'HatVal' accumulator. The net is rounded once. Failures are reported as
-- 'CarryError' (see 'carryEntries').
carryNetEntries :: forall n v b. (Note n, HatVal v, HatBaseClass b)
                => n
                -> Journal n v b
                -> Either CarryError (Journal n v b)
carryNetEntries carryNote journal = case Map.foldl' visit initial (toMap journal) of
    Nets (Just failure) _ _     -> Left failure
    Nets Nothing totals pending -> (.| carryNote) <$> build (flush totals pending)
  where
    initial :: Nets (BasePart b) v
    initial = Nets Nothing Map.empty []

    visit :: Nets (BasePart b) v -> Alg v b -> Nets (BasePart b) v
    visit state Zero = state
    visit state@(Nets failure totals pending) (value :@ coordinates)
        | isZeroValue value                  = state
        | hat coordinates == HatNot          = Nets (Just WildcardSide) totals pending
        | Just err <- validate failure value = Nets (Just err) totals pending
        | otherwise                          =
            let key    :: BasePart b
                !key    = base coordinates
                amount :: Accum v
                !amount = signed value coordinates
            in Nets Nothing totals ((key, amount) : pending)
    visit (Nets failure totals pending) (AsMap pairs _) =
        case validatePairs failure pairs of
            Just err -> Nets (Just err) totals pending
            Nothing  -> Nets Nothing (combine newer older) []
      where
        newer :: Map.HashMap (BasePart b) (Accum v)
        newer = Map.mapMaybe pairNet pairs

        older :: Map.HashMap (BasePart b) (Accum v)
        older = flush totals pending

    signed :: v -> b -> Accum v
    signed value coordinates = case hat coordinates of
        Hat -> negateAccum (addAccum value emptyAccum)
        _   -> addAccum value emptyAccum

    flush :: Map.HashMap (BasePart b) (Accum v)
          -> [(BasePart b, Accum v)]
          -> Map.HashMap (BasePart b) (Accum v)
    flush totals []      = totals
    flush totals pending = combine singletons totals
      where
        singletons :: Map.HashMap (BasePart b) (Accum v)
        singletons = Map.fromListWith mergeAccum (reverse pending)

    -- The latest nonzero term supplies the key, so the new map goes on the left.
    combine :: Map.HashMap (BasePart b) (Accum v)
            -> Map.HashMap (BasePart b) (Accum v)
            -> Map.HashMap (BasePart b) (Accum v)
    combine newer older
        | Map.null older = newer
        | otherwise      = Map.unionWith mergeAccum newer older

    build :: Map.HashMap (BasePart b) (Accum v) -> Either CarryError (Alg v b)
    build totals
        -- Collisions can change both the key kept by union and the order read by sigma.
        -- Check before dropping zero nets so this covers every intermediate bucket.
        | hasHashCollision totals = mconcat <$> traverse finish entries
        | outOfRange              = Left ResultOutOfRange
        -- Checked singletons preserve the order of later additions to a sigma result.
        | otherwise               = Right $ case mkAlgFromMap rounded of
            value :@ key -> value .@ key
            result       -> result
      where
        entries :: [(BasePart b, Accum v)]
        entries = OrderedMap.toAscList ordered

        rounded :: Map.HashMap (BasePart b) (Pair v)
        rounded = Map.mapMaybe toPair totals

        toPair :: Accum v -> Maybe (Pair v)
        toPair = roundNet Nothing (nonzero HatOne) (nonzero NotOne)

        outOfRange :: Bool
        outOfRange = any (foldPair recordRangeError recordRangeError False) rounded

        recordRangeError :: Bool -> v -> Bool
        recordRangeError _ value = isErrorValue value

    roundNet :: a
             -> (v -> a)
             -> (v -> a)
             -> Accum v
             -> a
    roundNet zero onHat onNot amount = case signAccum amount of
        Just EQ -> zero
        Just LT -> onHat
                $ roundAccum
                $ negateAccum amount
        _       -> onNot (roundAccum amount)

    nonzero :: (v -> Pair v) -> v -> Maybe (Pair v)
    nonzero side value
        | isZeroValue value = Nothing
        | otherwise         = Just (side value)

    ordered :: OrderedMap.Map (BasePart b) (Accum v)
    ordered = Map.foldl' (foldMapEntries insert) OrderedMap.empty (toMap journal)

    insert :: OrderedMap.Map (BasePart b) (Accum v)
           -> v
           -> b
           -> OrderedMap.Map (BasePart b) (Accum v)
    insert acc value coordinates =
        OrderedMap.insertWith mergeAccum (base coordinates) (signed value coordinates) acc

    finish :: (BasePart b, Accum v) -> Either CarryError (Alg v b)
    finish (key, amount) = roundNet (Right mempty) (posting Hat key) (posting Not key) amount

    posting :: Hat -> BasePart b -> v -> Either CarryError (Alg v b)
    posting side key value
        | isErrorValue value = Left ResultOutOfRange
        | otherwise          = Right (value .@ merge side key)

-- | Generate carry entries while retaining every original posting.
-- Select source notes with the predicate, reverse the Hat or Not side of each
-- selected scalar under its original note, and append one rounded exact net
-- per complete base under the carry note. An exact zero net adds no entry.
-- The net accumulates the selected original scalars exactly with the 'HatVal'
-- accumulator and rounds once per complete base with the value type's
-- 'ExchangeAlgebra.Algebra.Value.Class.roundAccum'; no @bar@ or intermediate
-- rounding is applied.
--
-- Failures return 'Left' with 'CarryError' and no partial journal. Every
-- selected posting is checked before any net is rounded, and the
-- highest-priority failure wins regardless of traversal order:
-- 'WildcardSide' (a selected nonzero HatNot posting), 'NonFiniteValue',
-- 'NegativeValue', then 'ResultOutOfRange' (a rounded net is not finite).
-- A selected raw zero HatNot posting, which ordinary construction never
-- produces, is not reported: it contributes nothing to the net and is
-- omitted from the reversal, since 'revHat' is undefined for HatNot.
--
-- Inputs require concrete Hat or Not sides and finite, non-negative values.
-- Applying the returned entries cancels selected notes mathematically. The
-- net read out by the 'HatVal' accumulator succeeds on the resulting journal,
-- but rounding each gross side can overflow: reversing Not and Hat
-- entries of @2^1023@ at one base makes each side total @2^1024@. For the
-- same reason 'sideTotalsBy' reports 'ResultOutOfRange' on such a journal,
-- because it rounds each side total rather than the net.
--
-- Law: subject: 'carryEntries'. Preconditions: the input meets the side and
-- value contract above and every rounded net is finite.
-- Relation: for each base @b@, the Rational Not-minus-Hat balance obeys
-- @exact_b(j <> e) - exact_b(j) = RN(s_b) - s_b@, where @e@ is the generated
-- journal, @s_b@ is the selected exact net, and @RN@ is one rounding by
-- 'ExchangeAlgebra.Algebra.Value.Class.roundAccum' of the value type (the
-- identity for t'ExchangeAlgebra.Algebra.Value.MoneyDecimal' within its
-- range, nearest-even for Double).
-- Observation: Rational balances of original scalar entries, including zero
-- bases. Tolerance: exact Rational equality. Instances: 'Note' and
-- 'HatBaseClass' with any 'HatVal' value type. For Double, on every input
-- for which the 0.5.x implementation returned 'Right', the results are
-- bit-identical; some inputs it rejected because a side sum left the Double
-- range now succeed, because only the net is rounded.
carryEntries :: forall n v b. (Note n, HatVal v, HatBaseClass b)
             => (n -> Bool)
             -> n
             -> Journal n v b
             -> Either CarryError (Journal n v b)
carryEntries selectedNote carryNote journal = do
    carried <- carryNetEntries carryNote selected
    pure (Journal.map ((.^) . Algebra.filter reversible) selected <> carried)
  where
    selected = Journal.filterWithNote (\note _ -> selectedNote note) journal

    reversible :: Alg v b -> Bool
    reversible (value :@ coordinates) =
        not (isZeroValue value && hat coordinates == HatNot)
    reversible _ = True

-- * Complete results

-- | Replace selected notes with one rounded exact net per complete base.
-- Other entries retain their notes, bases, sides, and values. Entries already
-- under the carry note remain when that note is not selected. This returns
-- the entire resulting journal: selected audit entries are discarded, rather
-- than retained with cancellation entries. Positive nets become Not entries,
-- negative nets become Hat entries, and exact zero nets add nothing.
--
-- For selected entries @S@, unselected entries @U@, and rounded carried
-- entries @Q@, this function constructs @U <> Q@ directly. Its result has
-- the same nonzero scalar-entry multiset as adding 'carryEntries' to the
-- original journal and then forgetting notes selected by the predicate.
-- This decomposition requires @not (selectedNote carryNote)@, concrete Hat
-- or Not sides, finite non-negative values, and successful exact aggregation.
-- It does not claim equality for zero entries, empty notes, or sequence order.
-- Existing entries under the carry note remain and are not netted again.
-- When @selectedNote carryNote@ is true, this function still carries as
-- described, but the decomposition does not hold because forgetting the
-- selected notes would also remove @Q@. Selected nonzero HatNot entries lie
-- outside the contract.
--
-- The selected net is accumulated exactly and rounded once per complete base,
-- with the same 'CarryError' failures as 'carryEntries'. Structurally, 'carryEntries' resembles
-- 'ExchangeAlgebra.Algebra.Transfer.collapseNetEntries': both generate
-- reversals and moved nets. The latter uses @bar@ after rewriting and has a
-- different numeric contract. Expected complexity: O(e + k) for e selected
-- scalars and k distinct selected bases, plus filtering and merging. The bound
-- assumes that few bases share a hash: merging two notes that each hold c bases
-- with the same hash takes O(c^2) comparisons.
-- Law: subject: 'carryBefore'. Preconditions: the decomposition conditions
-- above. Relation: the nonzero scalar-entry multiset equals that obtained
-- from @forgetNotes p (j <> e)@ for @Right e = carryEntries p n j@.
-- Observation: nonzero scalar-entry multiset. Tolerance: exact.
-- Instances: 'Note' and 'HatBaseClass' with any 'HatVal' value type.
carryBefore :: (Note n, HatVal v, HatBaseClass b)
            => (n -> Bool)
            -> n
            -> Journal n v b
            -> Either CarryError (Journal n v b)
carryBefore selectedNote carryNote journal = do
    carried <- carryNetEntries carryNote selected
    pure (retained <> carried)
  where
    selected = Journal.filterWithNote (\note _ -> selectedNote note) journal
    retained = Journal.filterWithNote (\note _ -> not (selectedNote note)) journal

-- * Side totals

-- | Pre-cancellation totals for one key. An absent side has positive zero.
data SideTotals = SideTotals
    { notTotal :: !Double -- ^ The Not sum, rounded once to nearest even.
    , hatTotal :: !Double -- ^ The Hat sum, rounded once to nearest even.
    } deriving (Eq, Show)

-- | Select a pre-cancellation total by posting side.
sideTotal :: PostSide -> SideTotals -> Double
sideTotal HatSide = hatTotal
sideTotal NotSide = notTotal

-- | Failures of 'carryEntries', 'carryBefore', and 'sideTotalsBy', in
-- descending priority. For these functions, this replaces the 0.5.x
-- ExactSumError (removed in 0.6.0.0).
data CarryError
    = WildcardSide   -- ^ A posting uses HatNot, including a retained zero posting.
    | NonFiniteValue -- ^ A posting is NaN or infinite.
    | NegativeValue  -- ^ A posting has a negative value.
    | ResultOutOfRange -- ^ A rounded side total or net is not finite.
    deriving (Eq, Show)

-- | Accumulate one side without retaining its source postings.
data SideAccum = SideAccum !(Accum Double)

-- | Keep Not and Hat independent until both sides have been rounded.
data SideAccums = SideAccums !SideAccum !SideAccum

emptySide :: SideAccum
emptySide = SideAccum emptyAccum

addSideValue :: Double -> SideAccum -> SideAccum
addSideValue value (SideAccum total) = SideAccum (addAccum value total)

roundSide :: SideAccum -> Either CarryError Double
roundSide (SideAccum total)
    | isInfinite value = Left ResultOutOfRange
    | value == 0       = Right 0
    | otherwise        = Right value
  where
    value = roundAccum total

-- | Force each update before visiting the next note.
data SideScan k = SideScan
    !(Maybe CarryError)             -- ^ Highest-priority input error so far.
    !(OrderedMap.Map k SideAccums)  -- ^ Exact Not and Hat sums by projected key.

-- | Sum every posting by a key derived from its 'BasePart', without netting
-- Hat against Not or combining source postings. Each side is the exact sum of
-- its finite, non-negative input values rounded once to nearest-even Double.
-- Results, including zero, have a positive sign. The empty journal gives an
-- empty map; a key with one side absent has positive zero for that side.
-- Reordering postings, regrouping @(.+)@, or reassigning notes leaves each
-- output's bits unchanged. Every posting is validated independently of the
-- accumulator. The highest-priority failure wins regardless of traversal:
-- 'WildcardSide', 'NonFiniteValue', 'NegativeValue', then 'ResultOutOfRange'.
-- A finite rounded total succeeds even if its exact sum exceeds the largest
-- finite Double; for example, maximum finite plus the least subnormal rounds
-- back to maximum finite. No partial map is returned on failure.
-- A raw zero @(:@)@ posting is inspected, including HatNot; ordinary algebra
-- construction discards zero postings before they reach this function.
-- Expected complexity: O(e + p log(k + 1)) for e entries, p distinct
-- note and base pairs, and k keys, with one rounding per side and key.
--
-- Law: subject: 'sideTotalsBy'. Preconditions: all postings have concrete
-- sides and finite, non-negative values, and all rounded side sums are finite.
-- Relation: each output side equals nearest-even rounding of the Rational sum
-- of that key's postings on that side, before Hat/Not cancellation.
-- Observation: Double bits for each key and side. Tolerance: bit-identical.
-- Instances: 'Note' and 'HatBaseClass' with Double values and ordered keys.
sideTotalsBy :: forall n b k. (Note n, HatBaseClass b, Ord k)
             => (BasePart b -> k)
             -> Journal n Double b
             -> Either CarryError (OrderedMap.Map k SideTotals)
sideTotalsBy keyOf journal = case Map.foldl' scan initial (toMap journal) of
    SideScan (Just failure) _ -> Left failure
    SideScan Nothing totals   -> traverse finish totals
  where
    initial :: SideScan k
    initial = SideScan Nothing OrderedMap.empty

    scan :: SideScan k -> Alg Double b -> SideScan k
    scan state Zero = state
    scan (SideScan failure totals) (value :@ coordinates)
        | hat coordinates == HatNot          = SideScan (Just WildcardSide) totals
        | Just err <- validate failure value = SideScan (Just err) totals
        | otherwise                          = SideScan Nothing (update totals key addSingle)
      where
        key :: BasePart b
        key = base coordinates

        addSingle :: SideAccums -> SideAccums
        addSingle (SideAccums notSide hatSide) = case hat coordinates of
            Hat -> SideAccums notSide (addSideValue value hatSide)
            _   -> SideAccums (addSideValue value notSide) hatSide
    scan (SideScan failure totals) (AsMap pairs _) =
        case validatePairs failure pairs of
            Just err -> SideScan (Just err) totals
            -- Equal projected keys keep the first representative in this traversal.
            Nothing  -> SideScan Nothing (foldlHashMapByHash visit totals pairs)

    visit :: OrderedMap.Map k SideAccums -> BasePart b -> Pair Double -> OrderedMap.Map k SideAccums
    visit totals key pair
        | foldPair keepIfZero keepIfZero True pair = totals
        | otherwise                                = update totals key (add pair)

    keepIfZero :: Bool -> Double -> Bool
    keepIfZero previous value = previous && value == 0

    update :: OrderedMap.Map k SideAccums
           -> BasePart b
           -> (SideAccums -> SideAccums)
           -> OrderedMap.Map k SideAccums
    update totals key adjust = OrderedMap.alter (Just . adjust . start) (keyOf key) totals

    start :: Maybe SideAccums -> SideAccums
    start = maybe (SideAccums emptySide emptySide) id

    add :: Pair Double -> SideAccums -> SideAccums
    add (HatOne value) (SideAccums notSide hatSide)      =
        SideAccums notSide (addSideValue value hatSide)
    add (NotOne value) (SideAccums notSide hatSide)      =
        SideAccums (addSideValue value notSide) hatSide
    add (PairSeq hats nots) (SideAccums notSide hatSide) =
        SideAccums (sumSide notSide nots) (sumSide hatSide hats)
      where
        sumSide :: SideAccum -> Seq.Seq Double -> SideAccum
        sumSide = foldl' (flip addSideValue)

    finish :: SideAccums -> Either CarryError SideTotals
    finish (SideAccums notSide hatSide) =
        SideTotals <$> roundSide notSide <*> roundSide hatSide
