{-# LANGUAGE CPP #-}
#if defined(aarch64_HOST_ARCH)
-- Constructor specialization (-fspec-constr, which -O2 adds) enlarges the copies of 'balanceBy'
-- until some of their conditional branches span more than 1 MiB, the limit on AArch64. GHC can
-- then emit a branch that the assembler rejects (GHC issue 28213). -O1 does not use the option.
{-# OPTIONS_GHC -fno-spec-constr #-}
#endif
{-# LANGUAGE ScopedTypeVariables        #-}
{-# LANGUAGE MultiParamTypeClasses      #-}
{-# LANGUAGE InstanceSigs               #-}
{-# LANGUAGE TypeSynonymInstances       #-}
{-# LANGUAGE DeriveDataTypeable         #-}
{-# LANGUAGE OverloadedStrings          #-}
{-# LANGUAGE FlexibleInstances          #-}
{-# LANGUAGE FlexibleContexts           #-}
{-# LANGUAGE TypeOperators              #-}
{-# LANGUAGE BangPatterns               #-}
{-# LANGUAGE PatternGuards              #-}
{-# LANGUAGE InstanceSigs               #-}
{-# LANGUAGE TypeFamilies               #-}
{-# LANGUAGE RankNTypes                 #-}
{-# LANGUAGE GADTs                      #-}
{-# LANGUAGE UndecidableInstances       #-}
{-# LANGUAGE StrictData                 #-}
{-# LANGUAGE Strict                     #-}
{-# LANGUAGE PatternSynonyms            #-}
{-# LANGUAGE ViewPatterns               #-}
{-# LANGUAGE OverloadedStrings          #-}
-- | Generic exchange algebra representation and operations.
module ExchangeAlgebra.Algebra.Core.Representation
    ( Redundant(..)
    , Pair( HatOne
          , NotOne
          , PairSeq
          , Pair
          , _hatSide
          , _notSide
          )
    , Alg(.., Single)
    , AxisIndex(..)
    , materialize
    , pattern AsMap
    , buildPostings, normPostings, barPostings, normBarPostings
    , checkedNonzero, withPostingBar
    , sigmaMap
    , columnarBatches
    , columnarCounts
    , normAccum
    , finishNotes
    , appendNote
    , foldColumnGroups
    , foldPreparedGroups
    , foldMapEntries
    , pattern (:@)
    , _val
    , _hatBase
    , DMap
    , mkPair
    , pairView
    , pairNull
    , foldPair
    , mapPair
    , hatPair
    , filterPair
    , pairSums
    , pairStates
    , comparePairSides
    , nullPair
    , pairAppend
    , pairUnion
    , hasHashCollision
    , foldlHashMapByHash
    , foldrHashMapByHash
    , linerFromMap
    , isZero
    , singleton
    , (.@)
    , (<@)
    , union
    , insert
    , unions
    , mergeAlgMap
    , mergeAlgMapIfNonZero
    , unionsMerge
    , foldPairs
    , foldPairsWith
    , netPairState
    , hasNonfiniteState
    , postNetStates
    , vals
    , bases
    , fromList
    , sigma
    , sigma2When
    , sigmaFromMap
    , toList
    , foldEntries
    , toASCList
    , map
    , mapPosting
    , mapMaybePosting
    , filter
    , mapBasePart
    , extendBy
    , proj
    , choosePairByHat
    , projExactMap
    , projWildMap
    , mkAlgFromMap
    , singlePairToAlg
    , projNetNorm
    , projectedNetState
    , foldProjectedNorm
    , foldProjectedState
    , barNormPair
    , balanceBy
    , balanceMapBy
    , netPairMapBy
    , foldEntriesToMap
    , decBy
    , postFromNetBy

    -- * Test support
    , BarRoute(..)
    , barWithRoute
    ) where

import ExchangeAlgebra.Algebra.Base.Representation
import ExchangeAlgebra.Algebra.Element.Representation (Element(..), HasElementKeys(..), ElementKey(..), CountUnit(..), ( .# ), matchesQuery)
import ExchangeAlgebra.Algebra.Value (MoneyDouble, MoneyDecimal)
import ExchangeAlgebra.Algebra.Value.Class

import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import Control.Monad (unless, when)
import Control.Monad.ST (ST, runST)
import Data.Bits ((.&.), (.|.), complement, countLeadingZeros, shiftL, unsafeShiftR)
import Data.Coerce (coerce)
import Data.Type.Coercion (Coercion(..))
import qualified Data.Vector as BV
import qualified ExchangeAlgebra.Algebra.Value.Accum as F
import Data.STRef (newSTRef, readSTRef, writeSTRef)
import qualified Data.Vector.Mutable as MV
import qualified Data.Vector.Strict as V
import qualified Data.Vector.Unboxed.Mutable as UM
import qualified Data.List as L (foldl', sort, sortOn, any, filter)
import Prelude hiding (map, head, filter, tail, traverse, mapM)
import Data.Hashable (Hashable, hash)
import qualified Data.HashMap.Strict as Map
import qualified Data.Map.Strict as M
import qualified Data.Foldable as Foldable (foldl', foldr)
import qualified Data.Sequence as Seq
import Data.Sequence (Seq)
import qualified Data.Maybe as Maybe
import Control.DeepSeq
import GHC.Stack (HasCallStack)
import GHC.Exts (oneShot)
import qualified Data.Binary as Binary

-- | State of a collision check in hash map traversal order.
data HashScan
    = NoHash
    | PreviousHash {-# UNPACK #-} !Int
    | CollisionFound

-- | Check adjacent hashes before choosing the fold.
-- Keys with the same hash are adjacent in 'Map.HashMap' traversal order.
{-# INLINE hasHashCollision #-}
hasHashCollision :: Hashable k => Map.HashMap k v -> Bool
hasHashCollision entries = case Map.foldlWithKey' step NoHash entries of
    CollisionFound -> True
    _              -> False
  where
    step CollisionFound _ _ = CollisionFound
    step NoHash key _ = PreviousHash (hash key)
    step (PreviousHash previous) key _
        | current == previous = CollisionFound
        | otherwise           = PreviousHash current
      where
        current = hash key

-- | The pending entry and any other entries with the same hash.
data HashRun k v
    = EmptyRun                       -- ^ No entry has been read yet.
    | HashRun !Int !k v [(k, v)]      -- ^ The list is allocated only for collisions.

-- | Fold in 'Map.HashMap' traversal order, sorting keys with the same hash
-- by 'Ord'. Equal maps therefore yield the same sequence of entries. Hashes
-- can vary across @hashable@ versions and machines, so the order among keys
-- with different hashes can vary across those environments.
-- After checking adjacent hashes, maps with distinct hashes use
-- 'Map.foldrWithKey'. Maps with a collision sort each run of equal-hash keys.
{-# INLINE foldrHashMapByHash #-}
foldrHashMapByHash :: (Hashable k, Ord k) => (k -> v -> a -> a) -> a -> Map.HashMap k v -> a
foldrHashMapByHash combine ~initial entries
    | hasHashCollision entries = foldrHashMapCollisions combine initial entries
    | otherwise               = Map.foldrWithKey combine initial entries

-- | Buffer and sort equal-hash runs in a map with collisions.
{-# INLINE foldrHashMapCollisions #-}
foldrHashMapCollisions :: (Hashable k, Ord k) => (k -> v -> a -> a) -> a -> Map.HashMap k v -> a
foldrHashMapCollisions combine ~initial entries = Map.foldrWithKey step finish entries EmptyRun
  where
    step key value ~next = oneShot $ \pending ->
        let !keyHash = hash key
        in case pending of
            EmptyRun -> next (HashRun keyHash key value [])
            HashRun previousHash firstKey firstValue collisions
                | keyHash == previousHash ->
                    next (HashRun previousHash firstKey firstValue ((key, value) : collisions))
                | otherwise ->
                    emit firstKey firstValue collisions (next (HashRun keyHash key value []))

    finish EmptyRun = initial
    finish (HashRun _ firstKey firstValue collisions) =
        emit firstKey firstValue collisions initial

    emit key value [] ~rest = combine key value rest
    emit key value collisions ~rest =
        foldr (\(entryKey, entryValue) -> combine entryKey entryValue) rest
            (L.sortOn fst ((key, value) : collisions))

-- | Strict left fold in the traversal order of 'foldrHashMapByHash'.
-- Maps with distinct hashes use @Map.foldlWithKey'@ after the collision check.
{-# INLINE foldlHashMapByHash #-}
foldlHashMapByHash :: (Hashable k, Ord k) => (a -> k -> v -> a) -> a -> Map.HashMap k v -> a
foldlHashMapByHash combine initial entries
    | hasHashCollision entries = foldrHashMapCollisions step id entries initial
    | otherwise               = Map.foldlWithKey' combine initial entries
  where
    step key value ~next = oneShot $ \ !acc -> next $! combine acc key value

-- * Algebra
------------------------------------------------------------
------------------------------------------------------------------
-- ** Definition of Redundancy (subclassing this makes a redundant algebra)
------------------------------------------------------------------

-- | Type class for Redundant Algebra.
-- Provides fundamental exchange algebra operations: hat, bar, norm, scalar multiplication, and compress.
--
--  Redundant ⊃ Exchange
--
-- hat calculation
-- >>> (.^) (10.@Not:<Yen .+ 10.@Hat:<Dollar)
-- 10.00:@Hat:<Yen .+ 10.00:@Not:<Dollar
--
-- bar calculation
-- >>> x = 10.@Not:<Yen .+ 10.@Hat:<Dollar
-- >>> y = 5.@Hat:<Yen .+ 5.@Not:<Dollar
-- >>> (.-) $ x .+ y
-- 5.00:@Not:<Yen .+ 5.00:@Hat:<Dollar
--
-- norm calculation
-- >>> norm $ 10.@Not:<Yen .+ 10.@Hat:<Dollar
-- 20.0
--
-- (.*) calculation
-- >>> (.*) 5 $ 10.@Not:<Yen .+ 10.@Hat:<Dollar
-- 50.00:@Not:<Yen .+ 50.00:@Hat:<Dollar
--
-- compress calculation
-- >>> compress $ 10.@Not:<Yen .+ 5.@Hat:<Yen .+ 3.@Not:<Yen
-- 5.00:@Hat:<Yen .+ 13.00:@Not:<Yen
--
-- == Redundant-algebra axioms (Akagi 2026, Appendix A, Definition 6)
--
-- The operations above satisfy the following /axioms/ (the paper states five;
-- they are verified as QuickCheck properties in @test\/Spec.hs@, see
-- @axiomProperties@). Axioms 4 and 5 require exact arithmetic, including
-- intermediate products and sums; floating-point readouts can round differently:
--
--   1. Hat involution:        @(.^) ((.^) x) = x@
--   2. Scalar multiplication of a term:   @a '.*' (v ':@' b) = (a*v) ':@' b@
--   3. Scalar distribution:    @a '.*' (x '.+' y) = (a '.*' x) '.+' (a '.*' y)@
--   4. Norm homogeneity:       @'norm' (a '.*' x) = a * 'norm' x@  (for @a >= 0@)
--   5. Norm additivity:        @'norm' (x '.+' y) = 'norm' x + 'norm' y@
--
-- For axiom 4 with Double, take @a = 10@ and two Not postings of 0.1 and
-- 0.2 on one base: @norm (a .* x)@ is 3, but @a * norm x@ is
-- 3.0000000000000004. For axiom 5, let @T = 2^53@, let @x@ contain
-- Not T and Not 1 on one base, and let @y@ contain Not 1 on another:
-- @norm (x .+ y)@ is T+2, but @norm x + norm y@ is T.
--
-- Derived lemmas (also property-tested): @'bar'@ idempotence
-- (@'bar' ('bar' x) = 'bar' x@), 'Zero' identity, and associativity of @('.+')@.
-- For each base and each side, @('.+')@ retains the terms in left-to-right
-- order. 'fromList', 'sigma', and 'unionsMerge' follow the input order.
-- 'toList' preserves this order. 'Eq', @Binary@, and the sequential sums in
-- 'barWithin' can observe it. 'Show' displays sorted terms. For finite terms,
-- 'norm', 'bar', and balance are order-independent.

class (HatVal n, HatBaseClass b, Monoid (a n b)) =>  Redundant a n b where
    -- | Hat operation. Flips Hat/Not on all terms.
    -- Complexity: O(1) for singleton, O(n) for Liner (n is the number of base keys)
    (.^) :: a n b -> a n b

    -- | Bar operation. For each full base, sums the Hat side and the Not side
    -- exactly in the value type's 'Accum', rounds the exact difference once
    -- (to nearest, ties to even) and keeps it on the winning side; the base
    -- disappears only when the exact sums are equal. The result does not depend
    -- on construction order. A base holding a non-finite posting is kept as is.
    -- (0.6.0.0: the 0.5.x sequential sum with a tolerance is 'barWithin'.)
    -- Complexity: O(n) (n is the number of base keys)
    (.-) :: a n b -> a n b

    -- | Alias for bar operation. Identical to @(.-)@.
    -- On a ledger that retains complete bases, @norm . bar@ cancels only within each full
    -- base. Use 'balanceMapBy' or 'netPairMapBy' for net amounts by group.
    bar :: a n b -> a n b
    bar = (.-)

    -- | The 0.5.x 'bar': sequential side totals, and the two sides cancel when
    -- their difference is within the tolerance. Bits may differ from 0.5.x
    -- because the summation order follows the internal representation.
    -- @barWithin defaultTolerance@ reproduces the 0.5.x values.
    -- Complexity: O(n)
    --
    -- Both tolerance fields must be non-negative. Zero and positive infinity
    -- are valid. A negative field or NaN raises an 'error', even for empty or
    -- single-term inputs.
    barWithin :: Tolerance n -> a n b -> a n b

    -- | Aggregates values on the same base. Sums while preserving the Hat/Not distinction.
    -- Each side's exact sum is rounded once; the sides do not cancel. Because each
    -- side is rounded separately, the net amount of a base may change and cannot
    -- be recovered afterwards: with @T = 2^53@, @Not T, Not 1, Hat T@ has exact
    -- net 1, but 'compress' rounds the Not side to @T@, so a later 'bar' is zero.
    -- Complexity: O(n) (n is the number of base keys)
    compress :: a n b -> a n b

    -- | Addition in the redundant algebra. Alias for the Monoid @<>@ operation.
    -- Complexity: O(union cost)
    (.+) :: a n b -> a n b -> a n b

    -- | Scalar multiplication. Multiplies the value of every term by a scalar.
    -- Fixity @infixr 7@: it binds more tightly than the sums '(.+)' and '(<>)',
    -- so @2 .* x .+ y@ and @2 .* x <> y@ scale only @x@, and @2 .* 3 .* x@ is
    -- @2 .* (3 .* x)@. It also binds more tightly than '(.@)', so write
    -- @2 .* (10 .@ b)@.
    -- Complexity: O(1) for singleton, O(n) for Liner
    (.*) :: n -> a n b -> a n b

    -- | Norm. Sum of the values of all terms (both Hat and Not sides), i.e. the
    -- homomorphism from the algebra into the value domain @n@ (Akagi 2026,
    -- Appendix A, Definition 6). On exact values it is /additive/:
    -- @norm (x '.+' y) = norm x + norm y@ (axiom 5), and /homogeneous/:
    -- @norm (a '.*' x) = a * norm x@ for @a >= 0@ (axiom 4). The implementation
    -- sums the postings exactly and rounds once, so for floating-point types the
    -- two sides of these equations can differ in the last bit (the right-hand
    -- side adds two rounded values). Because it sums both sides it does not cancel Hat
    -- against Not. Before rounding, @norm ('bar' x) <= norm x@ because bar
    -- discards the canceled part. This inequality also holds for exact value
    -- types. It need not hold after floating-point rounding: with T = 2^53,
    -- Not T and Not 3 on one base and Not 2 on another give norm x = T+4, whereas
    -- norm (bar x) = T+6.
    -- On a ledger that retains complete bases, @norm ('bar' x)@ does not cancel across
    -- different bases. Use 'balanceMapBy' or 'netPairMapBy' to read each
    -- group's net amount.
    --
    -- >>> norm (100.@Not:<Yen .+ 50.@Not:<Euro :: Alg Double (HatBase CountUnit))
    -- 150.0
    --
    -- Complexity: O(n) (n is the number of base keys)
    norm :: a n b -> n

    -- | Addition in an Applicative context.
    -- Complexity: O(union cost)
    {-# INLINE (<+) #-}
    (<+) :: (Applicative f) => f (a n b) -> f (a n b) -> f (a n b)
    (<+) x y = (.+) <$> x <*> y


infixr 7 .^
infixr 7 .*
infixr 2 .-
infixr 3 .+
infixr 3 <+

------------------------------------------------------------
-- | Sequences of values on the Hat and Not sides of one base.
data Pair v
    = HatOne ~v
    | NotOne ~v
    | PairSeq !(Seq v) !(Seq v)
    deriving (Eq)

-- | Normalize the representation without evaluating the values.
-- Invariant: 'PairSeq' never holds exactly one posting in total.
mkPair :: Seq v -> Seq v -> Pair v
{-# INLINE mkPair #-}
mkPair hs ns = case (Seq.length hs, Seq.length ns) of
    (1, 0) -> case Seq.viewl hs of
        h Seq.:< _ -> HatOne h
        _ -> PairSeq hs ns
    (0, 1) -> case Seq.viewl ns of
        n Seq.:< _ -> NotOne n
        _ -> PairSeq hs ns
    _ -> PairSeq hs ns

-- | Compatibility view. Singleton sides allocate a sequence only on this path.
pairView :: Pair v -> (Seq v, Seq v)
{-# INLINE pairView #-}
pairView (HatOne v) = (Seq.singleton v, Seq.empty)
pairView (NotOne v) = (Seq.empty, Seq.singleton v)
pairView (PairSeq hs ns) = (hs, ns)

-- | Construct, match, select, or update the two ordered sides of a pair.
pattern Pair :: Seq v -> Seq v -> Pair v
pattern Pair {_hatSide, _notSide} <- (pairView -> (_hatSide, _notSide))
  where Pair hs ns = mkPair hs ns
{-# COMPLETE Pair #-}

-- | Test for an empty pair without allocating singleton sequences.
pairNull :: Pair v -> Bool
{-# INLINE pairNull #-}
pairNull (HatOne _) = False
pairNull (NotOne _) = False
pairNull (PairSeq hs ns) = Seq.null hs && Seq.null ns

-- | Fold Hat entries followed by Not entries, preserving each side's order.
foldPair :: (a -> v -> a)
         -> (a -> v -> a)
         -> a
         -> Pair v
         -> a
{-# INLINE foldPair #-}
foldPair fh _ z (HatOne v) = fh z v
foldPair _ fn z (NotOne v) = fn z v
foldPair fh fn z (PairSeq hs ns) = Foldable.foldl' fn (Foldable.foldl' fh z hs) ns

-- | Map values without evaluating singleton payloads or changing their order.
mapPair :: (v -> w) -> Pair v -> Pair w
{-# INLINE mapPair #-}
mapPair f (HatOne v) = HatOne (f v)
mapPair f (NotOne v) = NotOne (f v)
mapPair f (PairSeq hs ns) = mkPair (fmap f hs) (fmap f ns)

-- | Exchange the two sides without changing the order within either side.
hatPair :: Pair v -> Pair v
{-# INLINE hatPair #-}
hatPair (HatOne v) = NotOne v
hatPair (NotOne v) = HatOne v
hatPair (PairSeq hs ns) = mkPair ns hs

-- | Keep selected entries, preserving side order and normalizing the shape.
filterPair :: (v -> Bool) -> (v -> Bool) -> Pair v -> Pair v
{-# INLINE filterPair #-}
filterPair fh _ p@(HatOne v) = if fh v then p else nullPair
filterPair _ fn p@(NotOne v) = if fn v then p else nullPair
filterPair fh fn (PairSeq hs ns) = mkPair (Seq.filter fh hs) (Seq.filter fn ns)

-- | Sequential side totals, including the initial addition to zero.
pairSums :: Num v => Pair v -> (v, v)
{-# INLINE pairSums #-}
pairSums (HatOne v) = (0 + v, 0)
pairSums (NotOne v) = (0, 0 + v)
pairSums (PairSeq hs ns) = (Foldable.foldl' (+) 0 hs, Foldable.foldl' (+) 0 ns)

-- | Exact side totals, kept separate until the caller chooses a readout.
pairStates :: HatVal v => Pair v -> (Accum v, Accum v)
{-# INLINE pairStates #-}
pairStates (HatOne v) = (addAccum v emptyAccum, emptyAccum)
pairStates (NotOne v) = (emptyAccum, addAccum v emptyAccum)
pairStates (PairSeq hs ns) =
    ( Foldable.foldl' (flip addAccum) emptyAccum hs
    , Foldable.foldl' (flip addAccum) emptyAccum ns
    )

instance (Binary.Binary v) => Binary.Binary (Pair v) where
    {-# INLINABLE put #-}
    {-# INLINABLE get #-}
    put (HatOne v) = Binary.put (1 :: Int) >> Binary.put v >> Binary.put (0 :: Int)
    put (NotOne v) = Binary.put (0 :: Int) >> Binary.put (1 :: Int) >> Binary.put v
    put (PairSeq hs ns) = do
        Binary.put (Seq.length hs :: Int)
        Foldable.foldr (\x k -> Binary.put x >> k) (pure ()) hs
        Binary.put (Seq.length ns :: Int)
        Foldable.foldr (\x k -> Binary.put x >> k) (pure ()) ns
    get = do
        hsLen <- Binary.get :: Binary.Get Int
        case hsLen of
            1 -> do
                h     <- Binary.get
                nsLen <- Binary.get :: Binary.Get Int
                if nsLen <= 0
                    then pure (HatOne h)
                    else mkPair (Seq.singleton h) <$> go nsLen Seq.empty
            _ | hsLen <= 0 -> do
                nsLen <- Binary.get :: Binary.Get Int
                if nsLen == 1
                    then do
                        n <- Binary.get
                        pure (NotOne n)
                    else mkPair Seq.empty <$> go nsLen Seq.empty
              | otherwise -> do
                hs    <- go hsLen Seq.empty
                nsLen <- Binary.get :: Binary.Get Int
                ns    <- go nsLen Seq.empty
                pure (mkPair hs ns)
      where
        go :: Binary.Binary a => Int -> Seq a -> Binary.Get (Seq a)
        go n !acc
            | n <= 0 = pure acc
            | otherwise = do
                x <- Binary.get
                go (n - 1) (acc Seq.|> x)


instance (HatVal v) => Ord (Pair v) where
    {-# INLINE compare #-}
    compare first second =
        compare (key first) (key second) <> comparePairSides first second
      where
        -- Hat minus Not; classification uses the state, never rounded overflow.
        key pair = case exactAccum state of
            Just value -> (1 :: Int, value)
            Nothing -> case signAccum state of
                Just LT -> (0, 0)
                Just GT -> (2, 0)
                _       -> (3, 0)
          where
            state = negateAccum (netPairState pair)

    (<) x y | compare x y == LT = True
            | otherwise         = False

    (>) x y | compare x y == GT = True
            | otherwise         = False

    (<=) x y | compare x y == LT   = True
             | compare x y == EQ   = True
             | otherwise           = False

    (>=) x y | compare x y == GT = True
             | compare x y == EQ = True
             | otherwise         = False

    max x y | x >= y    = x
            | otherwise = y

    min x y | x <= y    = x
            | otherwise = y

-- | Compare Hat sequences first and Not sequences second, as in the old record.
comparePairSides :: forall v. Ord v => Pair v -> Pair v -> Ordering
{-# INLINE comparePairSides #-}
comparePairSides x y = compareHat x y <> compareNot x y
  where
    compareHat :: Pair v -> Pair v -> Ordering
    compareHat (HatOne a) (HatOne b) = compare a b
    compareHat (HatOne _) (NotOne _) = GT
    compareHat (NotOne _) (HatOne _) = LT
    compareHat (NotOne _) (NotOne _) = EQ
    compareHat (HatOne a) (PairSeq hs _) = oneSeq a hs
    compareHat (PairSeq hs _) (HatOne b) = seqOne hs b
    compareHat (NotOne _) (PairSeq hs _) = if Seq.null hs then EQ else LT
    compareHat (PairSeq hs _) (NotOne _) = if Seq.null hs then EQ else GT
    compareHat (PairSeq hs _) (PairSeq ks _) = compare hs ks
    compareNot :: Pair v -> Pair v -> Ordering
    compareNot (NotOne a) (NotOne b) = compare a b
    compareNot (NotOne _) (HatOne _) = GT
    compareNot (HatOne _) (NotOne _) = LT
    compareNot (HatOne _) (HatOne _) = EQ
    compareNot (NotOne a) (PairSeq _ ns) = oneSeq a ns
    compareNot (PairSeq _ ns) (NotOne b) = seqOne ns b
    compareNot (HatOne _) (PairSeq _ ns) = if Seq.null ns then EQ else LT
    compareNot (PairSeq _ ns) (HatOne _) = if Seq.null ns then EQ else GT
    compareNot (PairSeq _ ns) (PairSeq _ ms) = compare ns ms
    oneSeq :: v -> Seq v -> Ordering
    oneSeq a xs = case Seq.viewl xs of
        Seq.EmptyL -> GT
        b Seq.:< rest -> compare a b <> if Seq.null rest then EQ else LT
    seqOne :: Seq v -> v -> Ordering
    seqOne xs b = case Seq.viewl xs of
        Seq.EmptyL -> LT
        a Seq.:< rest -> compare a b <> if Seq.null rest then EQ else GT

{-# INLINE nullPair #-}
-- | Complexity: O(1)
nullPair :: Pair v
nullPair = mkPair Seq.empty Seq.empty

{-# INLINE pairAppend #-}
-- | Complexity: O(log(min(h1,h2)) + log(min(n1,n2)))
-- where h1/h2 and n1/n2 are the lengths of the appended 'Seq's on each side.
pairAppend :: Pair v -> Pair v -> Pair v
pairAppend (HatOne a) (HatOne b) = mkPair (Seq.fromList [a, b]) Seq.empty
pairAppend (NotOne a) (NotOne b) = mkPair Seq.empty (Seq.fromList [a, b])
pairAppend (HatOne a) (NotOne b) = mkPair (Seq.singleton a) (Seq.singleton b)
pairAppend (NotOne a) (HatOne b) = mkPair (Seq.singleton b) (Seq.singleton a)
pairAppend (HatOne a) (PairSeq hs ns) = mkPair (a Seq.<| hs) ns
pairAppend (NotOne a) (PairSeq hs ns) = mkPair hs (a Seq.<| ns)
pairAppend (PairSeq hs ns) (HatOne a) = mkPair (hs Seq.|> a) ns
pairAppend (PairSeq hs ns) (NotOne a) = mkPair hs (ns Seq.|> a)
pairAppend (PairSeq hs ns) (PairSeq ks ms) = mkPair (hs Seq.>< ks) (ns Seq.>< ms)

{-# INLINE pairUnion #-}
-- | Set-style merge of two single-base projection results.
--
-- Used by the multi-pattern 'proj'/'projNetNorm' paths where a query list is
-- treated as a /set/: when several queries select the same posting (duplicate
-- bases, or an exact base overlapping a wildcard query), the selected sides
-- come from the /same/ underlying t'Pair' in @_realg@, so the per-side
-- sequences are identical. Taking each side from whichever operand supplies it
-- (and keeping a single copy) therefore unions the selections without double
-- counting. Contrast @pairAppend@, which concatenates and would duplicate.
--
-- For each side, keep the left sequence when it is nonempty, including when
-- both patterns select that side. Otherwise take the right sequence.
--
-- Complexity: O(1).
pairUnion :: Pair v -> Pair v -> Pair v
pairUnion p@(HatOne _) (HatOne _) = p
pairUnion p@(NotOne _) (NotOne _) = p
pairUnion (HatOne a) (NotOne b) = mkPair (Seq.singleton a) (Seq.singleton b)
pairUnion (NotOne a) (HatOne b) = mkPair (Seq.singleton b) (Seq.singleton a)
pairUnion p@(HatOne a) (PairSeq _ ns)
    | Seq.null ns = p
    | otherwise = mkPair (Seq.singleton a) ns
pairUnion p@(NotOne a) (PairSeq hs _)
    | Seq.null hs = p
    | otherwise = mkPair hs (Seq.singleton a)
pairUnion p@(PairSeq hs ns) (HatOne a)
    | Seq.null hs = mkPair (Seq.singleton a) ns
    | otherwise = p
pairUnion p@(PairSeq hs ns) (NotOne a)
    | Seq.null ns = mkPair hs (Seq.singleton a)
    | otherwise = p
pairUnion (PairSeq hs ns) (PairSeq ks ms) =
    mkPair (if Seq.null hs then ks else hs) (if Seq.null ns then ms else ns)

-- | A member of the redundant algebra. 'Zero' represents zero, @(:@)@
-- represents one term with a value and hat base, and 'Liner' stores multiple
-- terms in a HashMap-based representation.
--
-- __Invariants (do not hand-construct @Liner@).__ No posting has a zero value,
-- and no @Pair@ has both sides empty. For each component position and key,
-- @_axisIndex@ stores the number of matching bases and those bases in
-- @_realg@ traversal order. Wildcard projections rely on this invariant.
-- 'linerFromMap' derives each position independently from the same map.
-- Build terms with '(.@)' and combine them with 'fromList'.
--
-- __Construction boundary (0.6).__ The singleton constructor is the internal
-- 'Single'. Public modules export the one-way pattern synonym '(:@)' instead,
-- so outside "ExchangeAlgebra.Algebra.Internal" a singleton can be matched
-- (@v :@ b@, and the selectors '_val' and '_hatBase') but not built or
-- record-updated: build with '(.@)', which checks the value and the side.
data  Alg v b where
        Zero  :: Alg v b
        RawSingle :: !v -> !b -> Alg v b
        Checked :: !v -> !b -> Alg v b
        Liner :: { _realg       :: !(Map.HashMap (BasePart b) (Pair v))
                 , _axisIndex   :: ~(AxisIndex (BasePart b))
                 } ->  Alg v b

        Small :: (HatVal v, HatBaseClass b) => !C.Association -> !(V.Vector (C.Term v b)) -> Alg v b
        Blocks :: (HatVal v, HatBaseClass b) => !(Part v b) -> Alg v b

-- | The public match accepts both singleton origins. Construction through
-- the internal constructor retains its unchecked semantics.
pattern Single :: v -> b -> Alg v b
pattern Single v b <- (singleTerm -> Just (C.Term v b))
  where
    Single v b = RawSingle v b

-- | Read either singleton constructor through the shared pattern.
singleTerm :: Alg v b -> Maybe (C.Term v b)
singleTerm (RawSingle v b) = Just (C.Term v b)
singleTerm (Checked v b) = Just (C.Term v b)
singleTerm _ = Nothing

-- | Consecutive terms from one batch or from adjacent individual updates.
data Part v b = Packed !(C.Batch v (BasePart b))
              | Short !C.Association !(V.Vector (C.Term v b))
              | Loose !(IndexedPairs v (BasePart b))
              | Joined !(Part v b) !(Part v b)
              | Updated !(Part v b) !(IndexedPairs v (BasePart b))
                        !(IndexedPairs v (BasePart b)) !(Seq (BasePart b))

-- | The map and its index have the same lifetime, including inside a journal
-- concatenation. Rebuilding an edge invalidates only that edge's index.
data IndexedPairs v bp = IndexedPairs !(Map.HashMap bp (Pair v)) ~(AxisIndex bp)

indexed :: HasElementKeys bp => Map.HashMap bp (Pair v) -> IndexedPairs v bp
indexed m = IndexedPairs m (axisIndexFor m)

foldParts :: (a -> C.Batch v (BasePart b) -> a)
          -> (a -> V.Vector (C.Term v b) -> a)
          -> (a -> IndexedPairs v (BasePart b) -> a)
          -> a -> Part v b -> a
foldParts packed short loose = go
  where
    go acc (Packed batch) = packed acc batch
    go acc (Short _ terms) = short acc terms
    go acc (Loose m) = loose acc m
    go acc (Joined left right) = go (go acc left) right
    go acc (Updated parent before after _) = loose (go (loose acc before) parent) after

-- | Preserve the base index and both update boundaries when reversing sides.
reversePart :: HatBaseClass b => Part v b -> Part v b
reversePart (Packed batch) = Packed (C.reverseBatch batch)
reversePart (Short origin terms) = Short origin (V.map reverseTerm terms)
reversePart (Loose pairs) = Loose (reversePairs pairs)
reversePart (Joined left right) = Joined (reversePart left) (reversePart right)
reversePart (Updated parent before after keys) =
    Updated (reversePart parent) (reversePairs before) (reversePairs after) keys

reverseTerm :: HatBaseClass b => C.Term v b -> C.Term v b
reverseTerm (C.Term v b) = C.Term v (revHat b)

reversePairs :: IndexedPairs v bp -> IndexedPairs v bp
reversePairs (IndexedPairs m ~ix) = IndexedPairs (Map.map hatPair m) ix

-- | Test helper for checking which batches share storage.
columnarBatches :: Alg v b -> [C.Batch v (BasePart b)]
columnarBatches (Blocks parts) = reverse (foldParts (flip (:)) const const [] parts)
columnarBatches _ = []

-- | A compatibility view for operations defined on complete base pairs.
-- No derived map or index is retained by the small or packed member.
pattern AsMap :: Map.HashMap (BasePart b) (Pair v) -> AxisIndex (BasePart b) -> Alg v b
pattern AsMap entries index <- (materialize -> Liner entries index)
{-# COMPLETE Zero, (:@), AsMap #-}

-- | Build a transient map for operations defined in terms of complete pairs.
materialize :: Alg v b -> Alg v b
materialize (Small origin terms) = linerFromMap (shortMapWith pairAppend sidePair origin terms)
materialize (Blocks parts) = linerFromMap (restoreParts id pairAppend sidePair parts)
materialize other = other

sidePair :: Hat -> v -> Pair v
sidePair Hat = HatOne
sidePair _ = NotOne

-- | Replay the original map operations. The payload can be an ordered pair
-- of posting sequences, or only the two exact side totals when a caller's
-- supplementary coordinates require choosing the native key representative.
restoreParts :: HatBaseClass b
             => (Map.HashMap (BasePart b) (Pair v) -> Map.HashMap (BasePart b) p)
             -> (p -> p -> p) -> (Hat -> v -> p) -> Part v b -> Map.HashMap (BasePart b) p
restoreParts fromPairs append make = restorePartsWith (restoreBatch append make) fromPairs append make

restorePartsWith :: HatBaseClass b
                 => (C.Batch v (BasePart b) -> Map.HashMap (BasePart b) p)
                 -> (Map.HashMap (BasePart b) (Pair v) -> Map.HashMap (BasePart b) p)
                 -> (p -> p -> p) -> (Hat -> v -> p) -> Part v b -> Map.HashMap (BasePart b) p
restorePartsWith packed fromPairs append make = restore
  where
    restore (Loose (IndexedPairs m _)) = fromPairs m
    restore (Short origin terms) = shortMapWith append make origin terms
    restore (Packed batch) = packed batch
    restore (Joined left right) = Map.unionWith append (restore left) (restore right)
    restore (Updated parent (IndexedPairs before _) (IndexedPairs after _) keys) =
        let prefix = fromPairs before
            suffix = fromPairs after
            update m key =
                let withPrefix = maybe m (\p -> Map.insertWith append key p m) (Map.lookup key prefix)
                in maybe withPrefix (\p -> Map.insertWith (flip append) key p withPrefix) (Map.lookup key suffix)
        in Foldable.foldl' update (restore parent) keys

restoreBatch :: (Hashable bp, Eq bp) => (p -> p -> p) -> (Hat -> v -> p)
             -> C.Batch v bp -> Map.HashMap bp p
restoreBatch append make = C.foldRows addRow Map.empty
  where
    addRow m (Just C.Leaf) _ term = case term 0 of
        (h, bp, v) -> Map.insertWith (flip append) bp (make h v) m
    addRow m origin width term = Map.unionWith append m (rowMapWith append make origin width term)

-- A one-position dictionary has one observable representative per group.
-- Reordering distinct hashes preserves native traversal. A hash collision
-- still needs the original insertion order within its collision bucket.
summarizeBatch :: HasElementKeys bp => (s -> v -> s) -> s -> (Hat -> s -> p)
               -> (p -> p -> p) -> C.Batch v bp -> Map.HashMap bp p
summarizeBatch add zero finish combine batch
    | C.canonicalPosition batch && not (hasHashCollision groups) = groups
    | otherwise = restoreBatch combine (\side v -> finish side (add zero v)) batch
  where
    ~groups = C.foldPreparedGroups C.LocalGroups Nothing (\_ bp -> Just bp) add zero
        (\m side bp s -> Map.insert bp (finish side s) m) Map.empty batch

shortMapWith :: HatBaseClass b => (p -> p -> p) -> (Hat -> v -> p)
             -> C.Association -> V.Vector (C.Term v b) -> Map.HashMap (BasePart b) p
shortMapWith append make (C.Join C.Leaf C.Leaf) terms =
    case (terms V.! 0, terms V.! 1) of
        (C.Term v b, C.Term w c) ->
            let pair value key = make (if isHat key then Hat else Not) value
            in Map.insertWith append (base b) (pair v b) (Map.singleton (base c) (pair w c))
shortMapWith append make origin terms = rowMapWith append make (Just origin) (V.length terms) term
  where
    term i = case terms V.! i of
        C.Term v b -> (if isHat b then Hat else Not, base b, v)

-- | Distinguish singleton insertion from a union of two maps in collision buckets.
data Operand bp p = One !bp !p | Many !(Map.HashMap bp p)

rowMapWith :: (Eq bp, Hashable bp)
           => (p -> p -> p) -> (Hat -> v -> p)
           -> Maybe C.Association -> Int -> (Int -> (Hat, bp, v)) -> Map.HashMap bp p
rowMapWith append make Nothing width term = go 0 Map.empty
  where
    go i !acc
        | i == width = acc
        | otherwise = case term i of
            (h, bp, v) -> go (i + 1) (Map.insertWith (flip append) bp (make h v) acc)
rowMapWith append make (Just tree) _ term = case snd (replay 0 tree) of
    One bp p -> Map.singleton bp p
    Many m -> m
  where
    replay i C.Leaf = case term i of
        (h, bp, v) -> (i + 1, One bp (make h v))
    replay i (C.Join left right) =
        let (j, x) = replay i left
            (k, y) = replay j right
        in (k, combine x y)
    combine (One b p) (One c q) = Many (Map.insertWith append b p (Map.singleton c q))
    combine (One b p) (Many m) = Many (Map.insertWith append b p m)
    combine (Many m) (One c q) = Many (Map.insertWith (flip append) c q m)
    combine (Many m) (Many n) = Many (Map.unionWith append m n)

-- | Serialize an algebra in the 0.5 wire layout (tag 0 = 'Zero', tag 1 =
-- one posting, tag 2 = the per-base map with each t'Pair' in sequence order).
-- Tag 2 writes blocks in 'Map.HashMap' traversal order, with equal-hash keys
-- sorted by 'Ord'. Within one environment, equal algebras with the same
-- tag have identical byte sequences when their component encoders agree
-- on equal values. Equal algebras can have different byte sequences across
-- versions of @hashable@ or when one is a singleton and the other a one-term
-- map. Compare decoded values for equality.
--
-- Decoding is a construction boundary, like '.@': it fails on a value for
-- which 'valueError' is 'Just' (negative or non-finite), on a tag-1 posting
-- whose base side is 'HatNot', and on a repeated base key in tag 2. The checks
-- run before zero values are dropped, and a dropped key still counts as a
-- repeat. Zero values are then dropped as '.@' and '.+' drop them: a tag-1
-- zero decodes to 'Zero', zero entries leave their t'Pair' sequence with the
-- remaining order unchanged, an empty side or base disappears, and an empty
-- tag 2 decodes to 'Zero'. A standalone base value is not checked here, so a
-- 'HatNot' pattern still decodes. For every algebra built from Hat or Not
-- bases with valid values through the public constructors,
-- @decode . encode@ is the identity under structural equality, including the
-- order of each base's sequence.
instance forall v b. ( HatBaseClass b
                     , HatVal v
                     , Binary.Binary v
                     , Binary.Binary b
                     , Binary.Binary (BasePart b)
                     ) => Binary.Binary (Alg v b) where
    {-# INLINABLE put #-}
    {-# INLINABLE get #-}
    put Zero = Binary.put (0 :: Int)
    put (v :@ b) = do
        Binary.put (1 :: Int)
        Binary.put v
        Binary.put b
    put (AsMap m _) = do
        Binary.put (2 :: Int)
        Binary.put (Map.size m :: Int)
        foldrHashMapByHash
            (\bp p k -> Binary.put bp >> Binary.put p >> k)
            (pure ())
            m

    get = do
        tag <- Binary.get :: Binary.Get Int
        case tag of
            0 -> pure Zero
            1 -> do
                value <- Binary.get
                basis <- Binary.get
                case valueError value of
                    Just message -> fail ("Alg: " ++ show message)
                    Nothing
                        | hat basis == HatNot -> fail "Alg: HatNot posting"
                        | isZeroValue value   -> pure Zero
                        | otherwise           -> pure (value `Single` basis)
            2 -> do
                count <- Binary.get :: Binary.Get Int
                pairs <- go count Map.empty
                let nonempty = Map.filter
                        (not . pairNull) pairs
                pure $ if Map.null nonempty then Zero else linerFromMap nonempty
            _ -> fail ("Alg: unknown tag " ++ show tag)
      where
        go :: Int
           -> Map.HashMap (BasePart b) (Pair v)
           -> Binary.Get (Map.HashMap (BasePart b) (Pair v))
        go remaining !acc
            | remaining <= 0 = pure acc
            | otherwise = do
                basis   <- Binary.get
                decoded <- Binary.get
                if Map.member basis acc
                    then fail "Alg: repeated base key"
                    else do
                        let check :: v -> Binary.Get ()
                            check value = case valueError value of
                                Just message -> fail ("Alg: " ++ show message)
                                Nothing      -> pure ()
                        case decoded of
                            HatOne value -> check value
                            NotOne value -> check value
                            PairSeq hs ns -> mapM_ check hs >> mapM_ check ns
                        let pair = filterPair (not . isZeroValue) (not . isZeroValue) decoded
                        go (remaining - 1) (Map.insert basis pair acc)

-- | The function that divided the bases, and one lazy map per position. Positions
-- beyond every base have an empty map. The instances of 'HasElementKeys' overlap, so
-- a query can use another function. The maps then serve the query only if both
-- functions divide it into the same components.
data AxisIndex bp = AxisIndex (bp -> [ElementKey]) [Map.HashMap ElementKey (Int, [bp])]

{-# INLINE linerFromMap #-}
-- | Attach a fresh index to this map. Looking up a position for the first
-- time scans all bases, skipping bases that lack that component. Each
-- bucket shares its keys with the map and follows the map's traversal order.
linerFromMap :: HatBaseClass b => Map.HashMap (BasePart b) (Pair v) -> Alg v b
linerFromMap m = Liner m (axisIndexFor m)

axisIndexFor :: HasElementKeys bp => Map.HashMap bp p -> AxisIndex bp
axisIndexFor m = AxisIndex toElementKeys [buildAxis position | position <- [0 ..]]
  where
    buildAxis position = Map.map forward (Map.foldlWithKey' collect Map.empty m)
      where
        collect buckets bp _ = case drop position (toElementKeys bp) of
            []      -> buckets
            key : _ -> Map.alter (prepend bp) key buckets

    prepend bp Nothing = Just (1, [bp])
    prepend bp (Just (count, basesRev)) =
        let !count' = count + 1
        in Just (count', bp : basesRev)

    forward (count, basesRev) =
        let !ordered = reverse basesRev
        in (count, ordered)

-- | Tests whether the member of the redundant algebra is zero (empty).
--
-- Complexity: O(1)
isZero :: Alg v b -> Bool
isZero Zero = True
isZero _    = False

-- | Each input produces a finite row in encounter order. Keep the sequence
-- within each base and side, with no guarantee about order across bases or
-- labels of equal keys. A multi-term row uses one temporary vector.
{-# INLINE buildPostings #-}
buildPostings :: (HatVal v, HatBaseClass b) => [a] -> (a -> [(v,b)]) -> Alg v b
buildPostings xs generate = case rows xs of
    C.End () -> Zero
    C.Scalar (h,k,v) (C.End ()) -> Single v (merge h k)
    C.Scalar term rest -> pack (Just C.Leaf) (V.singleton term) rest
    C.Row origin terms rest -> pack origin terms rest
  where
    pack origin terms rest = Blocks (Packed (fst (C.buildBatch origin terms rest)))
    rows [] = C.End ()
    rows (x:more) = case generate x of
        [] -> rows more
        [(v,b)] | checkedNonzero v b -> C.Scalar (entry v b) (rows more)
                | otherwise -> rows more
        terms -> case [(entry v b) | (v,b) <- terms, checkedNonzero v b] of
            [] -> rows more
            [term] -> C.Scalar term (rows more)
            valid -> C.Row Nothing (V.fromList valid) (rows more)
    entry v b = let !h = hat b
                    !k = base b
                in (h,k,v)

-- | Fold generated postings without retaining a ledger or rounding per row.
{-# INLINE foldPostings #-}
foldPostings :: (HatVal v, HatBaseClass b)
             => (s -> Hat -> BasePart b -> v -> s) -> s -> [a] -> (a -> [(v,b)]) -> s
foldPostings step start xs generate = L.foldl' row start xs
  where
    row acc x = L.foldl' consume acc (generate x)
    consume acc (v,b)
        | checkedNonzero v b = step acc (hat b) (base b) v
        | otherwise = acc

-- | Sum generated amounts before cancellation. The generator supplies zero
-- or more (amount, basis) pairs per input. Each pair has the checks of
-- '(.@)'. Zero amounts are skipped. No posting history is retained.
{-# INLINE normPostings #-}
normPostings :: (HatVal v, HatBaseClass b) => [a] -> (a -> [(v,b)]) -> v
normPostings xs generate = roundAccum $
    foldPostings (\acc _ _ v -> addAccum v acc) emptyAccum xs generate

-- | Explicit bar over checked rows. Look ahead only far enough to preserve
-- the observable singleton shape. Feed all other terms to the same mutable
-- residual table as columnar bar. No per-row rounding or implicit netting.
{-# INLINABLE barPostings #-}
barPostings :: (HatVal v, HatBaseClass b) => [a] -> (a -> [(v,b)]) -> Alg v b
barPostings = reducePostings (\() _ -> ()) () (\() residual -> residual)

-- | Compute the gross norm and the explicitly cancelled algebra in one
-- traversal. Both results are computed together. Use 'normPostings' or
-- 'barPostings' when only one is needed. The norm includes both sides
-- even when they cancel completely. Only the residuals retain bases.
{-# INLINABLE normBarPostings #-}
normBarPostings :: (HatVal v, HatBaseClass b) => [a] -> (a -> [(v,b)]) -> (v, Alg v b)
normBarPostings = reducePostings (flip addAccum) emptyAccum finish
  where
    finish total residual = let !gross = roundAccum total in (gross, residual)

-- The unit accumulator in barPostings avoids doing any gross arithmetic.
{-# INLINE reducePostings #-}
reducePostings :: (HatVal v, HatBaseClass b)
               => (t -> v -> t) -> t -> (t -> Alg v b -> r)
               -> [a] -> (a -> [(v,b)]) -> r
reducePostings step initial done xs generate =
    case [(v,b) | x <- xs, (v,b) <- generate x, checkedNonzero v b] of
        [] -> done initial Zero
        [(v,b)] -> done (step initial v) (Single v b)
        terms -> runST $ foldGenerated done $ \push ->
            let consume !total [] = pure total
                consume !total ((v,b):rest) = do
                    push v b
                    consume (step total v) rest
            in consume initial terms

-- | Consume checked, nonzero postings in the caller's ST thread.  Only
-- the first posting can require special treatment: a singleton keeps its
-- original decimal scale and representation.  Never replay an effect.
{-# INLINE withPostingBar #-}
withPostingBar :: (HatVal v, HatBaseClass b)
               => ((v -> b -> ST s ()) -> ST s t) -> ST s (t, Alg v b)
withPostingBar feed = foldGenerated finish $ \push -> do
    seen <- newSTRef NoPosting
    result <- feed $ \v b -> do
        state <- readSTRef seen
        case state of
            NoPosting -> writeSTRef seen (FirstPosting v b)
            FirstPosting first key -> do
                writeSTRef seen ManyPostings
                push first key
                push v b
            ManyPostings -> push v b
    state <- readSTRef seen
    pure (result, state)
  where
    finish (result, FirstPosting v b) _ = (result, Single v b)
    finish (result, _) remainder = (result, remainder)

data PostingCount v b = NoPosting | FirstPosting !v !b | ManyPostings

{-# INLINE foldGenerated #-}
foldGenerated :: (HatVal v, HatBaseClass b)
              => (t -> Alg v b -> r) -> ((v -> b -> ST s ()) -> ST s t) -> ST s r
foldGenerated done feed = foldBarGroups emit [] (\t route used pairs -> done t (finish route used pairs))
    (GeneratedTerms feed)
  where
    -- The table already has one slot per base. Preserve first encounter
    -- order among survivors, without hashing every base a second time.
    finish _ _ [] = Zero
    finish _ _ reversed
        | V.any invalid terms = linerFromMap (V.foldl' add Map.empty terms)
        | otherwise = Blocks (Packed (C.buildResidualBatch terms))
      where
        terms = V.reverse (V.fromList reversed)
        invalid (_,_,v) = isErrorValue v
        -- A finite sum can overflow when rounded. Keep this exceptional
        -- result in the same representation as ordinary bar.
        add m (h,k,v) = Map.insert k (sidePair h v) m
    emit acc key amount = case signAccum amount of
        Just EQ -> acc
        Just LT -> keep Hat (roundAccum (negateAccum amount))
        _       -> keep Not (roundAccum amount)
      where
        keep side v | isZeroValue v = acc
                    | otherwise = (side,key,v) : acc

{-# INLINE singleton #-}
-- | The checked singleton behind '(.@)'; see its contract.
--
-- Complexity: O(1)
singleton :: (HatVal v, HatBaseClass b) => v -> b -> Alg v b
singleton v b | checkedNonzero v b = Checked v b
              | otherwise = Zero

{-# INLINE checkedNonzero #-}
checkedNonzero :: (HatVal v, HatBaseClass b) => v -> b -> Bool
checkedNonzero v b
              | hat b == HatNot = error $ "errorValue at (.@): HatNot side val: "
                               ++ show v ++ show ":@" ++ show b
              | isZeroValue v = False
              | Just reason <- valueError v = error $ "errorValue at (.@): "
                               ++ show reason ++ " val: " ++ show v
                               ++ show ":@"
                               ++ show b
              | otherwise = True

{-# INLINE (.@) #-}
-- | Smart constructor that builds a term from a value and a hat base.
-- This is the public construction boundary for a posting.
--
-- Contract (0.6): the side of @b@ must be v'Hat' or 'Not'. A base whose side is
-- the wildcard 'HatNot' is rejected with 'error', checked before the zero
-- short-cut (so @0 .@ HatNot :< Cash@ also fails): 'HatNot' is a query
-- pattern, not a side a posting can have. Then a zero value gives 'Zero', and
-- a value for which 'valueError' is 'Just' (negative or non-finite) is
-- rejected with 'error'. Otherwise the result is the singleton @v :@ b@.
-- Values supplied by callbacks that rebuild postings (for example
-- 'mapMaybePosting') are subject to the same precondition.
--
-- Complexity: O(1)
(.@) :: (HatVal n, HatBaseClass b) => n -> b -> Alg n b
(.@) v b = singleton v b

-- | Constructs a term in an Applicative context. Lifted version of @(.@)@.
--
-- Complexity: O(1) + Applicative effects
(<@) :: (HatVal n, Applicative f, HatBaseClass b)
     => f n  -> b -> f (Alg n b)
(<@) v b = (.@) <$> v <*> (pure b)


-- | Match a singleton: @v :@ b@ is the posting of value @v@ on base @b@.
-- One-way: it matches and gives the record selectors '_val' and '_hatBase'
-- (partial, as before: they fail on 'Zero' and on a multi-posting value), but
-- it does not build. Build with '(.@)'. Library code that needs the unchecked
-- constructor uses the internal 'Single'.
pattern (:@) :: v -> b -> Alg v b
pattern (:@) {_val, _hatBase} <- Single _val _hatBase

{-# COMPLETE Zero, (:@), Liner, Small, Blocks #-}

infixr 6 :@
infixr 6 `Single`
infixr 6 .@
infixr 6 <@

-- NOTE: the former top-level @showV@ (which hard-wired @RealFloat@ via
-- @fromFloatDigits@) has been replaced by the per-instance 'showValue' method of
-- 'HatVal', so that exact value types can render themselves. The 'Show' instance
-- of 'Alg' below now calls 'showValue'. The @Double@/@MoneyDouble@ 'showValue'
-- implementations reproduce the old formatting byte-for-byte.

-- | Compare the members of the redundant algebra. A 'Single' and a one-term
-- 'Liner' are equal when their hat bases and values match. Equality also
-- compares the order of values on each Hat and Not side of a base.
instance (HatVal v, HatBaseClass b) => Eq (Alg v b) where
    (==) Zero Zero = True
    (==) Zero _    = False
    (==) _    Zero = False
    (==) (v1:@b1) (v2:@b2) = (v1 == v2) && (b1 == b2)
    (==) (AsMap m1 _) (AsMap m2 _) = m1 == m2
    (==) single@(_ :@ _) (AsMap entries _) =
        maybe False (single ==) (singleFromMap entries)
    (==) (AsMap entries _) single@(_ :@ _) =
        maybe False (== single) (singleFromMap entries)
    (/=) x y = not (x == y)

-- | Order 'Zero' first, one-term members next, and members with multiple
-- terms last. Compare one-term members by hat base and then by value.
-- Compare the remaining members by their maps, including the per-side
-- order of values. For lawful bases and values, @compare x y == EQ@
-- exactly when @x == y@.
instance forall v b. (HatVal v, HatBaseClass b) => Ord (Alg v b) where
    {-# INLINE compare #-}
    compare Zero Zero = EQ
    compare Zero _ = LT
    compare _ Zero = GT

    compare left right = case (asSingle left, asSingle right) of
        (v1 :@ b1, v2 :@ b2)
            | b1 == b2  -> compare v1 v2
            | b1 > b2   -> GT
            | otherwise -> LT
        (_ :@ _, AsMap _ _) -> LT
        (AsMap _ _, _ :@ _) -> GT
        (AsMap m1 _, AsMap m2 _) -> compare m1 m2
        (Zero, Zero) -> EQ
        (Zero, _)    -> LT
        (_, Zero)    -> GT
      where
        asSingle :: Alg v b -> Alg v b
        asSingle algebra@(AsMap entries _) =
            Maybe.fromMaybe algebra (singleFromMap entries)
        asSingle algebra = algebra

    (<) x y | compare x y == LT = True
            | otherwise         = False

    (>) x y | compare x y == GT = True
            | otherwise         = False

    (<=) x y | compare x y == LT   = True
             | compare x y == EQ   = True
             | otherwise           = False

    (>=) x y | compare x y == GT = True
             | compare x y == EQ = True
             | otherwise         = False

    max x y | x >= y    = x
            | otherwise = y

    min x y | x <= y    = x
            | otherwise = y

-- | Read a one-term map as a singleton by inspecting at most two map entries.
{-# INLINE singleFromMap #-}
singleFromMap :: (HatVal v, HatBaseClass b)
              => Map.HashMap (BasePart b) (Pair v)
              -> Maybe (Alg v b)
singleFromMap entries = case Map.toList entries of
    [(basePart, pair)] -> singlePairToAlg basePart pair
    _                 -> Nothing

instance (HatVal v, HatBaseClass b) => Show (Alg v b) where
    show Zero       = "0"
    show (v:@b)     = (showValue v) ++ ":@" ++ show b
    show xs = let ls = toASCList xs
            in  go ls
        where
            go []     = "0"
            go [y]    = show y
            go (y:ys) = show y ++ " .+ " ++ go ys


instance NFData (Alg v b) where
    rnf Zero      = Zero `seq` ()
    rnf (v:@b)    = v `seq` b `seq` ()
    rnf (Small _ terms) = V.foldl' (\() (C.Term v b) -> v `seq` b `seq` ()) () terms
    rnf (Blocks parts) = foldParts forceBatch (V.foldl' (\() (C.Term v b) -> v `seq` b `seq` ())) forceMap () parts
      where
        forceBatch () = C.foldBatch (\() h b v -> h `seq` b `seq` v `seq` ()) ()
        forceMap () (IndexedPairs m _) = Map.foldrWithKey (\k v acc -> k `seq` v `seq` acc) () m
    rnf (Liner m _) = Map.foldrWithKey (\k v acc -> k `seq` v `seq` acc) () m
------------------------------------------------------------------
-- Semigroup
------------------------------------------------------------------

instance  (HatVal n, HatBaseClass b) => Semigroup (Alg n b) where
    {-# INLINE (<>) #-}
    -- | Associative law ;convert to right join
    (<>)  = union



-- | Combine two algebras, appending the right-hand values on each base and side.
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Hat:<Yen .+ 2.@Not:<Amount :: Test
-- >>> union x y
-- 1.00:@Hat:<Yen .+ 2.00:@Hat:<Yen .+ 1.00:@Not:<Amount .+ 2.00:@Not:<Amount
{-# INLINE union #-}
-- | Complexity:
--   - adding a single term uses one map update.
--   - merging two maps takes O(n + m) for n and m distinct bases.
--   The result builds its index positions on demand.
union :: (HatVal n, HatBaseClass b) =>  Alg n b -> Alg n b -> Alg n b
union Zero x  = x
union x Zero  = x
union (Blocks left) (Blocks right) = Blocks (Joined left right)
union (Blocks left) right = Blocks (addEdge False right left)
union left (Blocks right) = Blocks (addEdge True left right)
union (Small a left) (Small b right)
    | V.length left + V.length right <= C.maxRowWidth =
        Small (C.Join a b) (left V.++ right)
union (Small a terms) (Checked v b)
    | V.length terms < C.maxRowWidth = Small (C.Join a C.Leaf) (V.snoc terms (C.Term v b))
union (Checked v b) (Small a terms)
    | V.length terms < C.maxRowWidth = Small (C.Join C.Leaf a) (V.cons (C.Term v b) terms)
union (Checked v b) (Checked w c) =
    Small (C.Join C.Leaf C.Leaf) (V.fromList [C.Term v b, C.Term w c])
union left right = mapUnion (materialize left) (materialize right)

-- | Both operands have already taken the compatibility view.
mapUnion :: (HatVal v, HatBaseClass b) => Alg v b -> Alg v b -> Alg v b
mapUnion Zero x = x
mapUnion x Zero = x
mapUnion (v1 :@ b1) (v2 :@ b2)
    | isZeroValue v1 = if isZeroValue v2 then Zero else Single v2 b2
    | otherwise = insert b2 v2 (Single v1 b1)
mapUnion x@(AsMap m _) (v :@ b)
    | isZeroValue v = x
    | otherwise = insertLiner (flip pairAppend) b v m
mapUnion (v :@ b) x = insert b v x
mapUnion (AsMap m1 _) (AsMap m2 _) = linerFromMap (Map.unionWith pairAppend m1 m2)

-- | Consecutive singleton insertions share two maps. Remember the first
-- insertion of each touched key so transient maps reproduce collision order,
-- even when callers alternate between the two ends.
addEdge :: (HatBaseClass b, HatVal v) => Bool -> Alg v b -> Part v b -> Part v b
addEdge front (v :@ b) parts
    | isZeroValue v = parts
    | otherwise = case parts of
        Updated parent before@(IndexedPairs l _) after@(IndexedPairs r _) keys
            | Map.member key l || Map.member key r ->
                -- A repeated insertion may replace the native key's observable
                -- supplementary coordinates. Keep its position in that case.
                if C.hasSupplementaryCoordinates key then fresh else remember parent before after keys
            | otherwise -> remember parent before after (keys Seq.|> key)
        _ -> fresh
  where
    key = base b
    ~pair = if isHat b then HatOne v else NotOne v
    ~fresh = remember parts (indexed Map.empty) (indexed Map.empty) (Seq.singleton key)
    remember parent left@(IndexedPairs before _) right@(IndexedPairs after _) keys
        | front = Updated parent (indexed (Map.insertWith pairAppend key pair before)) right keys
        | otherwise = Updated parent left (indexed (Map.insertWith (flip pairAppend) key pair after)) keys
addEdge front alg parts =
    let other = notePart alg
    in if front then Joined other parts else Joined parts other

-- | Preserve the existing index of a map operand and the order of a short sum.
notePart :: (HatBaseClass b, HatVal v) => Alg v b -> Part v b
notePart (Blocks parts) = parts
notePart (Small tree terms) = Short tree terms
notePart (Liner m ~idx) = Loose (IndexedPairs m idx)
notePart a = Loose (indexed (mergeAlgMap Map.empty a))

-- | Concatenate in journal traversal order. Normalize stored empty and
-- singleton maps and drop zero-valued singleton notes at the boundary.
appendNote :: (HatBaseClass b, HatVal v) => Alg v b -> Alg v b -> Alg v b
appendNote acc Zero = acc
appendNote acc (v :@ b)
    | isZeroValue v = acc
    | otherwise =
        let normalized = Single v (merge (if isHat b then Hat else Not) (base b))
        in case acc of
            Zero -> normalized
            _ -> Blocks (addEdge False normalized (notePart acc))
appendNote acc (Liner m _) | Map.null m = acc
appendNote acc a = joinNote acc a

-- | Inspect map shape only after all notes have been joined, so unchecked
-- one-entry maps retain their contents when they are operands of a larger sum.
finishNotes :: (HatBaseClass b, HatVal v) => Alg v b -> Alg v b
finishNotes a@(Liner m _) = case Map.toList m of
    [(k,p)] -> Maybe.fromMaybe a (singlePairToAlg k p)
    _ -> a
finishNotes a = a

joinNote :: (HatBaseClass b, HatVal v) => Alg v b -> Alg v b -> Alg v b
joinNote Zero a = a
joinNote a b = Blocks (Joined (notePart a) (notePart b))

{-# INLINE insert #-}
-- | Insert one term. Into a 'Liner', the term goes before the existing terms
-- for its base and side. Into a single term @w :\@ c@, the existing term
-- stays first, as in @(w :\@ c) .+ (v :\@ b)@.
--
-- The map insertion takes expected O(log n) time for n distinct bases.
-- The result builds its index positions on demand.
insert :: (HatVal v,HatBaseClass b) => b -> v -> Alg v b ->  Alg v b
insert _ v x | isZeroValue v = x
insert !b !v Zero       = v .@ b
insert !b1 !v1 (v2:@b2) = case isHat b1 of
                            True  -> insert b2 v2
                                   $ linerFromMap
                                   $ Map.singleton (base b1)
                                   $ HatOne v1
                            False -> insert b2 v2
                                   $ linerFromMap
                                   $ Map.singleton (base b1)
                                   $ NotOne v1
insert !b !v (AsMap m _) = insertLiner pairAppend b v m

{-# INLINE insertLiner #-}
insertLiner :: HatBaseClass b
            => (Pair v -> Pair v -> Pair v)
            -> b -> v -> Map.HashMap (BasePart b) (Pair v) -> Alg v b
insertLiner combine b v m =
    linerFromMap (Map.insertWith combine (base b) pairToInsert m)
  where
    pairToInsert = if isHat b then HatOne v else NotOne v

------------------------------------------------------------------
-- Monoid
------------------------------------------------------------------

instance (HatVal n, HatBaseClass b) => Monoid (Alg n b) where
    -- Identity element
    mempty = Zero
    mappend = (<>)
    mconcat = unions

{-# INLINE unions #-}
-- | Complexity: O(sum of HashMap union costs over the fold)
-- For a long list this is typically the dominant construction cost.
unions :: (HatVal n, Foldable f, HatBaseClass b) => f (Alg n b) -> Alg n b
unions ts = Foldable.foldl' (\acc x -> mapUnion acc (materialize x)) Zero ts

{-# INLINE mergeAlgMap #-}
mergeAlgMap :: (HatVal n, HatBaseClass b)
            => Map.HashMap (BasePart b) (Pair n)
            -> Alg n b
            -> Map.HashMap (BasePart b) (Pair n)
mergeAlgMap !acc Zero = acc
mergeAlgMap !acc (v :@ b)
    | isZeroValue v = acc
    | otherwise =
        let !p = if isHat b
                 then HatOne v
                 else NotOne v
        in Map.insertWith (flip pairAppend) (base b) p acc
mergeAlgMap !acc (AsMap m _)
    | Map.null m = acc
    | otherwise = Map.unionWith pairAppend acc m

{-# INLINE mergeAlgMapIfNonZero #-}
mergeAlgMapIfNonZero :: (HatVal n, HatBaseClass b)
                     => Map.HashMap (BasePart b) (Pair n)
                     -> Alg n b
                     -> Map.HashMap (BasePart b) (Pair n)
mergeAlgMapIfNonZero !acc Zero = acc
mergeAlgMapIfNonZero !acc alg@(v :@ _)
    | isZeroValue v = acc
    | otherwise = mergeAlgMap acc alg
mergeAlgMapIfNonZero !acc alg = mergeAlgMap acc alg

{-# INLINE unionsMerge #-}
-- | Merge multiple Algs by directly combining their internal HashMaps,
-- attaching a lazy component index to the result.
--
-- The result preserves the input traversal order on each base and side,
-- as 'fromList' does for a list.
unionsMerge :: (HatVal n, Foldable f, HatBaseClass b) => f (Alg n b) -> Alg n b
unionsMerge ts = mkAlgFromMap (Foldable.foldl' mergeAlgMap Map.empty ts)

-- | Accumulate complete map rows, preserving the sequence on each base and side.
sumMapRows :: (HatVal v, HatBaseClass b, Foldable t) => t a -> (a -> Alg v b) -> Alg v b
sumMapRows rows f = mkAlgFromMap $ Foldable.foldl' step Map.empty rows
  where
    step !acc !x = mergeAlgMapIfNonZero acc (f x)

------------------------------------------------------------------
-- Redundant
------------------------------------------------------------------

instance (HatVal n, HatBaseClass b) => Redundant Alg n b where
    {-# SPECIALIZE instance HatBaseClass b => Redundant Alg Double b #-}
    {-# SPECIALIZE instance HatBaseClass b => Redundant Alg MoneyDouble b #-}
    {-# SPECIALIZE instance HatBaseClass b => Redundant Alg MoneyDecimal b #-}
    (.^) Zero       = Zero
    (.^) (n:@ b)    = n `Single` (revHat b)
    (.^) (Small origin terms) = Small origin (V.map reverseTerm terms)
    (.^) (Blocks parts) = Blocks (reversePart parts)
    (.^) (Liner ms _) = linerFromMap (Map.map hatPair ms)

    (.+) = mappend

    _  .*  Zero      = Zero
    0  .*  _         = Zero
    -- The algebra is over non-negative values: reject a negative / non-finite
    -- scalar instead of silently producing out-of-domain (negative) postings.
    -- Products that underflow to zero are dropped without aggregating postings.
    x  .*  _ | isErrorValue x =
        error ("(.*): non-negative finite scalar required, got " ++ show x)
    x  .* (v:@b)
        | isZeroValue productValue = Zero
        | otherwise                = productValue `Single` b
      where
        productValue = x * v
    x  .* (AsMap ms _)
        | any hasZero scaledPairs = filter (not . isZeroValue . _val) scaled
        | otherwise               = scaled
      where
        scaledPairs = Map.map (mapPair (x *)) ms
        scaled = linerFromMap scaledPairs
        hasZero (HatOne value)    = isZeroValue value
        hasZero (NotOne value)    = isZeroValue value
        hasZero (PairSeq hs ns)   = any isZeroValue hs || any isZeroValue ns

    norm Zero       = 0
    norm (v:@_)     = roundAccum (addAccum v emptyAccum)
    norm (Liner pairs _) = roundAccum $
        Map.foldl' (foldPair (flip addAccum) (flip addAccum)) emptyAccum pairs
    norm (Blocks (Packed batch)) = roundAccum (C.foldAmounts (flip addAccum) emptyAccum batch)
    norm a = roundAccum (normAccum emptyAccum a)

    {-# INLINE (.-) #-}
    (.-) Zero = Zero
    (.-) scalar@(v :@ _)
        | isZeroValue v = Zero
        | otherwise    = scalar
    (.-) a@(Blocks _) = barColumns a
    (.-) a@(Small _ _) = barColumns a
    (.-) (AsMap pairs _)
        | Map.null reduced = Zero
        | otherwise = linerFromMap reduced
      where
        reduced = Map.mapMaybe reduce pairs
        reduce pair = case signAccum state of
            Just EQ -> Nothing
            Just LT -> settle Hat (negateAccum state)
            _       -> settle Not state
          where
            state = netPairState pair
            settle side magnitude =
                let value = roundAccum magnitude
                in if isErrorValue value && hasNonfiniteState state
                    then Just pair
                    else finish side value
        finish side value
            | isZeroValue value = Nothing
            | side == Hat = Just (HatOne value)
            | otherwise   = Just (NotOne value)

    {-# INLINE barWithin #-}
    barWithin tolerance algebra =
        validateTolerance "barWithin" tolerance `seq` case algebra of
            Zero -> Zero
            (v:@b) -> v`Single`b
            AsMap m _ ->
                let !res = Map.mapMaybe f m
                in case null res of
                    True -> Zero
                    False -> linerFromMap res
        where
            {-# INLINE f #-}
            f p =
                let (!h, !n) = pairSums p
                in case (not (isErrorValue h || isErrorValue n)
                    && abs (h - n) <= absTol tolerance
                        + relativeTolerance tolerance
                            (max (abs h) (abs n))) of -- scale-aware tolerance (WI-11)
                    True -> Nothing
                    False -> case p of
                        HatOne _ | h > n -> Just p
                        NotOne _ | n > h -> Just p
                        _ -> case compare h n of
                            GT -> Just (HatOne (h - n))
                            _  -> Just (NotOne (n - h))

    {-# INLINE compress #-}
    compress Zero = Zero
    compress scalar@(v :@ _)
        | isZeroValue v = Zero
        | otherwise    = scalar
    compress (AsMap pairs _)
        | Map.null reduced = Zero
        | otherwise = linerFromMap reduced
      where
        reduced = Map.mapMaybe compressPair pairs
        compressPair pair =
            let (hatState, notState) = pairStates pair
                h = roundAccum hatState
                n = roundAccum notState
            in case (isZeroValue h, isZeroValue n) of
                (True, True) -> Nothing
                (False, True) -> Just (HatOne h)
                (True, False) -> Just (NotOne n)
                (False, False) -> Just (mkPair (Seq.singleton h) (Seq.singleton n))


-- | Sum amounts directly into the caller's exact state without rounding a note.
normAccum :: (HatVal v, HatBaseClass b) => Accum v -> Alg v b -> Accum v
normAccum initial (Blocks parts) = foldParts (C.foldAmounts add) short loose initial parts
  where
    add = flip addAccum
    short = V.foldl' (\a (C.Term v _) -> add a v)
    loose a (IndexedPairs m _) = Map.foldl' (foldPair add add) a m
normAccum initial (Small _ terms) = V.foldl' (\a (C.Term v _) -> addAccum v a) initial terms
normAccum initial other = foldPairsWith Map.foldlWithKey'
    (\a _ -> foldPair (flip addAccum) (flip addAccum) a) initial other

-- | Supply one summary per side and local code group. Consumers merge these
-- summaries across operands before interpreting the complete base.
{-# INLINE foldColumnGroups #-}
foldColumnGroups :: (HatVal v, HatBaseClass b)
                 => Maybe [BasePart b] -> (Hat -> BasePart b -> Bool) -> (s -> v -> s) -> s
                 -> (a -> Hat -> BasePart b -> s -> a) -> a -> Alg v b -> a
foldColumnGroups patterns eligible = groupsWith C.LocalGroups patterns prepare
  where
    prepare h bp | eligible h bp = Just bp
                 | otherwise = Nothing

-- | Prepare the destination key once for each emitted group.
{-# INLINE foldPreparedGroups #-}
foldPreparedGroups :: (HatVal v, HatBaseClass b)
                   => (Hat -> BasePart b -> Maybe k) -> (s -> v -> s) -> s
                   -> (a -> k -> s -> a) -> a -> Alg v b -> a
foldPreparedGroups prepare add initial emit = groupsWith C.ClosingGroups Nothing prepare add initial (\z _ -> emit z)

{-# INLINE groupsWith #-}
groupsWith :: (HatVal v, HatBaseClass b)
           => C.GroupMode -> Maybe [BasePart b] -> (Hat -> BasePart b -> Maybe k) -> (s -> v -> s) -> s
           -> (a -> Hat -> k -> s -> a) -> a -> Alg v b -> a
groupsWith mode patterns prepare add initial emit start algebra = case algebra of
    Blocks parts -> foldParts (C.foldPreparedGroups mode patterns prepare add initial emit) short loose start parts
    Small _ terms -> short start terms
    _ -> foldPairsWith Map.foldlWithKey' pair start algebra
  where
    short = V.foldl' (\a (C.Term v b) -> side a (hat b) (base b) (add initial v))
    loose a (IndexedPairs m _) = Map.foldlWithKey' pair a m
    side a h bp ~s
        | maybe True (any (\q -> matchesQuery q bp)) patterns
        , Just k <- prepare h bp = emit a h k s
        | otherwise = a
    pair a bp p = case p of
        HatOne v -> side a Hat bp (add initial v)
        NotOne v -> side a Not bp (add initial v)
        PairSeq hs ns -> sequenceSide Not ns (sequenceSide Hat hs a)
      where
        sequenceSide h xs z | Seq.null xs = z
                            | otherwise = side z h bp (Foldable.foldl' add initial xs)


-- | Net the unrounded side totals of all operands. A pair with a nonfinite
-- input retains its term order and zeroes.
{-# INLINABLE barColumns #-}
barColumns :: (HatVal v, HatBaseClass b) => Alg v b -> Alg v b
barColumns algebra = barColumnsWith (\_ _ result -> result) algebra

-- | The flag records whether the remaining groups grew the table before verification.
data BarRoute = OrdinaryBar | MapBar | CancelledStreams Bool | ReplayedStreams Bool
    deriving (Eq, Show)

-- | Report the route and the final number of keys in the residual table.
barWithRoute :: (HatVal v, HatBaseClass b) => Alg v b -> ((BarRoute, Int), Alg v b)
barWithRoute a@(Blocks _) = barColumnsWith observe a
  where observe route used result = ((route, used), result)
barWithRoute a = ((OrdinaryBar, 0), bar a)

{-# INLINE barColumnsWith #-}
barColumnsWith :: (HatVal v, HatBaseClass b)
               => (BarRoute -> Int -> Alg v b -> r) -> Alg v b -> r
barColumnsWith report algebra = case algebra of
    Blocks parts -> case barOperands parts of
        [BarMap _ m] -> direct False (Map.mapMaybeWithKey (\k -> settle k . barPairState) m)
        [BarMerged _ m] -> direct True (Map.mapMaybeWithKey settle m)
        ops -> runST (foldBarGroups keep [] (\() -> finish) (StoredParts ops ()))
    -- Keep the residual list consumer local to the non-block branch.
    _ -> finish OrdinaryBar 0 $ foldResiduals keep [] $ case algebra of
        Small _ terms -> rowGroups terms
        _ -> foldColumnGroups Nothing (\_ _ -> True) (flip addAccum) emptyAccum
                residualGroup [] algebra
  where
    -- V.foldl' would let SpecConstr copy the loop for every prefix of the list.
    rowGroups terms = collect 0 []
      where
        -- Invariant: i advances by one from zero and stops at the vector length.
        collect i groups
            | i == V.length terms = groups
            | C.Term v b <- V.unsafeIndex terms i =
                collect (i + 1) (residualGroup groups (hat b) (base b) (addAccum v emptyAccum))
    direct distinct = report MapBar 0 . packResiduals distinct
    finish ~route ~used = report route used . packResiduals False . Map.fromList
    keep pairs bp amount = maybe pairs (\p -> (bp,p) : pairs) (settle bp amount)
    settle bp amount = case signAccum amount of
        Just EQ -> Nothing
        Just LT -> finish Hat (roundAccum (negateAccum amount))
        _       -> finish Not (roundAccum amount)
      where
        finish side value
            | isErrorValue value && hasNonfiniteState amount = Just (original bp)
            | isZeroValue value = Nothing
            | side == Hat = Just (HatOne value)
            | otherwise = Just (NotOne value)
    original key = case algebra of
        Blocks parts -> foldParts (C.foldBatch save) short loose nullPair parts
        Small _ terms -> short nullPair terms
        _ -> nullPair
      where
        short = V.foldl' (\a (C.Term v b) -> save a (hat b) (base b) v)
        loose a (IndexedPairs m _) = maybe a (pairAppend a) (Map.lookup key m)
        save a h bp v | bp == key = pairAppend a (if h == Hat then HatOne v else NotOne v)
                      | otherwise = a

-- | Store one row per surviving base in the map's traversal order.
-- Keep small maps and collision buckets intact. A pair with multiple terms
-- or an unrepresentable residual keeps the result in the map.
packResiduals :: forall v b. (HatVal v, HatBaseClass b)
              => Bool -> Map.HashMap (BasePart b) (Pair v) -> Alg v b
packResiduals distinct pairs
    | Map.null pairs = Zero
    | count >= 64, distinct || not (hasHashCollision pairs), V.length terms == count =
        Blocks (Packed (C.buildResidualBatch terms))
    | otherwise = linerFromMap pairs
  where
    count = Map.size pairs
    ~terms = V.fromListN count (Map.foldrWithKey row [] pairs)
    row bp (HatOne v) ~rest | not (isErrorValue v) = (Hat, bp, v) : rest
    row bp (NotOne v) ~rest | not (isErrorValue v) = (Not, bp, v) : rest
    row _ _ _ = []

-- Each hash slot names a dense row. A completed key page is immutable;
-- only the current page receives new keys. Amounts keep the same row id.
data BarKeys s k = OpenKeys !(MV.MVector s k) | SealedKeys !(BV.Vector k)
data BarAmounts s v where
    BoxedAmounts :: !(MV.MVector s (Accum v)) -> BarAmounts s v
    FloatingAmounts :: !(Coercion (Accum v) F.FloatingState) -> !(F.FloatingSlots s) -> BarAmounts s v
data BarPage s k v = BarPage !(BarKeys s k) !(BarAmounts s v)

-- The low bits of an occupied slot hold the row number. The remaining bits
-- cache the hash so an unrelated probe need not load a key from another page.
data BarTable s k v = BarTable !Int !(UM.MVector s Int) !(MV.MVector s (BarPage s k v))

-- | Cover every possible row number, leaving -1 free for an empty slot.
barOrdinalMask :: Int -> Int
barOrdinalMask capacity = maxBound `unsafeShiftR` (countLeadingZeros capacity - 1)

{-# INLINE barKeyAt #-}
barKeyAt :: BarKeys s k -> Int -> ST s k
barKeyAt (OpenKeys keys) = MV.read keys
barKeyAt (SealedKeys keys) = BV.indexM keys

{-# INLINE barAmountAt #-}
barAmountAt :: BarAmounts s v -> Int -> ST s (Accum v)
barAmountAt (BoxedAmounts amounts) i = MV.read amounts i
barAmountAt (FloatingAmounts Coercion slots) i = coerce <$> F.readFloatingSlot slots i

{-# INLINE writeBarAmount #-}
writeBarAmount :: BarAmounts s v -> Bool -> Int -> Accum v -> ST s ()
writeBarAmount (BoxedAmounts amounts) fresh i amount = do
    MV.write amounts i amount
writeBarAmount (FloatingAmounts Coercion slots) _ i amount = F.writeFloatingSlot slots i (coerce amount)

-- | Stored operands in newest-first order. Keep each map's size for table sizing.
data BarOperand v b
    = BarBatch !(C.Batch v (BasePart b))
    | BarRow !(V.Vector (C.Term v b))
    | BarMap !Int !(Map.HashMap (BasePart b) (Pair v))
    | BarMerged ~Int !(Map.HashMap (BasePart b) (Accum v))

-- Copying upper nodes for a small addition can cost more than hashing its keys.
barMapRatio :: Int
barMapRatio = 32

-- Limit repeated GC copies of large intermediate maps.
barMapLimit :: Int
barMapLimit = 32768

{-# INLINE barPairState #-}
barPairState :: HatVal v => Pair v -> Accum v
barPairState (HatOne v) = negateAccum (addAccum v emptyAccum)
barPairState (NotOne v) = addAccum v emptyAccum
barPairState p = netPairState p

-- | Combine adjacent maps of comparable size without rounding any residual.
{-# INLINABLE barOperands #-}
barOperands :: forall v b. (HatVal v, HatBaseClass b) => Part v b -> [BarOperand v b]
barOperands = begin 0 . foldParts packed short mapped []
  where
    packed rest batch = BarBatch batch : rest
    short rest xs = BarRow xs : rest
    mapped rest (IndexedPairs m _)
        | Map.null m = rest
        | otherwise = BarMap (Map.size m) m : rest

    fits k n = k + n <= barMapLimit && barMapRatio * n >= k
    begin _ [] = []
    begin seen inputs@(first@(BarMap n m) : ~rest)
        | fits seen n = extend seen n n 1 inputs first (Map.map barPairState m) rest
        | otherwise = first : begin (seen + n) rest
    begin seen (op : ~rest) = op : begin seen rest

    -- The bound grows by the size of each added map. Recount only after
    -- substantial growth so overlapping maps do not cause repeated scans.
    extend :: Int -> Int -> Int -> Int -> [BarOperand v b] -> BarOperand v b
           -> Map.HashMap (BasePart b) (Accum v) -> [BarOperand v b] -> [BarOperand v b]
    extend outside counted bound len ~inputs first ~states remaining =
        case remaining of
            next@(BarMap n m) : ~rest
                | fits (outside + bound) n -> join counted bound
                | 2 * bound >= 3 * counted, fits (outside + actual) n -> join actual actual
                | otherwise -> close (next : begin (outside + bound + n) rest)
              where
                join lastCount current =
                    let !merged = Map.unionWith mergeAccum states (Map.map barPairState m)
                    in extend outside lastCount (current + n) (len + 1) inputs first merged rest
            _ -> close (begin (outside + bound) remaining)
      where
        ~actual = Map.size states
        -- Only collision-free unions reliably keep the newest representative.
        close ~rest
            | len == 1 = first : rest
            | hasHashCollision states = take len inputs ++ rest
            | otherwise = BarMerged actual states : rest

-- | Net local groups in the residual table for bar. The result callback
-- drops zero residuals, so an exact zero may also be skipped in storage.
-- Only stored operands can use opposite-stream cancellation and replay.
-- Generated terms are consumed once, without constructing a batch.
data BarInput s v b t
    = StoredParts ![BarOperand v b] !t
    | GeneratedTerms !((v -> b -> ST s ()) -> ST s t)

{-# INLINE foldBarGroups #-}
foldBarGroups :: (HatBaseClass b, HatVal v)
              => (a -> BasePart b -> Accum v -> a) -> a -> (t -> BarRoute -> Int -> a -> r) -> BarInput s v b t -> ST s r
foldBarGroups emit start report source = do
    let (known, largest) = case source of
            GeneratedTerms _ -> (0, 0)
            StoredParts ops _ -> L.foldl' measure (0, 0) ops
        measure (!size, !width) op = case op of
            BarMap n _ -> (max size n, width)
            BarMerged n _ -> (max size n, width)
            BarBatch batch -> (size, max width (C.largestPosition batch))
            BarRow _ -> (size, width)
        seed = max 32 (known + known `quot` 2 + 1)
        -- Allow for overlap between positions and cap a sparse dictionary's
        -- contribution by the largest observed map. Aim for 60% occupancy
        -- before the table's 75% growth threshold.
        initialCapacity
            | known > 0, largest > 0 =
                let estimate = known + min (4 * known) largest
                in max seed (estimate + (2 * estimate) `quot` 3 + 1)
            | otherwise = seed
    let pageBits = if initialCapacity < 512 then 5 else 9
        pageSize = 1 `shiftL` pageBits
        pageNumber i = i `unsafeShiftR` pageBits
        pageOffset i = i .&. (pageSize - 1)
        pageCount n = 1 + pageNumber (n - 1)
    initialTable <- BarTable (barOrdinalMask initialCapacity) <$> UM.replicate initialCapacity (-1)
        <*> MV.new (pageCount initialCapacity)
    tableRef <- newSTRef initialTable
    usedSlots <- UM.replicate 1 (0 :: Int)
    let {-# INLINE pageAt #-}
        pageAt pages ordinal = MV.read pages (pageNumber ordinal)
        newAmounts = case floatingStateStorage of
            Just witness -> FloatingAmounts witness <$> F.newFloatingSlots pageSize
            Nothing -> BoxedAmounts <$> MV.new pageSize
        {-# INLINE append #-}
        append pages ordinal key amount = do
            let page = pageNumber ordinal
                offset = pageOffset ordinal
            BarPage keys amounts <- if offset /= 0 then MV.read pages page else do
                new <- BarPage <$> (OpenKeys <$> MV.new pageSize) <*> newAmounts
                MV.write pages page new
                pure new
            case keys of
                SealedKeys _ -> error "append to a completed bar key page"
                OpenKeys buf -> do
                    MV.write buf offset key
                    when (offset + 1 == pageSize) $ do
                        sealed <- BV.unsafeFreeze buf
                        MV.write pages page $! BarPage (SealedKeys sealed) amounts
            writeBarAmount amounts True offset amount
        grow slots pages used = do
            let capacity = 2 * UM.length slots + 1
                mask = barOrdinalMask capacity
            bigger <- UM.replicate capacity (-1)
            let rehash i
                    | i == used = pure ()
                    | otherwise = do
                        BarPage keys _ <- pageAt pages i
                        key <- barKeyAt keys (pageOffset i)
                        let hashed = hash key
                            seek j = do
                                entry <- UM.read bigger j
                                if entry == -1
                                    then UM.write bigger j ((hashed .&. complement mask) .|. i)
                                    else seek (if j + 1 == capacity then 0 else j + 1)
                        seek (hashed `mod` capacity)
                        rehash (i+1)
            rehash 0
            let extra = pageCount capacity - MV.length pages
            directory <- if extra == 0 then pure pages else do
                target <- MV.new (pageCount capacity)
                let active = pageCount used
                MV.copy (MV.take active target) (MV.take active pages)
                pure target
            writeSTRef tableRef $! BarTable mask bigger directory
        {-# INLINE probe #-}
        probe :: (Hashable k, Eq k) => BarTable s k n -> k -> (Int -> Int -> ST s r)
              -> (BarAmounts s n -> Int -> ST s r) -> ST s r
        probe (BarTable mask slots pages) key vacant found = seek (hashed `mod` capacity)
          where
            capacity = UM.length slots
            hashed = hash key
            tag = hashed .&. complement mask
            advance j = if j + 1 == capacity then 0 else j + 1
            seek j = do
                entry <- UM.read slots j
                if entry == -1 then vacant j tag
                else if entry .&. complement mask /= tag then seek (advance j)
                else do
                    let ordinal = entry .&. mask
                        offset = pageOffset ordinal
                    BarPage keys amounts <- MV.read pages (pageNumber ordinal)
                    prior <- barKeyAt keys offset
                    if prior == key then found amounts offset else seek (advance j)
        {-# INLINE change #-}
        change key ~initialAmount update = do
            table@(BarTable _ slots pages) <- readSTRef tableRef
            let vacant slot tag = do
                    used <- UM.read usedSlots 0
                    append pages used key initialAmount
                    UM.write slots slot (tag .|. used)
                    let next = used + 1
                        capacity = UM.length slots
                    UM.write usedSlots 0 next
                    when (next >= capacity - capacity `quot` 4) (grow slots pages next)
                found amounts offset = do
                    total <- barAmountAt amounts offset
                    writeBarAmount amounts False offset (update total)
            probe table key vacant found
        {-# INLINE insert #-}
        insert k s = change k s (\old -> mergeAccum old s)
        -- AsDouble is the private storage witness of Double and MoneyDouble.
        -- Both use the exact FloatingState accumulator. Other instances keep
        -- their original singleton state and merge operations.
        row = case valueStorage of
            Boxed -> \h k v -> group h k (addAccum v emptyAccum)
            AsDouble to from -> \h k v ->
                let signed = if h == Hat then from (negate (to v)) else v
                in change k (addAccum signed emptyAccum) (addAccum signed)
        group h k s = insert k (if h == Hat then negateAccum s else s)
        -- Preserve the position order within each newest-first operand.
        steps = case source of
            StoredParts ops _ -> concatMap planned ops
            GeneratedTerms _ -> []
        planned (BarBatch batch) = C.barSteps addAccum emptyAccum group row batch
        planned (BarRow xs) = [(Nothing, V.mapM_ writeTerm xs)]
        planned (BarMap _ m) = [(Nothing, Map.foldrWithKey writePair (pure ()) m)]
        planned (BarMerged _ m) = [(Nothing, Map.foldrWithKey writeState (pure ()) m)]
        writeTerm (C.Term v b) = group (hat b) (base b) (addAccum v emptyAccum)
        writePair k p ~rest = insert k (barPairState p) >> rest
        writeState k amount ~rest = insert k amount >> rest
        complete = mapM_ snd steps
    let flush !gross ~route = do
            BarTable _ _ pages <- readSTRef tableRef
            used <- UM.read usedSlots 0
            let flushPage page remaining !z
                    | remaining == 0 = pure z
                    | otherwise = do
                        BarPage keys amounts <- MV.read pages page
                        let count = min pageSize remaining
                            flushSlot offset !acc
                                | offset == count = flushPage (page+1) (remaining-count) acc
                                | otherwise = do
                                    skip <- case amounts of
                                        BoxedAmounts _ -> pure False
                                        FloatingAmounts _ slots -> F.isZeroFloatingSlot slots offset
                                    if skip
                                        then flushSlot (offset+1) acc
                                        else do
                                            key <- barKeyAt keys offset
                                            total <- barAmountAt amounts offset
                                            flushSlot (offset+1) (emit acc key total)
                        flushSlot 0 z
            pairs <- flushPage 0 used start
            pure (report gross route used pairs)
    case source of
        GeneratedTerms feed -> do
            result <- feed (\v b -> row (hat b) (base b) v)
            flush result OrdinaryBar
        StoredParts _ initial ->
            C.withoutOppositeStreams steps (complete >> flush initial OrdinaryBar) $ \remaining verify -> do
                remaining
                table@(BarTable _ slots _) <- readSTRef tableRef
                let absent key = probe table key (\_ _ -> pure True) (\_ _ -> pure False)
                disjoint <- verify absent
                -- A later overlap, unequal row or nonfinite value invalidates the
                -- whole shortcut. Replay in operand order to retain representatives.
                unless disjoint $ do
                    UM.set slots (-1)
                    UM.write usedSlots 0 0
                    complete
                let ~grew = UM.length slots > initialCapacity
                flush initial (if disjoint then CancelledStreams grew else ReplayedStreams grew)

-- | Visit full-base pairs without rebuilding every posting's base.
-- The fold visits keys with the same hash in 'Ord' order.
foldPairs :: (HatVal n, HatBaseClass b)
          => (a -> BasePart b -> Pair n -> a) -> a -> Alg n b -> a
{-# INLINE foldPairs #-}
foldPairs = foldPairsWith foldlHashMapByHash

-- | Visit each full-base pair in the order provided by the supplied map fold.
{-# INLINE foldPairsWith #-}
foldPairsWith :: (HatVal n, HatBaseClass b)
              => ((a -> BasePart b -> Pair n -> a) -> a -> Map.HashMap (BasePart b) (Pair n) -> a)
              -> (a -> BasePart b -> Pair n -> a)
              -> a
              -> Alg n b
              -> a
foldPairsWith _ _ initial Zero = initial
foldPairsWith _ collect initial (value :@ postingBase)
    | isZeroValue value = initial
    | isHat postingBase = collect initial (base postingBase) (HatOne value)
    | otherwise = collect initial (base postingBase) (NotOne value)
foldPairsWith foldMapPairs collect initial (AsMap pairs _) =
    foldMapPairs collect initial pairs

-- | Exact Not-minus-Hat residual for one complete base.
netPairState :: HatVal n => Pair n -> Accum n
{-# INLINE netPairState #-}
netPairState pair = mergeAccum nots (negateAccum hats)
  where
    (hats, nots) = pairStates pair

-- | Distinguish nonfinite inputs from finite overflow of the rounded output.
hasNonfiniteState :: HatVal n => Accum n -> Bool
{-# INLINE hasNonfiniteState #-}
hasNonfiniteState state = signAccum (mergeAccum state (negateAccum state)) /= Just EQ

-- | Group unrounded residuals for Alg and Journal callbacks. Nonfinite bases
-- are returned separately, unchanged, and never classified by the callback key.
postNetStates :: (HatVal n, HatBaseClass b, Ord k)
              => (b -> Maybe k) -> Alg n b -> (Alg n b, M.Map k (Accum n))
{-# INLINE postNetStates #-}
postNetStates keyOf algebra = (mkAlgFromMap retained, totals)
  where
    (!retained, !totals) = foldPairsWith Map.foldlWithKey' collect (Map.empty, M.empty) algebra
    collect (!unchanged, !amounts) basePart pair =
        let state = netPairState pair
            select side magnitude = case keyOf (merge side basePart) of
                Nothing -> (unchanged, amounts)
                Just key -> let !updated = M.insertWith mergeAccum key magnitude amounts
                            in (unchanged, updated)
        in if isErrorValue (abs (roundAccum state)) && hasNonfiniteState state
            then let !updated = Map.insert basePart pair unchanged in (updated, amounts)
            else case signAccum state of
                Just EQ -> (unchanged, amounts)
                Just LT -> select Hat (negateAccum state)
                _       -> select Not state

-- * Basic functions
------------------------------------------------------------------

-- | Return values in the same order as 'toList'. For valid inputs, each
-- value corresponds to the term at the same position in 'toList'.
-- Complexity: linear in the number of terms, plus sorting within collisions.
vals :: (HatVal v, HatBaseClass b) => Alg v b -> [v]
vals = collectTerms const (const True) Foldable.foldr foldlHashMapByHash

-- | Return hat bases in the same order as 'toList'. For valid inputs, each
-- hat base corresponds to the term at the same position in 'toList'.
-- Complexity: linear in the number of terms, plus sorting within collisions.
bases :: (HatVal v, HatBaseClass b) => Alg v b -> [b]
bases = collectTerms (flip const) (const True) Foldable.foldr foldlHashMapByHash

{-# INLINE fromList #-}
-- | convert List to Alg n b
-- Complexity: O(sum of HashMap union costs), because this is implemented via 'mconcat'.
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> xs = [1.@Hat:<Yen,1.@Not:<Dollar, 2.@Hat:<Yen, 2.@Not:<Dollar] :: [Test]
-- >>> fromList xs
-- 1.00:@Hat:<Yen .+ 2.00:@Hat:<Yen .+ 1.00:@Not:<Dollar .+ 2.00:@Not:<Dollar
--
--  >>> type Test = Alg Double (HatBase CountUnit)
--  >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
--  >>> y = 2.@Hat:<Yen .+ 2.@Not:<Amount :: Test
--  >>> fromList [x,y]
--  1.00:@Hat:<Yen .+ 2.00:@Hat:<Yen .+ 1.00:@Not:<Amount .+ 2.00:@Not:<Amount

fromList ::(HatVal v, HatBaseClass b ) => [Alg v b] -> Alg v b
fromList = mconcat



-- | Summation function that applies a function to each element of a list and sums the results.
-- Complexity: O(sum of HashMap union costs over produced members of the redundant algebra).
--
-- Each base and side retains terms in list order, as in 'unionsMerge'.
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> vals (sigma [1,2,3] (\x -> x .@ Hat :< Yen) :: Test)
-- [1.0,2.0,3.0]

{-# INLINABLE sigma #-}
sigma :: forall v b a. (HatVal v, HatBaseClass b) => [a] -> (a -> Alg v b) -> Alg v b
sigma xs f = case rows xs of
    C.End suffix -> finish Zero suffix
    C.Scalar term rs -> case rs of
        C.End suffix -> let (side, bp, v) = term in finish (Single v (merge side bp)) suffix
        _ -> packed (Just C.Leaf) (V.singleton term) rs
    C.Row origin r rs -> case rs of
        C.End suffix | V.length r == 1 ->
            let (side, bp, v) = V.head r in finish (Single v (merge side bp)) suffix
        _ -> packed origin r rs
  where
    packed origin r rs = case C.buildBatch origin r rs of
        (batch, suffix) -> finish (Blocks (Packed batch)) suffix

    rows [] = C.End Nothing
    rows (!x : rest) = case f x of
        Zero -> rows rest
        v :@ b | isZeroValue v -> rows rest
               | otherwise -> C.Scalar (entry v b) (rows rest)
        Small tree terms -> C.Row (Just tree) (V.map (\(C.Term v b) -> entry v b) terms) (rows rest)
        alg@(Liner pairs _) | any legacyPair pairs -> C.End (Just (alg, rest))
        alg -> let !r = V.fromList (reverse (foldPairsWith Map.foldlWithKey' copy [] alg))
               in if V.null r then rows rest else C.Row Nothing r (rows rest)

    finish prior Nothing = prior
    finish prior (Just (alg, rest)) =
        let start = mergeAlgMap (mergeAlgMap Map.empty prior) alg
        in mkAlgFromMap (L.foldl' (\m !y -> mergeAlgMapIfNonZero m (f y)) start rest)

    copy acc bp = foldPair (save Hat) (save Not) acc
      where
        save h terms !v = (h, bp, v) : terms

    legacyPair p@(PairSeq hs ns) =
        Seq.length hs + Seq.length ns < 2 || foldPair zero zero False p
    legacyPair (HatOne v) = isZeroValue v
    legacyPair (NotOne v) = isZeroValue v
    zero found v = found || isZeroValue v

    entry v b = let !bp = base b
                    !side = if isHat b then Hat else Not
                in v `seq` (side, bp, v)

-- | Map-only reference implementation of 'sigma' for tests.
sigmaMap :: (HatVal v, HatBaseClass b) => [a] -> (a -> Alg v b) -> Alg v b
sigmaMap = sumMapRows

-- | Conditional summation over a double loop. For all combinations of two lists,
-- applies the function only to pairs that satisfy the condition and sums the results.
--
-- Complexity: O(|xs| * |ys| * union cost)
{-# INLINE sigma2When #-}
sigma2When :: (HatVal v, HatBaseClass b)
           => [a]
           -> [c]
           -> (a -> c -> Bool)
           -> (a -> c -> Alg v b)
           -> Alg v b
sigma2When xs ys cond f =
    mkAlgFromMap $ L.foldl' outer Map.empty xs
  where
    outer !acc !x = L.foldl' (inner x) acc ys
    inner !x !acc !y
        | cond x y = mergeAlgMapIfNonZero acc (f x y)
        | otherwise = acc

-- | Summation using keys and values from a Map. Skips entries with zero values.
--
-- Complexity: O(|map| * union cost)
{-# INLINE sigmaFromMap #-}
sigmaFromMap :: (HatVal v, HatBaseClass b, Ord k)
             => M.Map k v
             -> (k -> v -> Alg v b)
             -> Alg v b
sigmaFromMap kvs f =
    mkAlgFromMap $ M.foldlWithKey' step Map.empty kvs
  where
    step !acc !k !v
        | isZeroValue v = acc
        | otherwise = mergeAlgMapIfNonZero acc (f k v)

-- | Return the terms in addition order within each base and side.
-- For each base, v'Hat' terms precede 'Not' terms. The traversal visits keys
-- with the same hash in 'Ord' order and prepends each base as a group.
-- Equal algebras produce equal lists. For valid terms, @fromList (toList x) == x@.
-- Complexity: linear in the number of terms, plus sorting within collisions.
--
-- >>> toList (10.@Hat:<(Yen) .+ 10.@Hat:<(Dollar) .+ Zero :: Alg Double (HatBase CountUnit))
-- [10.00:@Hat:<Dollar,10.00:@Hat:<Yen]
--
-- you need define type variables to use this for Zero
-- >>> toList Zero :: [Alg Double (HatBase CountUnit)]
-- []
toList :: (HatVal v, HatBaseClass b) => Alg v b -> [Alg v b]
toList = collectTerms Single (not . isZeroValue) Foldable.foldr foldlHashMapByHash

-- Keep the original tie order for the stable sort in toASCList. Equal
-- decimal amounts can have different scales, which Show exposes.
{-# INLINE toListWith #-}
toListWith :: (HatVal v, HatBaseClass b)
           => (([Alg v b] -> BasePart b -> Pair v -> [Alg v b])
                -> [Alg v b] -> Map.HashMap (BasePart b) (Pair v) -> [Alg v b])
           -> Alg v b
           -> [Alg v b]
toListWith = collectTerms Single (not . isZeroValue) (\cons -> Foldable.foldl' (flip cons))

-- | Prepend each base as a group, folding its two sides independently.
-- The raw projections retain explicit zeros for validation. List conversion
-- skips them in maps. A singleton always contributes its one term.
{-# INLINE collectTerms #-}
collectTerms :: forall v b a. (HatVal v, HatBaseClass b)
             => (v -> b -> a)
             -> (v -> Bool)
             -> ((v -> [a] -> [a]) -> [a] -> Seq v -> [a])
             -> (([a] -> BasePart b -> Pair v -> [a])
                  -> [a] -> Map.HashMap (BasePart b) (Pair v) -> [a])
             -> Alg v b
             -> [a]
collectTerms _ _ _ _ Zero = []
collectTerms project _ _ _ (v :@ b) = [project v b]
collectTerms project keep foldSide foldMapPairs (AsMap m _) = foldMapPairs f [] m
    where
        f :: [a] -> BasePart b -> Pair v -> [a]
        f xs b (HatOne v) = g Hat b v xs
        f xs b (NotOne v) = g Not b v xs
        f xs b (PairSeq hs ns) =
            foldSide (g Hat b) (foldSide (g Not b) xs ns) hs

        g :: Hat -> BasePart b -> v -> [a] -> [a]
        g h b v ys
            | keep v    = project v (merge h b) : ys
            | otherwise = ys

{-# INLINE foldEntries #-}
-- | Strict left fold over scalar entries without building an intermediate list.
--
-- If each step combines the accumulator with a contribution through an
-- associative and commutative operation, the result is independent of the
-- internal traversal order. Each base and side retains the order of its terms.
--
-- An order-sensitive step observes the actual traversal. A columnar ledger
-- visits terms in storage order, so equal ledgers built in different ways can
-- give different results. Use 'toList' or 'toASCList' when the order matters.
--
-- 'Double' addition is non-associative. A sum computed with this fold can
-- round differently depending on how the ledger was built. 'norm' sums
-- exactly before rounding, independently of the traversal order.
foldEntries :: forall v b acc. (HatVal v, HatBaseClass b)
            => (acc -> v -> b -> acc)
            -> acc
            -> Alg v b
            -> acc
foldEntries f acc (Blocks parts) = foldParts visitBatch visitShort visitMap acc parts
  where
    visitBatch a batch = C.foldBatchEntries (\z h bp v -> f z v (merge h bp)) a batch
    visitShort = V.foldl' (\a (C.Term v b) -> f a v b)
    visitMap a (IndexedPairs m _) = foldMapEntries f a (linerFromMap m)
foldEntries f acc other = foldMapEntries f acc other

-- | Fold map entries in hash order, with equal hashes ordered by 'Ord'.
{-# INLINE foldMapEntries #-}
foldMapEntries :: forall v b acc. (HatVal v, HatBaseClass b)
               => (acc -> v -> b -> acc) -> acc -> Alg v b -> acc
foldMapEntries _ !acc Zero = acc
foldMapEntries f !acc (v :@ b)
    | isZeroValue v = acc
    | otherwise = f acc v b
foldMapEntries f !acc (AsMap m _) =
    foldlHashMapByHash step acc m
  where
    step :: acc -> BasePart b -> Pair v -> acc
    step !acc0 !bp pair =
        let !hatBase = merge Hat bp
            !notBase = merge Not bp
        in foldPair (entry hatBase) (entry notBase) acc0 pair
    entry :: b -> acc -> v -> acc
    entry b a v = if isZeroValue v then a else f a v b

-- | Test helper that counts packed and total terms.
--
-- >>> let rows = [1, 2, 3] :: [Double]
-- >>> let term v = v .@ (Not :< Yen)
-- >>> columnarCounts (sigma rows term)
-- (3,3)
-- >>> columnarCounts (sigmaMap rows term)
-- (0,3)
columnarCounts :: (HatBaseClass b, HatVal v) => Alg v b -> (Int, Int)
columnarCounts (Blocks parts) = foldParts countBatch (\(p,t) xs -> (p,t + V.length xs)) countMap (0, 0) parts
  where
    countBatch (!packed, !total) batch =
        let n = C.batchSize batch in (packed + n, total + n)
    countMap (!packed, !total) (IndexedPairs m _) =
        (packed, total + Map.foldl' (foldPair increment increment) 0 m)
    increment n v = if isZeroValue v then n else n + 1
columnarCounts other = (0, foldEntries (\n _ _ -> n + 1) 0 other)

{-# INLINE toASCList #-}
-- | Complexity: O(s log s), dominated by sorting the list representation.
toASCList :: (HatVal v, HatBaseClass b) => Alg v b -> [Alg v b]
toASCList = L.sort . toListWith Map.foldlWithKey'


-- | Transform each term with a function that returns one term.
-- Terms that keep their base and side retain their relative order, so
-- @map id x == x@ for valid terms. For each source base, terms that change
-- base or side precede those that stay in place.
-- The traversal orders base keys with the same hash by 'Ord', so equal
-- inputs give equal results with the same equality-preserving function.
-- Complexity: O(s + c), plus sorting within collisions, where s is the
-- number of input terms and c is the number of output terms.
-- Typed alternatives: 'mapPosting' and 'mapMaybePosting'.
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> map (\ (x:@hb) ->  x.@(toHat hb)) $ x .+ y
-- 1.00:@Hat:<Yen .+ 2.00:@Hat:<Yen .+ 1.00:@Hat:<Amount .+ 2.00:@Hat:<Amount
--
-- >>> type Test = Alg Double Hat
-- >>> x = 1.@Hat .+ 1.@Not :: Test
-- >>> y = 2.@Not .+ 2.@Hat :: Test
-- >>> map (\ (x:@hb) -> (2 * x).@hb) $ x .+ y
-- 2.00:@Hat .+ 4.00:@Hat .+ 2.00:@Not .+ 4.00:@Not

-- NB. 'map' applies its function to one singleton posting at a time and requires
-- the result to itself be a singleton @(v2 :@ b2)@ (or 'Zero', handled via the
-- 'isZeroValue' check / the 'r' helper below). The @let v2:@b2 = ...@ and the
-- @case fn (...)@ in 'r' therefore intentionally match only the @(:@)@ shape; a
-- 'Zero'\/'Liner' result is outside this contract, so the non-exhaustive patterns
-- are by design (audited). Adding catch-all arms would silently change behavior.
map :: (HasCallStack,HatVal v, HatBaseClass b)
     => (Alg v b -> Alg v b) -> Alg v b -> Alg v b
map _ Zero      = Zero
map f (v:@b)    = let  v2:@b2 = f (v`Single`b)
                in case isZeroValue v2 of
                    True  -> Zero
                    False -> (v2 `Single` b2)
map f (AsMap m _) = mkAlgFromMap $ foldrHashMapByHash (p f) dnilMap m Map.empty
    where
        {-# INLINE dnilMap #-}
        dnilMap = id
        {-# INLINE dappendMap #-}
        dappendMap = (.)
        {-# INLINE dsingleMap #-}
        dsingleMap (bp, p') = Map.insertWith pairAppend bp p'

        {-# INLINE p #-}
        p :: (HatVal v, HatBaseClass b)
          => (Alg v b -> Alg v b)
          -> BasePart b
          -> Pair v
          -> DMap (BasePart b) (Pair v)
          -> DMap (BasePart b) (Pair v)
        p fn b (HatOne v) accDList = pOne fn Hat b v accDList
        p fn b (NotOne v) accDList = pOne fn Not b v accDList
        p fn b (PairSeq hs ns) accDList =
            let (dl1, hs2) = q fn Hat b hs
                (dl2, ns2) = q fn Not b ns
                prefix     = dappendMap dl1 dl2
            in case (Seq.null hs2, Seq.null ns2) of
                (True,True)   -> dappendMap prefix accDList
                (True,False)  -> dappendMap prefix
                               . dappendMap (dsingleMap (b, mkPair Seq.empty ns2))
                               $ accDList
                (False,True)  -> dappendMap prefix
                               . dappendMap (dsingleMap (b, mkPair hs2 Seq.empty))
                               $ accDList
                (False,False) -> dappendMap prefix
                               . dappendMap (dsingleMap (b, mkPair hs2 ns2))
                               $ accDList
        pOne :: (HatVal v, HatBaseClass b)
             => (Alg v b -> Alg v b)
             -> Hat
             -> BasePart b
             -> v
             -> DMap (BasePart b) (Pair v)
             -> DMap (BasePart b) (Pair v)
        pOne fn h bp v rest = case fn (v `Single` merge h bp) of
            Zero -> rest
            v2 :@ b2
                | isZeroValue v2 -> rest
                | b2 == (merge h bp) -> Map.insertWith pairAppend bp
                    (if isHat h then HatOne v2 else NotOne v2) . rest
                | isHat (hat b2) -> Map.insertWith pairAppend (base b2) (HatOne v2) . rest
                | otherwise -> Map.insertWith pairAppend (base b2) (NotOne v2) . rest

        {-# INLINE q #-}
        q :: (HatVal v, HatBaseClass b)
          => (Alg v b -> Alg v b)
          -> Hat
          -> BasePart b
          -> Seq v
          -> (DMap (BasePart b) (Pair v), Seq v)
        q fn h b vs = Foldable.foldl' (r fn h b) (dnilMap, Seq.empty) vs

        {-# INLINE r #-}
        r  :: (HatVal v, HatBaseClass b)
           => (Alg v b -> Alg v b)
           -> Hat
           -> BasePart b
           -> (DMap (BasePart b) (Pair v), Seq v)
           -> v
           -> (DMap (BasePart b) (Pair v), Seq v)
        r fn h b (dlAcc,vsAcc) v = case fn (v`Single`(merge h b)) of
                            Zero   ->  (dlAcc, vsAcc)
                            ------------------------------------------------------------------
                            v2:@b2
                                | isZeroValue v2 ->  (dlAcc, vsAcc)
                                -- Structural equality: a wildcard in a ledger base is
                                -- a value, so rewriting it to (or from) a concrete
                                -- element changes the base.
                                | b2 == (merge h b) -> (dlAcc, vsAcc Seq.|> v2)
                                | isHat (hat b2)     -> (dappendMap dlAcc (dsingleMap ( base b2
                                                                          ,HatOne v2))
                                                        ,vsAcc )
                                | otherwise          -> (dappendMap dlAcc (dsingleMap ( base b2
                                                                          ,NotOne v2 ))
                                                        ,vsAcc )

-- | Map every posting to exactly one posting. The typed form of 'map'.
mapPosting :: (HatVal v, HatVal v2, HatBaseClass b, HatBaseClass b2)
           => (v -> b -> (v2, b2)) -> Alg v b -> Alg v2 b2
mapPosting f = mapMaybePosting (\v b -> Just (f v b))

-- | Map each term to at most one term. 'Nothing' drops the term, and '(.@)'
-- normalizes a zero value. The traversal orders base keys with the same hash
-- by 'Ord', so equal inputs give equal results with the same
-- equality-preserving function.
mapMaybePosting :: (HatVal v, HatVal v2, HatBaseClass b, HatBaseClass b2)
                => (v -> b -> Maybe (v2, b2)) -> Alg v b -> Alg v2 b2
mapMaybePosting _ Zero = Zero
mapMaybePosting f (v :@ b) = case f v b of
    Nothing       -> Zero
    Just (v2, b2) -> v2 .@ b2
mapMaybePosting f (AsMap m _) =
    mkAlgFromMap $ foldrHashMapByHash addPair id m Map.empty
  where
    {-# INLINE addPair #-}
    addPair bp (HatOne v) accDMap = mapOne (merge Hat bp) id v . accDMap
    addPair bp (NotOne v) accDMap = mapOne (merge Not bp) id v . accDMap
    addPair bp (PairSeq hs ns) accDMap =
        mapSide Hat bp hs . mapSide Not bp ns . accDMap

    {-# INLINE mapSide #-}
    mapSide h bp = Foldable.foldl' (mapOne (merge h bp)) id

    {-# INLINE mapOne #-}
    mapOne b dlAcc v = case f v b of
        Nothing       -> dlAcc
        Just (v2, b2) -> case v2 .@ b2 of
            Zero       -> dlAcc
            v3 :@ b3   -> dlAcc . Map.insertWith pairAppend (base b3) (postingPair v3 b3)
            AsMap _ _   -> dlAcc

    {-# INLINE postingPair #-}
    postingPair v b
        | isHat (hat b) = HatOne v
        | otherwise     = NotOne v

-- Difference-map (endo) used by 'map' to accumulate Liner rebuilds in O(1).
-- NB. The plain difference-list helpers (dnil/dappend/dsingle/dToList/dFromList)
-- and the unused 'DList' type alias were removed as dead code: only the DMap
-- variants (dnilMap/dappendMap/dsingleMap, defined locally in 'map') are used.
type DMap k v = Map.HashMap k v -> Map.HashMap k v

{-# INLINE filter #-}
-- | filter
-- Complexity: O(s), where s is total number of scalar entries.
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> filter (isHat . _hatBase) $ x .+ y
-- 1.00:@Hat:<Yen .+ 2.00:@Hat:<Amount
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> filter ((1 <). _val) $ x .+ y
-- 2.00:@Not:<Yen .+ 2.00:@Hat:<Amount


filter :: forall v b. (HatVal v, HatBaseClass b) => (Alg v b -> Bool) -> Alg v b -> Alg v b
filter _ Zero                 = Zero
filter f (v:@b) | f (v`Single`b)    = v`Single`b
                | otherwise   = Zero

filter f (AsMap m _) =
    let selected = Map.mapMaybeWithKey select m
    in if Map.null selected then Zero else linerFromMap selected
  where
    select :: BasePart b -> Pair v -> Maybe (Pair v)
    select bp pair =
        let kept = filterPair (accept Hat bp) (accept Not bp) pair
        in if pairNull kept then Nothing else Just kept
    accept :: Hat -> BasePart b -> v -> Bool
    accept h bp val = f (val `Single` merge h bp)

------------------------------------------------------------
-- | Relabel the /base part/ of every term, preserving the Hat\/Not structure
-- and the redundancy (the ordered Hat- and Not-side sequences). Only the
-- 'BasePart' is rewritten by @f@; the Hat\/Not side and the values are untouched.
-- When @f@ maps two distinct base parts onto the same target, their sequences are
-- concatenated (pair-append), so no value is lost — hence @'norm'@ is preserved.
-- Preserving wildcards (@(.#)@) is the caller's responsibility (in @f@).
--
-- == Laws and their layer of validity
--
-- On the full subcategory of 'HatBaseClass' bases, this relabelling is a
-- functor only after observing an algebra through ℘, where ℘ forgets sequence
-- order but retains, for every full Hat\/Not base, the multiset of values.
-- The functor and additive laws at this layer are:
--
-- * For valid algebras, @mapBasePart id x == x@. When rebuilding a one-term
--   'Liner' as a 'Single', 'Eq' compares the same value and hat base.
-- * @mapBasePart (g . f) x@ and
--   @mapBasePart g (mapBasePart f x)@ are equal through ℘, but need not be raw
--   equal.
-- * @mapBasePart f (x .+ y)@ and
--   @mapBasePart f x .+ mapBasePart f y@ are equal through ℘, but need not be
--   raw equal.
-- * @norm (mapBasePart f x) == norm x@ for exact additive value types. For
--   floating-point values, regrouping after collisions has the usual rounding
--   caveat.
-- * @mapBasePart f ((.^) x) == (.^) (mapBasePart f x)@ (raw).
-- * Algebraically, @bar (mapBasePart f (bar x))@ and
--   @bar (mapBasePart f x)@ are equal through ℘ whenever the implementation's
--   rounding of a source-base residual does not change the cancellation after
--   relabelling (always on exact values).
--
-- In particular, @mapBasePart f (bar x) == bar (mapBasePart f x)@ is false in
-- general: distinct source bases may merge after relabeling. The traversal
-- preserves every value and visits source keys with the same hash in 'Ord'
-- order. For lawful values and bases and an equality-preserving @f@,
-- @x == y@ implies @mapBasePart f x == mapBasePart f y@.
--
-- Complexity: linear in the number of base keys, plus sorting within
-- collisions. The result builds its component index on demand.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> mapBasePart id (10.@Hat:<Yen :: T) :: T
-- 10.00:@Hat:<Yen
--
-- >>> norm (mapBasePart (const Amount) (10.@Not:<Yen .+ 5.@Not:<Dollar :: T) :: T)
-- 15.0
mapBasePart :: (HatVal v, HatBaseClass b, HatBaseClass b')
            => (BasePart b -> BasePart b') -> Alg v b -> Alg v b'
mapBasePart _ Zero     = Zero
mapBasePart f (v :@ b) = singleton v (merge (hat b) (f (base b)))
mapBasePart f (Small tree terms) = remapParts f (Short tree terms)
mapBasePart f (Blocks parts) = remapParts f parts
mapBasePart f (Liner m _) = mkAlgFromMap (relabelMap f m)

relabelTerm :: (HatBaseClass b, HatBaseClass c)
            => (BasePart b -> BasePart c) -> C.Term v b -> C.Term v c
relabelTerm f (C.Term v b) = C.Term v (merge (hat b) (f (base b)))

-- | When source bases relabel to the same target, prepend each newly visited pair.
relabelMap :: (Ord bp, Hashable bp, Eq out, Hashable out)
           => (bp -> out) -> Map.HashMap bp (Pair v) -> Map.HashMap out (Pair v)
relabelMap f = foldlHashMapByHash
    (\acc bp p -> Map.insertWith pairAppend (f bp) p acc) Map.empty

-- | Include the keys used to replay edge insertions. A key saved on the first
-- update can have a different visible label from the key in either edge map.
foldSourceKeys :: HatBaseClass b
               => (s -> BasePart b -> s) -> s -> Part v b -> s
foldSourceKeys add = visit
  where
    visit z (Packed batch) = C.foldBatch (\a _ bp _ -> add a bp) z batch
    visit z (Short _ terms) = V.foldl' (\a (C.Term _ b) -> add a (base b)) z terms
    visit z (Loose pairs) = keysOf z pairs
    visit z (Joined l r) = visit (visit z l) r
    visit z (Updated parent before after keys) =
        Foldable.foldl' add (keysOf (visit (keysOf z before) parent) after) keys
    keysOf z (IndexedPairs m _) = Map.foldlWithKey' (\a bp _ -> add a bp) z m

-- | A leaf with observably different representatives needs the native
-- representative before an arbitrary function can inspect its payload.
canonicalLeaf :: forall v b. (HatVal v, HatBaseClass b) => Part v b -> Part v b
canonicalLeaf p@(Packed batch) | C.canonicalPosition batch = p
canonicalLeaf p
    | Maybe.isJust (foldSourceKeys remember (Just M.empty) p) = p
    | otherwise = Loose (indexed (_realg (materialize (Blocks p))))
  where
    remember Nothing _ = Nothing
    remember (Just seen) bp = case M.lookup bp seen of
        Nothing -> Just (M.insert bp bp seen)
        Just prior | C.sameBasis prior bp -> Just seen
        _ -> Nothing

-- | Associate each target with its sole source, or Nothing for a collision.
keyImages :: (HatBaseClass b, Ord out)
          => (BasePart b -> out) -> Part v b -> M.Map out (Maybe (BasePart b))
keyImages f = foldSourceKeys add M.empty
  where
    add images bp = M.insertWith agree (f bp) (Just bp) images
    agree a b | a == b = a
              | otherwise = Nothing

remapParts :: forall v b c. (HatVal v, HatBaseClass b, HatBaseClass c)
           => (BasePart b -> BasePart c) -> Part v b -> Alg v c
remapParts f parts
    | not (C.supportsColumnMap f) =
        mkAlgFromMap (relabelMap f (_realg (materialize (Blocks parts))))
remapParts f parts = case result of
    Short tree terms -> Small tree terms
    Loose (IndexedPairs m _) -> mkAlgFromMap m
    mappedPart -> Blocks mappedPart
  where
    result = case parts of
        Joined{} -> remapJoined f parts
        Updated{} -> remapJoined f parts
        Loose{} -> go parts
        _ -> go (canonicalLeaf parts)
    go source@(Packed batch) = case C.mapBatchBases f batch of
        Just (out, certified) | certified || all Maybe.isJust (keyImages f source) -> Packed out
        _ -> fallback source
    go source@(Short tree terms)
        | all Maybe.isJust (keyImages f source) = Short tree (V.map (relabelTerm f) terms)
        | otherwise = fallback source
    go (Loose pairs) = Loose (mapped pairs)
    go tree = remapJoined f tree

    mapped (IndexedPairs m _) = indexed (relabelMap f m)
    -- materialize on Blocks always yields a Liner. Keep even legacy empty or
    -- singleton pairs intact until the enclosing expression has been combined.
    fallback part = Loose (indexed (relabelMap f (_realg (materialize (Blocks part)))))

-- | Choose the representatives of all source keys before applying f. For
-- non-injective images, the first and last leaf containing each collision
-- identify the smallest subtree that must replay the old append order.
remapJoined :: forall v b c. (HatVal v, HatBaseClass b, HatBaseClass c)
            => (BasePart b -> BasePart c) -> Part v b -> Part v c
remapJoined f root
    | Map.size images == Map.size owners = injective root
    | otherwise = apply 0 root (Map.elems ranges)
  where
    representatives = restorePartsWith packedKeys (Map.map (const ())) const (\_ _ -> ()) root
    packedKeys = summarizeBatch (\() _ -> ()) () (\_ () -> ()) const
    images = Map.mapWithKey (\bp _ -> f bp) representatives
    imageOf bp = images Map.! bp
    owners = Map.foldlWithKey' (\m _ target -> Map.insertWith (\_ _ -> True) target False m)
                Map.empty images

    ~(_,ranges) = locate 0 Map.empty root
    locate i acc (Joined l r) =
        let (next,left) = locate i acc l in locate next left r
    locate i acc (Updated parent before after keys) =
        let addEdge = Map.foldlWithKey' (\m bp _ -> record i m bp)
            IndexedPairs pre _ = before
            IndexedPairs post _ = after
            edges = Foldable.foldl' (record i) (addEdge (addEdge acc pre) post) keys
        in locate (i+1) edges parent
    locate i acc leaf = (i+1, foldSourceKeys (record i) acc leaf)
    record i m bp
        | Map.lookup target owners == Just True =
            Map.insertWith (\(_,end) (start,_) -> (start,end)) target (i,i) m
        | otherwise = m
      where target = imageOf bp

    leaves :: Part v b -> Int
    leaves (Joined l r) = leaves l + leaves r
    leaves (Updated parent _ _ _) = 1 + leaves parent
    leaves _ = 1
    apply _ part [] = injective part
    apply i part@(Joined l r) conflicts
        | any (\(lo,hi) -> lo < mid && mid <= hi) conflicts = fallback part
        | otherwise = Joined (apply i l (L.filter ((<mid) . snd) conflicts))
                             (apply mid r (L.filter ((>=mid) . fst) conflicts))
      where mid = i + leaves l
    apply i part@(Updated parent before after keys) conflicts
        | any ((== i) . fst) conflicts = fallback part
        | otherwise = Updated (apply (i+1) parent conflicts) (mapped before) (mapped after) (fmap imageOf keys)
    apply _ part _ = fallback part

    injective part@(Packed batch) = case C.mapBatchBases imageOf batch of
        Just (out, _) -> Packed out
        Nothing -> fallback part
    injective (Short tree terms) = Short tree (V.map (relabelTerm imageOf) terms)
    injective (Loose pairs) = Loose (mapped pairs)
    injective (Joined l r) = Joined (injective l) (injective r)
    injective (Updated parent pre post keys) =
        Updated (injective parent) (mapped pre) (mapped post) (fmap imageOf keys)
    mapped (IndexedPairs m _) = indexed (relabelMap imageOf m)
    fallback part = Loose (indexed (relabelMap imageOf (_realg (materialize (Blocks part)))))

------------------------------------------------------------
-- | Free extension: substitute every scalar entry @v :\@ b@ by the algebra
-- @h v b@ and merge the results with @('.+')@.
--
-- Through ℘ (see 'mapBasePart'), 'Alg' is the free commutative monoid on its
-- entries, and @extendBy h@ is the unique ℘-homomorphism that agrees with @h@
-- on the generators. It acts entry by entry in the /redundant/ layer, whereas
-- 'postFromNetBy' first nets through exact, unrounded base residuals and
-- extends from that quotient, as described in its rounding contract.
-- 'mapBasePart' is the special case that keeps the value and the Hat\/Not side
-- and only relabels the base part.
--
-- == Laws and their layer of validity
--
-- ℘ observes, for every full Hat\/Not base, the multiset of values and forgets
-- the per-side sequence order. Through ℘:
--
-- * @extendBy h (x .+ y)@ equals @extendBy h x .+ extendBy h y@.
-- * For valid algebras, @extendBy (.\@) x == x@. The substitution rebuilds
--   each @v :\@ b@ term and the fold preserves the order of values on each
--   Hat and Not side of a base.
-- * @mapBasePart f x@ equals
--   @extendBy (\\v b -> v :\@ merge (hat b) (f (base b))) x@.
-- * @norm (extendBy h x)@ equals the sum of @norm (h v b)@ over the entries of
--   @x@ (exact additive value types; floating-point values carry the usual
--   rounding caveat). In particular, for exact additive value types, @norm@
--   is preserved whenever every @h v b@ has norm @v@. Rounded norms alone
--   do not suffice: with T = 2^53, replace a Not T posting by Not T and Not 1,
--   and preserve a separate Not 1 posting. Each replacement has the original
--   rounded norm, but the total norm changes from T to T+2.
--
-- Zero-valued entries are skipped, as in 'foldEntries'. Well-formedness of the
-- algebras returned by @h@ (non-negative, finite values) is the caller's
-- responsibility: build them with @(.\@)@ rather than the raw constructor.
-- The traversal visits base keys with the same hash in 'Ord' order.
-- For lawful values and bases and an equality-preserving @h@,
-- @x == y@ implies @extendBy h x == extendBy h y@.
--
-- Complexity: O(n · cost(h)) plus the cost of the @('.+')@ merges and
-- sorting within collisions, in one pass over the entries.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let split v b = (v / 2) .@ b .+ (v / 2) .@ b :: T
-- >>> norm (extendBy split (10.@Not:<Yen .+ 4.@Hat:<Dollar :: T))
-- 14.0
--
-- >>> extendBy (\v b -> v .@ b .+ v .@ b) (3.@Not:<Yen :: T) == (3.@Not:<Yen .+ 3.@Not:<Yen :: T)
-- True
{-# INLINE extendBy #-}
extendBy :: (HatVal v, HatBaseClass b, HatBaseClass b')
         => (v -> b -> Alg v b') -> Alg v b -> Alg v b'
extendBy h = foldMapEntries (\acc v b -> acc .+ h v b) Zero

------------------------------------------------------------
-- | proj
--
-- Projects an 'Alg' onto the bases matching a query list. The query list is
-- treated as a __set__: duplicate queries, or an exact base that also matches a
-- wildcard query in the same list, select each underlying posting __at most
-- once__ (no double counting). The result is the union of the selected
-- @(base, side)@ cells.
--
-- Wildcards match __one way__: only a wildcard in the /query/ is a pattern
-- (\"any value on this component\"). A wildcard stored in a ledger base is an
-- ordinary value (\"this component does not apply\"): a wildcard query component selects
-- it, a concrete query component does not. The result is the same whether the
-- ledger is a single term or a 'Liner'.
--
-- >>> type Test = Alg Double (HatBase (CountUnit, CountUnit))
-- >>> proj [Not:<(Yen,Yen)] (10.@Not:<(Yen,(.#)) :: Test)
-- 0
--
-- >>> type Test = Alg Double (HatBase (CountUnit, CountUnit))
-- >>> proj [Not:<(Yen,(.#))] (10.@Not:<(Yen,(.#)) :: Test)
-- 10.00:@Not:<(Yen,CountUnit)
--
-- Complexity:
--  exact single-key path: expected O(1)
--  A wildcard query scans all bases once for each index position it first uses.
--  With concrete components it visits at most max(64, smallest matching bucket)
--  candidates. With none it scans the ledger directly. It also scans the ledger
--  if the index was built with an instance of 'HasElementKeys' that divides the
--  query into other components.
--  multi-pattern path: O(sum pattern costs + union costs)
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> proj [Hat:<Yen] $ x .+ y
-- 1.00:@Hat:<Yen
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> proj [HatNot:<Amount] $ x .+ y
-- 2.00:@Hat:<Amount .+ 1.00:@Not:<Amount
--
-- >>> type Test = Alg Double (HatBase (CountUnit, CountUnit))
-- >>> x = 1.@Hat:<(Yen,Yen) .+ 1.@Not:<(Amount,Amount) :: Test
-- >>> y = 2.@Not:<(Yen,Yen) .+ 2.@Hat:<(Dollar,Yen) :: Test
-- >>> proj [Hat:<((.#),Yen)] $ x .+ y
-- 1.00:@Hat:<(Yen,Yen) .+ 2.00:@Hat:<(Dollar,Yen)
--
-- >>> type Test = HatBase CountUnit
-- >>> compareHatBase (Not:<(.#) :: Test) (Not:<Yen :: Test)
-- EQ
--
-- >>> type Test = Alg Double (HatBase CountUnit)
-- >>> x = 1.@Hat:<Yen .+ 1.@Not:<Amount :: Test
-- >>> y = 2.@Not:<Yen .+ 2.@Hat:<Amount :: Test
-- >>> proj [Not:<(.#)] $ x .+ y
-- 2.00:@Not:<Yen .+ 1.00:@Not:<Amount
--
------------------------------------------------------------

proj :: (HatVal v, HatBaseClass b)  => [b] -> Alg v b -> Alg v b
proj []     _         = Zero
proj _     Zero       = Zero
proj [b] (v:@b2)
    | matchesQuery b b2  = v`Single`b2
    | otherwise = Zero
-- Index field bound lazily (@~@) so a concrete (non-wildcard) base never forces
-- the component index (the module is @Strict@; see 'projExactMap').
proj [b] (AsMap m ~idx) =
    mkAlgFromMap $
        if haveWildcard (base b)
            then projWildMap  b m idx
            else projExactMap b m
proj (b:bs) (v:@b2)
    |  matchesQuery b b2 = v`Single`b2
    | otherwise       = proj bs (v`Single`b2)
-- Multi-pattern path: the query list is treated as a /set/. Overlapping or
-- duplicate queries (e.g. a duplicated base, or an exact base subsumed by a
-- wildcard) select the same posting only once. Per-base results are merged
-- with 'pairUnion' (set union of the selected sides) rather than @pairAppend@
-- (concatenation), so no posting is double counted.
proj (b:bs) (AsMap m ~idx) =
    mkAlgFromMap $
        L.foldl'
            (\acc q -> Map.unionWith pairUnion acc
                 (if haveWildcard (base q)
                     then projWildMap  q m idx
                     else projExactMap q m))
            Map.empty
            (b:bs)

{-# INLINE choosePairByHat #-}
-- | Complexity: O(1)
choosePairByHat :: Hat -> Pair v -> Pair v
choosePairByHat HatNot p = p
choosePairByHat Hat p@(HatOne _) = p
choosePairByHat Not p@(NotOne _) = p
choosePairByHat Hat (NotOne _) = nullPair
choosePairByHat Not (HatOne _) = nullPair
choosePairByHat Hat (PairSeq hs _) = mkPair hs Seq.empty
choosePairByHat Not (PairSeq _ ns) = mkPair Seq.empty ns

{-# INLINE projExactMap #-}
-- | Look up the query base directly in the ledger. The result uses the
-- query key and leaves the component index unevaluated. Expected O(1).
projExactMap
    :: (HatBaseClass b)
    => b
    -> Map.HashMap (BasePart b) (Pair v)
    -> Map.HashMap (BasePart b) (Pair v)
projExactMap b m = case Map.lookup bp m of
        Nothing -> Map.empty
        Just p  -> case choosePairByHat h p of
            selected | pairNull selected -> Map.empty
                     | otherwise -> Map.singleton bp selected
  where
    !bp = base b
    !h  = hat b

{-# INLINE projWildMap #-}
-- | Project a wildcard pattern in ledger traversal order. With no concrete
-- components, scan the ledger directly. Otherwise verify the other concrete
-- components and the whole base before looking up the selected sides.
projWildMap
    :: HatBaseClass b
    => b
    -> Map.HashMap (BasePart b) (Pair v)
    -> AxisIndex (BasePart b)
    -> Map.HashMap (BasePart b) (Pair v)
projWildMap = foldWildPairs (\acc key pair -> Map.insert key pair acc) Map.empty

{-# INLINE foldWildPairs #-}
foldWildPairs :: HatBaseClass b
              => (a -> BasePart b -> Pair v -> a) -> a -> b
              -> Map.HashMap (BasePart b) (Pair v) -> AxisIndex (BasePart b) -> a
foldWildPairs emit start b m ~idx = case concrete of
    first : rest | AxisIndex divide axes <- idx
                 , C.sameObject divide toElementKeys || divide bp == keys ->
        let (position, (_, candidates)) = choose axes (bucket axes first) rest
            others = [(i, key) | (i, key) <- concrete, i /= position]
            visit acc entry
                | componentsMatch others (toElementKeys entry)
                , matchesQuery bp entry
                , Just pair <- Map.lookup entry m = insertSides acc entry pair
                | otherwise = acc
        in L.foldl' visit start candidates
    _ -> Map.foldlWithKey' scan start m
  where
    bp = base b
    keys = toElementKeys bp
    concrete = [(i, key) | (i, key@(ElementKey value)) <- zip [0 ..] keys,
                            not (haveWildcard value)]

    bucket axes (i, key) = case drop i axes of
        byKey : _ -> (i, Map.lookupDefault (0, []) key byKey)
        []        -> (i, (0, []))

    choose axes best@(_, (count, _)) remaining
        | count <= 64 = best
        | otherwise = case remaining of
            [] -> best
            next : more -> case bucket axes next of
                candidate@(_, (n, _)) | n < count -> choose axes candidate more
                _ -> choose axes best more

    -- Without concrete components, do not allocate the components of each entry.
    scan acc entry pair
        | matchesQuery bp entry
        , null concrete || componentsMatch concrete (toElementKeys entry) =
            insertSides acc entry pair
        | otherwise = acc

    insertSides acc entry pair = case choosePairByHat (hat b) pair of
        selected | pairNull selected -> acc
                 | otherwise -> emit acc entry selected

-- | Compare concrete components in position order, traversing the entry once.
componentsMatch :: [(Int, ElementKey)] -> [ElementKey] -> Bool
componentsMatch required ~entry = go 0 required entry
  where
    go _ [] ~_ = True
    go offset ((i, key) : rest) keys = case drop (i - offset) keys of
        actual : more -> key == actual && go (i + 1) rest more
        []            -> False

{-# INLINE mkAlgFromMap #-}
-- | Inspect the map shape and attach a lazy index to a multi-term result.
mkAlgFromMap :: (HatVal v, HatBaseClass b) => Map.HashMap (BasePart b) (Pair v) -> Alg v b
mkAlgFromMap m
    | Map.null m = Zero
    | otherwise  = case Map.toList m of
        [(b, p)] -> Maybe.fromMaybe (linerFromMap $ Map.singleton b p) (singlePairToAlg b p)
        _        -> linerFromMap m

{-# INLINE singlePairToAlg #-}
-- | Complexity: O(1)
singlePairToAlg :: (HatVal v, HatBaseClass b) => BasePart b -> Pair v -> Maybe (Alg v b)
singlePairToAlg b (HatOne v) = Just (v `Single` merge Hat b)
singlePairToAlg b (NotOne v) = Just (v `Single` merge Not b)
singlePairToAlg _ (PairSeq _ _) = Nothing

------------------------------------------------------------------

-- | Bar-netted norm of a projection. The query list is treated as a __set__
-- (see 'proj'): overlapping or duplicate queries do not double count.
--
-- Note the semantics include the @bar@ netting: each projected base is reduced
-- to the non-negative net of its hat and not sides. On exact values
--
-- @projNetNorm bs x == norm (bar (proj bs x))@
--
-- which is /not/ the same as @norm (proj bs x)@ when a base carries both sides.
-- The implementation adds the unrounded per-base residuals and rounds once,
-- whereas @norm (bar (proj bs x))@ rounds each base first; for floating-point
-- types the two can differ (residuals @2^53 + 1@ and @1@ give @2^53 + 2@ here
-- and @2^53@ there).
--
-- Wildcards match one way, as in 'proj': a concrete query component does not match
-- a wildcard stored in a ledger base.
-- On a ledger that retains complete bases, this nets only within each projected full
-- base; it does not cancel across different bases. Use 'balanceMapBy' or
-- 'netPairMapBy' for net amounts by group.
-- Sums are exact over the given postings and the output is rounded once; sides
-- cancel only when they are exactly equal.
--
-- Complexity: O(cost(proj) + cost(bar) + cost(norm)).
{-# SPECIALIZE projNetNorm :: HatBaseClass b => [b] -> Alg Double b -> Double #-}
{-# SPECIALIZE projNetNorm :: HatBaseClass b => [b] -> Alg MoneyDouble b -> MoneyDouble #-}
{-# SPECIALIZE projNetNorm :: HatBaseClass b => [b] -> Alg MoneyDecimal b -> MoneyDecimal #-}
projNetNorm :: (HatVal n, HatBaseClass b) => [b] -> Alg n b -> n
projNetNorm queries = roundAccum . projectedNetState queries

-- | Indexed projection followed by exact base-local netting, without rounding.
projectedNetState :: (HatVal n, HatBaseClass b) => [b] -> Alg n b -> Accum n
{-# INLINE projectedNetState #-}
projectedNetState [] _ = emptyAccum
projectedNetState _ Zero = emptyAccum
projectedNetState bs (v :@ b)
    | L.any (`matchesQuery` b) bs = addAccum v emptyAccum
    | otherwise        = emptyAccum
projectedNetState bs (Blocks parts)
    | any (C.supplementaryQuery . base) bs = representativeProjection bs $
        restoreParts (Map.map pairStates) mergeSides singletonSides parts
projectedNetState bs (Small origin terms)
    | any (C.supplementaryQuery . base) bs = representativeProjection bs $
        shortMapWith mergeSides singletonSides origin terms
projectedNetState bs (Blocks parts) = foldResiduals addMagnitude emptyAccum $
    foldParts (C.foldSelected patterns (flip addAccum) emptyAccum residualGroup) short loose [] parts
  where
    patterns = [(hat b, base b) | b <- bs]
    entry acc h bp v = residualGroup acc h bp (addAccum v emptyAccum)
    short = V.foldl' (\a (C.Term v b) -> if any (\q -> matchesShort q b) bs
                    then entry a (hat b) (base b) v else a)
    loose acc (IndexedPairs m ~idx) | [q] <- bs =
        if haveWildcard (base q) then foldWildPairs combine acc q m idx
        else case Map.lookup (base q) m of
            Nothing -> acc
            Just p -> let selected = choosePairByHat (hat q) p
                      in if pairNull selected then acc else combine acc (base q) selected
    loose acc (IndexedPairs m ~idx) = Map.foldlWithKey' combine acc $
        L.foldl' (\a q -> Map.unionWith pairUnion a $
            if haveWildcard (base q) then projWildMap q m idx else projExactMap q m) Map.empty bs
    combine a bp p = (bp,netPairState p) : a
projectedNetState bs (Small _ terms) = foldResiduals addMagnitude emptyAccum $
    V.foldl' (\a (C.Term v b) -> if any (\q -> matchesShort q b) bs
                    then residualGroup a (hat b) (base b) (addAccum v emptyAccum) else a) [] terms
-- Index field bound lazily (@~@); a concrete base uses 'projExactMap' (a plain
-- 'Map.lookup') and never forces the component index. See 'projExactMap'.
projectedNetState [b] (AsMap m ~idx) =
    foldProjectedState $
        if haveWildcard (base b)
            then projWildMap  b m idx
            else projExactMap b m
-- Multi-pattern path: the query list is a /set/ (see 'proj'). Per-base results
-- are merged with 'pairUnion' so overlapping/duplicate queries do not double
-- count. Note 'projectedNetState' returns a bar-netted norm: each base contributes its
-- unrounded residual, and the residuals are rounded once at the end.
projectedNetState bs (AsMap m ~idx) =
    foldProjectedState $
        L.foldl'
            (\acc q -> Map.unionWith pairUnion acc
                 (if haveWildcard (base q)
                     then projWildMap  q m idx
                     else projExactMap q m))
            Map.empty
            bs

singletonSides :: HatVal n => Hat -> n -> (Accum n, Accum n)
singletonSides h v | h == Hat = (addAccum v emptyAccum, emptyAccum)
                   | otherwise = (emptyAccum, addAccum v emptyAccum)

mergeSides :: HatVal n => (Accum n, Accum n) -> (Accum n, Accum n) -> (Accum n, Accum n)
mergeSides (h,n) (h',n') = let !hs = mergeAccum h h'
                               !ns = mergeAccum n n'
                           in (hs,ns)

representativeProjection :: (HatVal n, HatBaseClass b)
                         => [b] -> Map.HashMap (BasePart b) (Accum n, Accum n) -> Accum n
representativeProjection qs = Map.foldlWithKey' collect emptyAccum
  where
    collect total bp (h,n) =
        let selected side = any (\q -> matchesShort q (merge side bp)) qs
            residual = mergeAccum (if selected Not then n else emptyAccum)
                                  (if selected Hat then negateAccum h else emptyAccum)
        in mergeAccum total (if signAccum residual == Just LT then negateAccum residual else residual)

-- | Short operands represent map rows, including the indexed wildcard rule
-- for bases that expose a ragged list of component keys.
matchesShort :: HatBaseClass b => b -> b -> Bool
matchesShort q b
    | hat q /= HatNot && hat q /= hat b = False
    | not (haveWildcard query) = query == entry
    | otherwise = matchesQuery query entry && componentsMatch concrete (toElementKeys entry)
  where
    query = base q
    entry = base b
    concrete = [(i,k) | (i,k@(ElementKey x)) <- zip [0..] (toElementKeys query), not (haveWildcard x)]

{-# INLINE residualGroup #-}
residualGroup :: HatVal n => [(bp, Accum n)] -> Hat -> bp -> Accum n -> [(bp, Accum n)]
residualGroup groups side bp amount = (bp, signed) : groups
  where signed = if side == Hat then negateAccum amount else amount

data ResidualSlot k v = Vacant | Occupied !k !v

-- A single matching base needs only its exact sum. For multiple bases,
-- accumulate in private mutable slots and resolve hash collisions by equality.
{-# INLINABLE foldResiduals #-}
foldResiduals :: (Eq k, Hashable k, HatVal n)
              => (a -> k -> Accum n -> a) -> a -> [(k,Accum n)] -> a
foldResiduals emit start [] = start
foldResiduals emit start ((k,s):rest)
    | all ((== k) . fst) rest = emit start k (L.foldl' (\z (_,v) -> mergeAccum z v) s rest)
    | otherwise = runST $ do
        -- At most one new slot per remaining group; one empty slot always remains.
        let n = length rest
            slots = n + n `quot` 2 + 2
        cells <- MV.replicate slots Vacant
        let insert key amount = probe (hash key `mod` slots)
              where
                probe i = do
                    slot <- MV.read cells i
                    case slot of
                        Vacant -> MV.write cells i $! Occupied key amount
                        Occupied old total
                            | old == key -> MV.write cells i $! Occupied old (mergeAccum total amount)
                            | otherwise -> probe (if i+1 == slots then 0 else i+1)
            visit i !z
                | i == slots = pure z
                | otherwise = do
                    slot <- MV.read cells i
                    case slot of
                        Vacant -> visit (i+1) z
                        Occupied key amount -> visit (i+1) (emit z key amount)
        insert k s
        mapM_ (uncurry insert) rest
        visit 0 start

{-# INLINE addMagnitude #-}
addMagnitude :: HatVal n => Accum n -> k -> Accum n -> Accum n
addMagnitude z _ s = mergeAccum z (if signAccum s == Just LT then negateAccum s else s)

{-# INLINE foldProjectedNorm #-}
-- | Complexity: O(k), where k is the number of projected base keys.
foldProjectedNorm :: (HatVal n) => Map.HashMap k (Pair n) -> n
foldProjectedNorm = roundAccum . foldProjectedState

-- | Merge projected base residuals before rounding the requested output.
foldProjectedState :: HatVal n => Map.HashMap k (Pair n) -> Accum n
{-# INLINE foldProjectedState #-}
foldProjectedState = Map.foldl' (\total pair ->
    let state = netPairState pair
    in mergeAccum total (case signAccum state of
        Just LT -> negateAccum state
        _       -> state)) emptyAccum

{-# INLINE barNormPair #-}
-- | Round the exact magnitude of one base's residual.
barNormPair :: HatVal n => Pair n -> n
barNormPair pair = case signAccum state of
    Just LT -> roundAccum (negateAccum state)
    _       -> roundAccum state
  where
    state = netPairState pair


-- | Compute the net balance as the difference of two projections.
-- @balanceBy plusBases minusBases alg@ computes
-- @projNetNorm plusBases alg - projNetNorm minusBases alg@ on exact values.
-- The implementation takes the exact difference of the two unrounded projected
-- residuals and rounds once, so it is not the difference of two rounded
-- 'projNetNorm' results.
--
-- Useful for calculating stock quantities, profits, etc.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let alg = 100 .@ Not:<Yen .+ 30 .@ Hat:<Yen :: T
-- >>> balanceBy [Not:<Yen] [Hat:<Yen] alg
-- 70.0
--
-- >>> balanceBy [Hat:<Yen] [Not:<Yen] alg
-- -70.0
{-# SPECIALIZE balanceBy :: HatBaseClass b => [b] -> [b] -> Alg Double b -> Double #-}
{-# SPECIALIZE balanceBy :: HatBaseClass b => [b] -> [b] -> Alg MoneyDouble b -> MoneyDouble #-}
{-# SPECIALIZE balanceBy :: HatBaseClass b => [b] -> [b] -> Alg MoneyDecimal b -> MoneyDecimal #-}
balanceBy :: (HatVal n, HatBaseClass b) => [b] -> [b] -> Alg n b -> n
balanceBy [plus] [minus] (Blocks parts)
    | hat plus == Not, hat minus == Hat
    , not (haveWildcard key), not (haveWildcard (base minus)), key == base minus =
        let (h,n) = foldParts packed short loose (emptyAccum, emptyAccum) parts
        in roundAccum (mergeAccum (addMagnitude emptyAccum () n)
                          (negateAccum (addMagnitude emptyAccum () (negateAccum h))))
  where
    key = base plus
    packed = C.foldExact key entry
    entry (h,n) mark value
        | mark == Hat = let !total = addAccum value h in (total,n)
        | otherwise = let !total = addAccum value n in (h,total)
    short = V.foldl' (\z (C.Term amount b) -> if hat b /= HatNot && base b == key
        then entry z (hat b) amount else z)
    loose z (IndexedPairs m _) = case Map.lookup key m of
        Just pair -> mergeSides z (pairStates pair)
        Nothing -> z
balanceBy plusBases minusBases alg =
    roundAccum (mergeAccum (projectedNetState plusBases alg)
        (negateAccum (projectedNetState minusBases alg)))

-- Keep the native full-base representatives and hash traversal order before
-- projecting an arbitrary key. Both can be observed by a label-sensitive
-- projection or by the representative of an ordered output bucket.
foldBucketStates :: (HatVal v, HatBaseClass b)
                 => (s -> BasePart b -> Accum v -> s) -> s -> Alg v b -> s
foldBucketStates collect initial (Blocks parts) =
    foldExactBuckets collect initial sums original
  where
    sums = restorePartsWith packed (Map.map netPairState) mergeAccum signedTerm parts
    packed = summarizeBatch (flip addAccum) emptyAccum signSide mergeAccum
    ~original = restoreParts id pairAppend sidePair parts
foldBucketStates collect initial (Small origin terms) =
    foldExactBuckets collect initial (shortMapWith mergeAccum signedTerm origin terms)
        (shortMapWith pairAppend sidePair origin terms)
foldBucketStates collect initial alg =
    foldPairsWith Map.foldlWithKey' (\z bp pair -> collect z bp (netPairState pair)) initial alg

-- Unchecked legacy pairs can contain distinct NaN payloads. IEEE addition
-- can select a different payload on reassociation, so replay the original
-- pair order only if the projection demands an unordered residual.
foldExactBuckets :: (HatVal v, Eq bp, Hashable bp)
                 => (a -> bp -> Accum v -> a) -> a -> Map.HashMap bp (Accum v)
                 -> Map.HashMap bp (Pair v) -> a
foldExactBuckets collect initial totals ~original = Map.foldlWithKey' visit initial totals
  where
    visit z bp state = collect z bp $
        if signAccum state == Nothing then netPairState (original Map.! bp) else state

signSide :: HatVal v => Hat -> Accum v -> Accum v
signSide Hat = negateAccum
signSide _ = id

signedTerm :: HatVal v => Hat -> v -> Accum v
signedTerm side v = signSide side (addAccum v emptyAccum)

-- | Aggregate the net balance of an 'Alg' by a key, in a single pass.
--
-- @balanceMapBy keyOf@ is the bucketed form of 'balanceBy': for every entry it
-- projects the (side-stripped) 'BasePart' to a bucket key with @keyOf@ ('Nothing'
-- drops the entry), and nets each bucket using the Hat\/Not convention (Not adds,
-- Hat subtracts) — on exact values, @projNetNorm [Not:<k] - projNetNorm [Hat:<k]@
-- per key. The implementation takes the exact signed sum and rounds once, so with
-- floating-point values it is not the difference of two rounded 'projNetNorm'
-- results.
-- @keyOf@ sees only the 'BasePart', not the Hat\/Not side, so it cannot split one
-- key across sides. Equal bases must give equal results under @keyOf@.
--
-- This replaces @[ (k, balanceBy [Not:<k] [Hat:<k] alg) | k <- keys ]@ — one
-- wildcard projection per key — with a single fold; both readouts sum exactly
-- before rounding. For per-key reporting over many keys this is the
-- difference between @O(keys * entries)@ and @O(entries)@.
--
-- The values are /signed/ net balances and may be negative, so use a signed value
-- type (e.g. 'Double', @MoneyDouble@, @MoneyDecimal@); a non-negative-only type
-- such as @Number.NonNegative.Double@ is unsuitable here. Keys whose net is zero
-- are kept (like 'foldEntriesToMap'); filter afterwards if undesired.
-- Each key's signed sum (Not minus Hat) is exact over the given postings and
-- rounded once.
--
-- Complexity: O(total number of entries) — a single fold, no per-key projection.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let alg = 100 .@ Not:<Yen .+ 30 .@ Hat:<Yen .+ 50 .@ Not:<Dollar :: T
-- >>> balanceMapBy Just alg
-- fromList [(Yen,70.0),(Dollar,50.0)]
{-# INLINE balanceMapBy #-}
{-# SPECIALIZE balanceMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg Double b -> M.Map k Double #-}
{-# SPECIALIZE balanceMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg MoneyDouble b -> M.Map k MoneyDouble #-}
{-# SPECIALIZE balanceMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg MoneyDecimal b -> M.Map k MoneyDecimal #-}
balanceMapBy :: (HatVal v, HatBaseClass b, Ord k)
             => (BasePart b -> Maybe k) -> Alg v b -> M.Map k v
balanceMapBy keyOf alg = M.map roundAccum $ case alg of
    Blocks parts -> foldParts (C.foldBalanceGroups keyOf insert) short loose M.empty parts
    Small _ terms -> short M.empty terms
    _ -> foldPairsWith Map.foldlWithKey' pair M.empty alg
  where
    insert totals key state = M.insertWith mergeAccum key state totals
    collect totals bp ~state = case keyOf bp of
        Nothing -> totals
        Just key -> insert totals key state
    short = V.foldl' (\z (C.Term v b) -> collect z (base b) (signedTerm (hat b) v))
    loose totals (IndexedPairs m _) = Map.foldlWithKey' pair totals m
    pair z bp p = collect z bp (netPairState p)

-- | Aggregate the per-base /netted/ balance of an 'Alg' by a key, keeping the
-- winning side, in a single pass.
--
-- This is the implementation counterpart of the paper's @def:class-net@
-- (\(\nu_\kappa\)), the __pair__ read-out of the class-net operator:
-- Before rounding, the exact Not-minus-Hat total of each key equals the
-- difference of its two unrounded residual totals. Read a key absent from
-- netPairMapBy as (0,0): balanceMapBy retains zero keys after full cancellation.
-- The equality also holds for
-- the returned values when rounding is the identity on sums and subtraction is
-- exact (MoneyDecimal within its scale limit, or a Rational-backed value type).
-- It does not hold for Double or MoneyDouble: let T = 2^53 and group two
-- distinct bases containing Not T, Not 1 and Hat T under one key. The signed
-- readout is 1, but the pair is (T,T), whose rounded-component difference is 0.
--
-- @netPairMapBy keyOf@ projects each entry's (side-stripped) 'BasePart' to a
-- bucket key with @keyOf@ ('Nothing' drops the entry), and for every key
-- returns a pair @(notTotal, hatTotal)@ built as follows: for each base \(b\)
-- it first nets the two sides (@bar@-like cancellation of the redundant
-- sequences), keeping only the residual on the side that wins, then sums the
-- residuals across all bases mapping to the key —
--
-- \[ \Big( \textstyle\sum_{n_b > h_b} (n_b - h_b),\ \sum_{h_b > n_b} (h_b - n_b) \Big). \]
--
-- This per-base netting is named and documented here — it is /not/ an implicit
-- 'bar'; the function performs exactly the standard-form reduction the name
-- promises, mirroring how 'balanceMapBy' reports a netted read-out.
--
-- __Both components are non-negative__ (consistent with the value domain
-- \(V \subseteq \mathbb{R}_{\ge 0}\)): a base contributes to at most one side,
-- whichever residual is larger. Bases whose two sides are exactly equal
-- contribute nothing. Because of the non-negativity,
-- @netPairMapBy@ is well behaved for non-negative-only value types, whereas the
-- @n - h@ identity on returned values requires a signed value type with exact
-- sums and subtraction, as specified above; a signed floating-point type is
-- insufficient.
-- Each base is netted exactly; the unrounded residuals are merged per key and
-- winning side, and each component is rounded once. Both sides of distinct
-- bases within a key do not cancel.
--
-- Complexity: O(total number of entries) — a single fold over the entries,
-- followed by one collapse over the distinct bases.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let alg = 100 .@ Not:<Yen .+ 30 .@ Hat:<Yen .+ 50 .@ Not:<Dollar :: T
-- >>> netPairMapBy Just alg
-- fromList [(Yen,(70.0,0.0)),(Dollar,(50.0,0.0))]
{-# INLINE netPairMapBy #-}
{-# SPECIALIZE netPairMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg Double b -> M.Map k (Double, Double) #-}
{-# SPECIALIZE netPairMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg MoneyDouble b -> M.Map k (MoneyDouble, MoneyDouble) #-}
{-# SPECIALIZE netPairMapBy :: (HatBaseClass b, Ord k) => (BasePart b -> Maybe k) -> Alg MoneyDecimal b -> M.Map k (MoneyDecimal, MoneyDecimal) #-}
netPairMapBy :: (HatVal v, HatBaseClass b, Ord k)
             => (BasePart b -> Maybe k) -> Alg v b -> M.Map k (v, v)
netPairMapBy keyOf alg = M.map finish $ case alg of
    Liner pairs _ -> Map.foldlWithKey' (\z bp p -> collect z bp (netPairState p)) M.empty pairs
    _ -> foldBucketStates collect M.empty alg
  where
    collect totals basePart state = case keyOf basePart of
        Nothing -> totals
        Just key -> case signAccum state of
                Just EQ -> totals
                Just GT -> M.insertWith combine key (state, emptyAccum) totals
                Just LT -> M.insertWith combine key (emptyAccum, negateAccum state) totals
                Nothing -> M.insertWith combine key (state, state) totals
    combine (!first, !second) (!left, !right) =
        let !notTotal = mergeAccum first left
            !hatTotal = mergeAccum second right
        in (notTotal, hatTotal)
    finish (!first, !second) =
        let !notTotal = roundAccum first
            !hatTotal = roundAccum second
        in (notTotal, hatTotal)

-- | Fold algebra entries into a @Map@, combining values with @(+)@.
--
-- The selector function examines each entry @(v, b)@ and optionally returns
-- a @(key, value)@ pair. Values for duplicate keys are summed.
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let alg = 10 .@ Hat:<Yen .+ 20 .@ Hat:<Dollar .+ 5 .@ Hat:<Yen :: T
-- >>> let f v (Hat :< a) = Just (a, v); f _ _ = Nothing
-- >>> foldEntriesToMap f alg
-- fromList [(Yen,15.0),(Dollar,20.0)]
foldEntriesToMap :: (HatVal v, HatBaseClass b, Ord k)
                 => (v -> b -> Maybe (k, v))
                 -> Alg v b
                 -> M.Map k v
foldEntriesToMap f = foldMapEntries step M.empty
  where
    step acc v b = case f v b of
        Just (k, v') -> M.insertWith (+) k v' acc
        Nothing      -> acc

-- | Quotient decomposition (dec_κ): partition an algebra along the equivalence
-- classes induced by a classifier on the full 'HatBase', in a single pass.
--
-- For each entry, @keyOf@ maps its base (Hat\/Not state included) to a class
-- key; @Nothing@ drops the entry as residual. Each class is returned as an
-- 'Alg' that is exactly the restriction of the input to that class:
-- __redundancy (the per-base value sequences) is fully preserved__ — no 'bar',
-- no 'norm', no aggregation. The pieces reconstruct the input:
-- @mconcat (M.elems (decBy keyOf x)) .+ residual == x@ (up to per-base
-- sequence order).
--
-- This generalizes the decomposition operators of Deguchi & Nakano (1986)
-- ('ExchangeAlgebra.Accounting.Exchange.decR', 'ExchangeAlgebra.Accounting.Exchange.decL',
-- 'ExchangeAlgebra.Accounting.Exchange.decP', and 'ExchangeAlgebra.Accounting.Exchange.decM'
-- are two-class special cases) and replaces
-- per-class projection loops: one pass over the entries instead of one
-- projection query per class.
--
-- Choosing between the per-key family:
--
-- +--------------------+----------------------------------+---------------------+
-- | function           | returns                          | redundancy          |
-- +====================+==================================+=====================+
-- | 'decBy'            | @Map k (Alg v b)@ (structure)    | preserved           |
-- +--------------------+----------------------------------+---------------------+
-- | 'balanceMapBy'     | @Map k v@ (signed net per key)   | lost (bar-like)     |
-- +--------------------+----------------------------------+---------------------+
-- | 'netPairMapBy'     | @Map k (v,v)@ (non-neg net pair) | lost (bar-like)     |
-- +--------------------+----------------------------------+---------------------+
-- | 'foldEntriesToMap' | @Map k v@ (custom collection)    | lost                |
-- +--------------------+----------------------------------+---------------------+
-- | 'mapBasePart'      | @Alg v b'@ (base coarsening π_κ) | preserved           |
-- +--------------------+----------------------------------+---------------------+
--
-- Note on 'bar': @bar@ commutes with 'decBy' componentwise iff @keyOf@ does not
-- distinguish Hat\/Not (i.e. factors through 'base'). Side-sensitive classifiers
-- (such as the ones underlying
-- 'ExchangeAlgebra.Accounting.Exchange.decP'\/'ExchangeAlgebra.Accounting.Exchange.decM' or
-- 'ExchangeAlgebra.Accounting.Exchange.decL'\/'ExchangeAlgebra.Accounting.Exchange.decR') do not
-- commute
-- with @bar@ — netting before or after such a split is a semantic choice.
--
-- Complexity: O(m) over distinct bases (single fold; per-class insert costs
-- O(log k) in the result 'M.Map').
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let alg = 100 .@ Not:<Yen .+ 30 .@ Hat:<Yen .+ 50 .@ Not:<Dollar :: T
-- >>> M.toList (M.map norm (decBy (\(_ :< a) -> Just a) alg))
-- [(Yen,130.0),(Dollar,50.0)]
--
-- >>> M.toList (M.map norm (decBy (\b -> if isHat b then Just () else Nothing) alg))
-- [((),30.0)]
{-# INLINE decBy #-}
decBy :: (HatVal v, HatBaseClass b, Ord k)
      => (b -> Maybe k)
      -> Alg v b
      -> M.Map k (Alg v b)
decBy _  Zero = M.empty
decBy kf a@(v :@ b)
    | isZeroValue v = M.empty
    | otherwise = case kf b of
        Nothing -> M.empty
        Just k  -> M.singleton k a
decBy kf (AsMap m _) =
    M.map mkAlgFromMap (Map.foldlWithKey' step M.empty m)
  where
    step !acc !bp p@(HatOne _) = insertSide (merge Hat bp) bp p acc
    step !acc !bp p@(NotOne _) = insertSide (merge Not bp) bp p acc
    step !acc !bp (PairSeq hs ns) =
        let !acc1 = if Seq.null hs
                then acc
                else insertSide (merge Hat bp) bp (mkPair hs Seq.empty) acc
        in if Seq.null ns
                then acc1
                else insertSide (merge Not bp) bp (mkPair Seq.empty ns) acc1
    {-# INLINE insertSide #-}
    insertSide hb bp p acc = case kf hb of
        Nothing -> acc
        Just k  -> M.insertWith (Map.unionWith (flip pairAppend)) k (Map.singleton bp p) acc

-- | Classify-net-post, fused: net the algebra per base ('bar' — explicit in the
-- name), classify each netted entry with @keyOf@ (class totals are summed with
-- @(+)@), then generate postings per class and bulk-merge them.
--
-- On exact values,
-- @postFromNetBy keyOf post x == sigmaFromMap (foldEntriesToMap collect (bar x)) post@
-- where @collect@ pairs each netted entry with its class. With floating-point
-- values the two differ: the left side merges the unrounded residuals of a key
-- and rounds once, the right side rounds each base in 'bar' first (residuals
-- @2^53 + 1@ and @1@ in one key give @2^53 + 2@ and @2^53@). The common
-- \"shortage detection → purchase postings\" pattern becomes a single call:
--
-- @
-- purchases = postFromNetBy shortageKey purchasePosting termAlg
-- @
--
-- and runs in one pass over the netted entries — no per-pair projection loop
-- (the naive all-pairs formulation costs O(N²) queries; this costs O(m)).
--
-- __This function applies unrounded exact bar internally__ (per-base netting, the standard
-- positive-part normalization). Redundancy of the input is not preserved in the
-- intermediate; the output is whatever @post@ builds. If you need the
-- redundancy-preserving split itself, use 'decBy'.
-- Thus it factors through exact base residuals before rounding, not through
-- the returned 'bar'. With T = 2^53, two bases with residuals (T+1,1) and (T,1)
-- have identical rounded bar outputs. Grouping them under one key gives callback
-- arguments T+2 and T, respectively. It is not the free
-- extension that acts independently on entries in the redundant layer (that
-- one is 'extendBy').
-- Each base is netted exactly to choose the winning side; the unrounded
-- residuals are merged per key, and the value passed to the callback is rounded
-- once. The guarantee ends at the callback's argument. Bases containing
-- nonfinite inputs retain their original postings and are not passed to the
-- callback. Finite accumulation overflow is rounded only at the callback
-- boundary, which may receive infinity.
--
-- Complexity: O(m + Σ cost(post)).
--
-- >>> type T = Alg Double (HatBase CountUnit)
-- >>> let stock = 100 .@ Not:<Amount .+ 130 .@ Hat:<Amount .+ 20 .@ Not:<Yen :: T
-- >>> let shortageKey b = case b of { Hat :< Amount -> Just () ; _ -> Nothing }
-- >>> norm (postFromNetBy shortageKey (\_ v -> v .@ Not:<Amount .+ v .@ Hat:<Yen) stock)
-- 60.0
{-# INLINE postFromNetBy #-}
{-# SPECIALIZE postFromNetBy :: (HatBaseClass b, Ord k) => (b -> Maybe k) -> (k -> Double -> Alg Double b) -> Alg Double b -> Alg Double b #-}
{-# SPECIALIZE postFromNetBy :: (HatBaseClass b, Ord k) => (b -> Maybe k) -> (k -> MoneyDouble -> Alg MoneyDouble b) -> Alg MoneyDouble b -> Alg MoneyDouble b #-}
{-# SPECIALIZE postFromNetBy :: (HatBaseClass b, Ord k) => (b -> Maybe k) -> (k -> MoneyDecimal -> Alg MoneyDecimal b) -> Alg MoneyDecimal b -> Alg MoneyDecimal b #-}
postFromNetBy :: (HatVal v, HatBaseClass b, Ord k)
              => (b -> Maybe k)
              -> (k -> v -> Alg v b)
              -> Alg v b
              -> Alg v b
postFromNetBy keyOf post algebra =
    retained .+ sigmaFromMap (M.map roundAccum amounts) post
  where
    (!retained, !amounts) = postNetStates keyOf algebra
