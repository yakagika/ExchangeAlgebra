{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Assign numbers to bases for the simulation ledger. Start with 'Partition'
-- and 'emptyDict'. 'extendDict' preserves existing numbers and the relative
-- order of bases in each component. Only carryover can renumber bases.
module ExchangeAlgebra.Simulation.Ledger.Dictionary
  ( Partition(..)
  , Dict(..)
  , Range(..)
  , maxBases
  , emptyDict
  , emptyParts
  , dictSize
  , seek
  , partOf
  , rangeAt
  , rangeOf
  , basesIn
  , members
  , extendDict
  , compactDict
  , places
  , splice
  , around
  ) where

import Control.Monad.ST (ST, runST)
import Data.Bits (shiftR, (.&.))
import Data.Function (on)
import Data.Hashable (Hashable, hash)
import Data.Int (Int32)
import Data.List (groupBy, minimumBy, sortOn)
import Data.Ord (comparing)
import Data.Proxy (Proxy(..))
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Generic as G
import qualified Data.Vector.Generic.Mutable as GM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word64)

import ExchangeAlgebra.Algebra.Base (HatBaseClass(..))

-- * Partition

-- | Choose a component from base coordinates and a group from a component.
-- The type fixes both mappings; no mapping function is stored in a ledger.
--
-- Invariant: each base has one stable component and each component has one
-- stable group. Equal inputs must produce equal keys, with lawful 'Eq', 'Ord',
-- and 'Hashable' instances. These requirements give the disjoint partition and
-- group membership laws IX-3 and IX-10. Complexity claims assume constant-cost
-- mappings, hashing, comparisons, and a fixed number of base axes.
class ( HatBaseClass b
      , Hashable (BasePart b), Ord (BasePart b)
      , Hashable (PartKey b), Ord (PartKey b)
      , Hashable (Group b), Ord (Group b)
      ) => Partition b where
    -- | Key identifying one component.
    type PartKey b
    -- | Select the unique component for these coordinates.
    partKey :: Proxy b -> BasePart b -> PartKey b
    -- | Key identifying a group of components.
    type Group b
    -- | Select the unique group for this component.
    groupOf :: Proxy b -> PartKey b -> Group b

-- * Numbered bases

-- | The dictionary keeps a separate traversal order and its inverse.
-- Invariant: each key occurs once. Each slot table has power-of-two length
-- and at least two slots per key. The last start is the base count.
data Dict b = Dict
    { dictBases     :: !(V.Vector (BasePart b))   -- by id
    , dictSlots     :: !(U.Vector Int32)          -- open addressing by hash of the base; -1 = empty
    , dictOrder     :: !(U.Vector Int32)          -- ids ascending by (group, component, base)
    , dictPlaces    :: !(U.Vector Int32)          -- by id, its position in the order
    , dictParts     :: !(V.Vector (PartKey b))    -- every component ever posted, by (group, key)
    , dictPartSlots :: !(U.Vector Int32)          -- open addressing by hash of the component
    , dictStarts    :: !(U.Vector Int32) }

-- | Map each number to its position in the traversal.
-- Invariant: the input permutes all numbers from zero to its length minus one.
inverse :: U.Vector Int32 -> U.Vector Int32
inverse order = U.create $ do
    out <- UM.new (U.length order)
    U.imapM_ (\at i -> UM.write out (fromIntegral i) (fromIntegral at)) order
    pure out

-- | No bases and no recorded components.
emptyDict :: Dict b
emptyDict = Dict V.empty noSlots U.empty U.empty V.empty noSlots (U.singleton 0)

-- | Two vacant slots keep probing defined even for an empty dictionary.
noSlots :: U.Vector Int32
noSlots = U.replicate 2 (-1)

-- | A code holds an id above two bits.
maxBases :: Int
maxBases = 2 ^ (30 :: Int)

-- | The next unused base number.
dictSize :: Dict b -> Int
dictSize = V.length . dictBases

-- | Mix the hash before masking off the table position.
slotOf :: Hashable a => Int -> a -> Int
slotOf size key =
    fromIntegral (mixed `shiftR` 32) .&. (size - 1)
  where
    mixed :: Word64
    mixed = fromIntegral (hash key) * 0x9E3779B97F4A7C15

-- | Position of a key, -1 when absent.
seek :: Hashable a => V.Vector a -> U.Vector Int32 -> a -> Int
seek keys slots key = probe (slotOf size key)
  where
    !size = U.length slots
    probe :: Int -> Int
    probe !slot = case (U.!) slots slot of
        -1 -> -1
        found | (V.!) keys (fromIntegral found) == key -> fromIntegral found
              | otherwise -> probe ((slot + 1) .&. (size - 1))

-- | Slots for all keys, given slots for the first ones.
-- Invariant: each occupied slot holds a key number. An empty slot holds -1.
placed :: Hashable a => V.Vector a -> Int -> U.Vector Int32 -> U.Vector Int32
placed keys done table = runST (fill keys)
  where
    fill :: forall s a. Hashable a => V.Vector a -> ST s (U.Vector Int32)
    fill items = do
        slots <- case size == U.length table of
            True  -> U.thaw table
            False -> UM.replicate size (-1)
        let place :: Int -> Int -> ST s ()
            place i slot = do
                found <- UM.read slots slot
                case found < 0 of
                    True  -> UM.write slots slot (fromIntegral i)
                    False -> place i ((slot + 1) .&. (size - 1))
            start | size == U.length table = done
                  | otherwise              = 0
        mapM_ (\i -> place i $ slotOf size (items V.! i)) [start .. total - 1]
        U.unsafeFreeze slots

    total = V.length keys
    size  = until (>= 2 * total) (* 2) (U.length table)

-- | Keep the components of a group contiguous.
partRank :: forall b. Partition b => Proxy b -> PartKey b -> (Group b, PartKey b)
partRank proxy part = (groupOf proxy part, part)

-- | Positions from the first to before the second.
data Range = Range !Int !Int

-- | The place of a component among the components, -1 when the dictionary lacks it.
partOf :: Partition b => Dict b -> PartKey b -> Int
partOf names = seek (dictParts names) (dictPartSlots names)

-- | Positions in the order of the component at a place among the components.
rangeAt :: Dict b -> Int -> Range
rangeAt names at = Range (start at) (start (at + 1))
  where
    start :: Int -> Int
    start i = fromIntegral (dictStarts names U.! i)

-- | Positions of a component in the order. Empty for a missing component.
rangeOf :: Partition b => Dict b -> PartKey b -> Range
rangeOf names part = case partOf names part of
    -1 -> Range 0 0
    at -> rangeAt names at

-- | The bases at some positions of the order, each with its number.
basesIn :: Dict b -> Range -> [(BasePart b, Int)]
basesIn names (Range from to) =
    [ (dictBases names V.! i, i)
    | at <- [from .. to - 1], let i = fromIntegral (dictOrder names U.! at) ]
{-# INLINE basesIn #-}

-- | Where ascending keyed elements go in an ascending vector.
places :: forall v a k. (G.Vector v a, Ord k) => (a -> k) -> v a -> [(k, a)] -> [(Int, a)]
places rank existing = go 0
  where
    go :: Int -> [(k, a)] -> [(Int, a)]
    go _ [] = []
    go !from ((key, x) : rest) = (at, x) : go at rest
      where !at = boundary (\i -> rank (existing G.! i) < key) from (G.length existing)

-- | Insert each element before the position given with it.
splice :: forall v a. G.Vector v a => v a -> [(Int, a)] -> v a
splice existing added = G.create fill
  where
    -- Invariant: the insertion positions are ascending and in [0, length].
    fill :: forall s. ST s (G.Mutable v s a)
    fill = do
        out <- GM.new (G.length existing + length added)
        let copy :: Int -> Int -> Int -> ST s ()
            copy done from width =
                G.copy (GM.slice (from + done) width out) (G.slice from width existing)
            go :: Int -> Int -> [(Int, a)] -> ST s ()
            go done from [] = copy done from (G.length existing - from)
            go !done from ((at, x) : rest) = do
                copy done from (at - from)
                GM.write out (at + done) x
                go (done + 1) at rest
        go 0 0 added
        pure out

-- | The first position in a range that does not satisfy a predicate true of a prefix only.
-- Gallops from the start, so nearby answers are cheap.
boundary :: (Int -> Bool) -> Int -> Int -> Int
boundary holds start end = gallop start 1
  where
    gallop :: Int -> Int -> Int
    gallop !lo !step
        | lo >= end = end
        | probe >= end || not (holds probe) = bisect holds lo (min end probe)
        | otherwise = gallop (probe + 1) (step * 2)
      where probe = lo + step - 1
{-# INLINE boundary #-}

-- | Search the half-open interval for the end of a prefix.
bisect :: (Int -> Bool) -> Int -> Int -> Int
bisect holds = go
  where
    go :: Int -> Int -> Int
    go !lo !hi
        | lo >= hi  = lo
        | holds mid = go (mid + 1) hi
        | otherwise = go lo mid
      where mid = lo + (hi - lo) `div` 2
{-# INLINE bisect #-}

-- | The first of some positions that does not satisfy a predicate true of a prefix only, searched
-- outward from a guess.
around :: (Int -> Bool) -> Int -> Int -> Int
around holds size guess
    | guess < size, holds guess = boundary holds (guess + 1) size
    | otherwise = down (min size guess) 1
  where
    down :: Int -> Int -> Int
    down !hi !step
        | lo < 0    = bisect holds 0 hi
        | holds lo  = bisect holds (lo + 1) hi
        | otherwise = down lo (step * 2)
      where lo = hi - step
{-# INLINE around #-}

-- | Append distinct bases that the dictionary lacks, in order.
extendDict :: forall b. Partition b => [BasePart b] -> Dict b -> Dict b
extendDict [] names = names
extendDict new (Dict bases slots order _ parts partSlots starts)
    | V.length everyBase > maxBases = error "Ledger: too many bases"
    | otherwise = Dict everyBase (placed everyBase old slots) everyOrder
                       (inverse everyOrder) everyPart everyPartSlots everyStart
  where
    proxy      = Proxy :: Proxy b
    !old       = V.length bases
    !everyBase = V.concat [bases, V.fromList new]
    rank :: BasePart b -> ((Group b, PartKey b), BasePart b)
    rank key   = (partRank proxy (partKey proxy key), key)
    added = sortOn fst
          $ [(rank (everyBase V.! i), fromIntegral i) | i <- [old .. V.length everyBase - 1]]
    everyOrder = splice order
               $ places (\i -> rank (bases V.! fromIntegral i)) order added

    -- A component takes its key from its first posted base. The key then does
    -- not depend on which postings a rebuild adds together.
    freshParts = [ (key, snd key) | entries <- groupBy ((==) `on` component) added
                                  , let key = component (minimumBy (comparing snd) entries)
                                  , seek parts partSlots (snd key) < 0 ]
    component :: (((Group b, PartKey b), BasePart b), Int32) -> (Group b, PartKey b)
    component = fst . fst
    partPlaces = places (partRank proxy) parts freshParts
    everyPart | null freshParts = parts
              | otherwise       = splice parts partPlaces
    everyPartSlots | null freshParts = partSlots
                   | otherwise       = placed everyPart 0 noSlots

    everyStart = runST offsets

    -- Invariant: sizes holds component counts shifted right by one slot.
    -- Its prefix sums give all boundaries, including those for empty parts.
    offsets :: forall s. ST s (U.Vector Int32)
    offsets = do
        sizes <- UM.replicate (V.length everyPart + 1) 0
        let moved :: Int -> Int -> [(Int, PartKey b)] -> ST s ()
            moved _ i _ | i >= V.length parts = pure ()
            moved !shift i ((at, _) : rest) | at <= i = moved (shift + 1) i rest
            moved !shift i rest = do
                UM.write sizes (i + shift + 1) (starts U.! (i + 1) - starts U.! i)
                moved shift (i + 1) rest
        moved 0 0 partPlaces
        let increment :: PartKey b -> ST s ()
            increment key = UM.modify sizes (+ 1) (seek everyPart everyPartSlots key + 1)
        mapM_ (\((part, _), _) -> increment (snd part)) added
        U.scanl1' (+) <$> U.unsafeFreeze sizes

-- | Include components found only in stored indexes, even if they have no bases.
emptyParts :: forall b. Partition b => [PartKey b] -> Dict b
emptyParts keys = (emptyDict :: Dict b)
    { dictParts     = parts
    , dictPartSlots = placed parts 0 noSlots
    , dictStarts    = U.replicate (V.length parts + 1) 0 }
  where
    parts = V.fromList $ sortOn (partRank (Proxy :: Proxy b)) keys

-- | Find the components of a group in component order.
members :: forall b. Partition b => Dict b -> Group b -> [PartKey b]
members dict wanted = V.toList (V.slice from (to - from) parts)
  where
    parts = dictParts dict
    -- Evaluate both arguments before calling the polymorphic comparison.
    compared :: Int -> Ordering
    compared at = compare actual wanted
      where
        !key    = parts V.! at
        !actual = groupOf (Proxy :: Proxy b) key
    from = bisect (\at -> compared at == LT) 0 (V.length parts)
    to   = boundary (\at -> compared at /= GT) from (V.length parts)

-- | Keep every component and replace each start by the number of survivors before it.
-- Invariant: live lists exactly the true positions of alive in ascending order.
compactDict :: Partition b
            => Dict b
            -> U.Vector Bool
            -> U.Vector Int
            -> (Int32 -> Int32)
            -> Dict b
compactDict (Dict before _ order _ parts slots starts) alive live rename =
    Dict bases (placed bases 0 noSlots) sorted (inverse sorted) parts slots offsets
  where
    -- Invariant: copy the bases themselves. Delayed lookups would keep the
    -- entire old vector alive after the unused bases had been dropped.
    bases = V.create $ do
        out <- VM.new (U.length live)
        U.imapM_ (\i old -> VM.write out i $! before V.! old) live
        pure out
    sorted  = U.map rename (U.filter survives order)
    offsets = U.map (\at -> kept U.! fromIntegral at) starts
    survives :: Int32 -> Bool
    survives i = alive U.! fromIntegral i
    kept :: U.Vector Int32
    kept = U.scanl' (\n i -> if survives i then n + 1 else n) 0 order
