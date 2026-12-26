{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | The ledger type, how deeply it can be evaluated, and its 'Binary' form.
-- "ExchangeAlgebra.Simulation.Ledger.Indexed" exports the type without its
-- constructor and states the laws. The evaluator uses the constructor to
-- append the columns of a whole stage.
module ExchangeAlgebra.Simulation.Ledger.Stored
  ( Ledger(..)
  , forceIndexes
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Control.DeepSeq (NFData(..), NFData2(liftRnf2))
import Control.Monad (replicateM, unless, when)
import Data.Binary (Binary(..), Get, Put)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.Int (Int32)
import Data.List (sort, sortBy, sortOn)
import qualified Data.Map.Strict as Map
import Data.Ord (comparing)
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import qualified Data.Vector as V
import qualified Data.Vector.Unboxed as U

import ExchangeAlgebra.Algebra (Alg)
import ExchangeAlgebra.Algebra.Base (HatBaseClass(..))
import ExchangeAlgebra.Algebra.Posting (PostSide(..))
import ExchangeAlgebra.Journal (Note)
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Simulation.Ledger.Columns as C
import ExchangeAlgebra.Simulation.Ledger.Dictionary (Partition(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Dictionary as D
import ExchangeAlgebra.Simulation.Ledger.Entries (Numbering(..), numberKey, register)
import qualified ExchangeAlgebra.Simulation.Ledger.Entries as E

-- * Ledger

-- | Journal terms, balances, side totals, and flows share a dictionary of bases.
-- The ledger buffers postings between column rebuilds. Earlier versions remain usable.
-- The first index read after updates also builds the pending changes, once per version.
--
-- Invariant: 'ExchangeAlgebra.Simulation.Ledger.Indexed.post',
-- 'ExchangeAlgebra.Simulation.Ledger.Indexed.postGroups', and
-- 'ExchangeAlgebra.Simulation.Ledger.Indexed.settle' update the journal and indexes
-- together. Only 'ExchangeAlgebra.Simulation.Ledger.Indexed.clearFlows' resets flows.
-- Carryover drops zero balances, retains group membership, and rebuilds the side totals
-- from the surviving terms. A window entry or a rounding residual can therefore keep a
-- base in 'ExchangeAlgebra.Simulation.Ledger.Indexed.sidesIn' after it leaves
-- 'ExchangeAlgebra.Simulation.Ledger.Indexed.component'.
newtype Ledger n b = Ledger (C.Ledger n b)

-- | Force the keys of an index without visiting its derived values.
forceKeys :: NFData k => HashMap k v -> ()
forceKeys = liftRnf2 rnf (const ())

-- | Evaluate all index keys and values, including pending changes, before sharing a
-- ledger. Leave journal notes that occur only in the journal or cleared chunks alone.
-- The maps returned by 'ExchangeAlgebra.Simulation.Ledger.Indexed.component' and
-- 'ExchangeAlgebra.Simulation.Ledger.Indexed.sidesIn' and the algebras returned by
-- 'ExchangeAlgebra.Simulation.Ledger.Indexed.journal' remain lazy. The work is linear in
-- the stored keys plus the cost of pending updates.
forceIndexes :: ( NFData n
                , NFData (BasePart b)
                , NFData (PartKey b)
                , NFData (Group b)
                ) => Ledger n b -> ()
forceIndexes (Ledger (C.Ledger cols pending)) =
    V.foldr (seq . rnf) () (D.dictBases dict)
    `seq` V.foldr (seq . rnf) () (D.dictParts dict)
    `seq` rnf (C.missingSides cols) `seq` rnf (C.missingGroups cols)
    `seq` forceKeys (C.flows cols) `seq` rnf (C.recentBases pending)
    `seq` forceKeys (C.changedFlows changed) `seq` rnf (C.changedGroups changed)
    `seq` liftRnf2 rnf (rnf . C.touched) (C.changedParts changed)
  where
    dict    = C.names cols
    changed = C.recentChanges pending

-- | Force the stored indexes and all journal notes, including buffered postings.
-- As with 'forceIndexes', the derived component maps and journal algebras remain lazy.
instance ( NFData n
         , NFData (BasePart b)
         , NFData (PartKey b)
         , NFData (Group b)
         ) => NFData (Ledger n b) where
    rnf whole@(Ledger (C.Ledger cols pending)) =
        forceIndexes whole `seq` forceKeys (C.books cols)
        `seq` forceNotes (C.recentRows pending) `seq` forceNotes (C.recentCleared pending)
      where
        forceNotes :: NFData key => [(key, E.Chunk)] -> ()
        forceNotes = foldr (\(key, chunk) rest -> rnf key `seq` chunk `seq` rest) ()

-- * Stored indexes

-- | Preserve the length prefix at each level of the index.
-- Invariant: the caller supplies unique keys in ascending order.
putPairs :: Binary k => (v -> Put) -> [(k, v)] -> Put
putPairs write pairs = do
    put (length pairs)
    mapM_ (\(key, value) -> put key >> write value) pairs

-- | Check the length and order before constructing an index.
getPairs :: (Ord k, Binary k) => Get v -> Get [(k, v)]
getPairs readValue = do
    count <- get
    when (count < 0) $ fail "Ledger Binary: negative map length"
    pairs <- replicateM count ((,) <$> get <*> readValue)
    unless (ascending pairs) $
        fail "Ledger Binary: map keys are not strictly ascending"
    pure pairs
  where
    ascending :: Ord key => [(key, value)] -> Bool
    ascending ((a, _) : rest@((b, _) : _)) = a < b && ascending rest
    ascending _ = True

-- | Read the mantissa and exponent used by Binary Double. Reconstructing a
-- NaN with encodeFloat would turn it into an infinity and lose the distinction.
getAmount :: Get Double
getAmount = do
    coefficient <- get
    power       <- get
    let value = encodeFloat coefficient power
        valid = not (isInfinite value) || (coefficient, power) == decodeFloat value
    unless (value >= 0 && valid) $
        fail "Ledger Binary: invalid side total or flow"
    pure value

-- | Stored amounts on one side in a single component.
type Amounts b = [(BasePart b, Double)]

-- | Write sides in PostSide order and components in PartKey order.
-- Within a component the dictionary already orders bases. Undo the reversal
-- introduced by prepending to each list.
flowPairs :: forall b. Partition b
          => D.Dict b -> C.Flow -> [(PartKey b, [(PostSide, Amounts b)])]
flowPairs dict flow = Map.toAscList (Map.unionWith (++) hats nots)
  where
    hats = parts HatSide (C.flowHat flow)
    nots = parts NotSide (C.flowNot flow)
    parts :: PostSide -> C.Sparse -> Map.Map (PartKey b) [(PostSide, Amounts b)]
    parts side (C.Sparse ids values) = Map.map (\xs -> [(side, reverse xs)]) byPart
      where
        byPart = Map.fromListWith (++)
            [ (partKey (Proxy :: Proxy b) key, [(key, values U.! at)])
            | at <- [0 .. U.length ids - 1]
            , let key = D.dictBases dict V.! fromIntegral (ids U.! at) ]

-- | Flow columns in reverse traversal order while numbering a note.
type AmountColumn = [(Int32, Double)]

-- | Read one amount list, checking that each base belongs to its component.
inComponent :: Partition b => Proxy b -> PartKey b -> [(BasePart b, a)] -> Bool
inComponent proxy part = all (\(key, _) -> partKey proxy key == part)

-- | Restore flows one note at a time. Components arrive in key order, while
-- sparse columns follow group order first. Bases within a component already
-- arrive in the required order, so only the components need sorting.
getFlows :: forall n b. ( Note n, Partition b, Binary n
                        , Binary (PartKey b), Binary (BasePart b) )
         => Numbering b
         -> Get (Numbering b, Set.Set (PartKey b), HashMap n C.Flow)
getFlows initial = do
    count <- get
    when (count < 0) $ fail "Ledger Binary: negative map length"
    go count Nothing initial Set.empty HashMap.empty
  where
    proxy = Proxy :: Proxy b
    go :: Int
       -> Maybe n
       -> Numbering b
       -> Set.Set (PartKey b)
       -> HashMap n C.Flow
       -> Get (Numbering b, Set.Set (PartKey b), HashMap n C.Flow)
    go 0 _ names parts flows = pure (names, parts, flows)
    go left previous !names !parts !flows = do
        note <- get
        ps   <- getPairs
              $ getPairs
              $ getPairs getAmount
        unless (maybe True (< note) previous) $
            fail "Ledger Binary: map keys are not strictly ascending"
        unless (all valid ps) $ fail "Ledger Binary: base in wrong component"
        let compareGroup = comparing (groupOf proxy . fst)
            ordered = sortBy compareGroup ps
            (next, ls, rs) = foldl' collect (names, [], []) entries
            entries = [(side, key, v) | (_, ss) <- ordered, (side, xs) <- ss, (key, v) <- xs]
            l = sparse ls
            r = sparse rs
            updated
                | U.null (C.sparseIds l) && U.null (C.sparseIds r) = flows
                | otherwise = HashMap.insert note (C.Flow l r) flows
            -- A nonempty component enters the dictionary through its bases.
            empty = [part | (part, ss) <- ps, all (null . snd) ss]
            partsNow = foldl' (flip Set.insert) parts empty
        go (left - 1) (Just note) next partsNow updated

    collect :: (Numbering b, AmountColumn, AmountColumn)
            -> (PostSide, BasePart b, Double)
            -> (Numbering b, AmountColumn, AmountColumn)
    collect (!known, !ls, !rs) (side, key, value)
        | value == 0      = (next, ls, rs)
        | side == NotSide = (next, item : ls, rs)
        | otherwise       = (next, ls, item : rs)
      where
        (!next, !i) = numberKey known key
        !item = (fromIntegral i, value)

    sparse :: AmountColumn -> C.Sparse
    sparse items = C.Sparse ids amounts
      where
        (ids, amounts) = U.unzip
                       $ U.fromList
                       $ reverse items

    valid :: (PartKey b, [(PostSide, Amounts b)]) -> Bool
    valid (part, ss) = all (inComponent proxy part . snd) ss

-- | Number the journal in one pass. Each note starts a fresh amount.
-- Invariant: a note owns its vectors. Expiring one note can release its
-- terms even while another note from the same input survives.
restoreBooks :: forall b n. (Note n, Partition b)
             => D.Dict b
             -> HashMap n (Alg Double b)
             -> (D.Dict b, HashMap n (C.Book b))
restoreBooks initial recorded = (dict, HashMap.fromList stored)
  where
    notes = HashMap.toList recorded
    number :: BasePart b -> Int
    number = D.seek (D.dictBases initial) (D.dictSlots initial)
    encoded@(E.Encoded _ fresh _) = E.encodeAlgebras (D.dictSize initial) number (map snd notes)
    dict = D.extendDict (E.baseList fresh) initial
    stored = [ (note, C.bookOf (D.dictBases dict) [own])
             | ((note, _), rows) <- zip notes (E.postingRows encoded)
             , E.rowCount rows > 0
             , let !own = E.copyRows rows ]

-- | Store the journal, balances, side totals, flows and groups in that order.
-- Each level of an index uses ascending keys. The journal retains its own
-- encoding. Byte equality across versions of hashable is not guaranteed.
-- Decoding preserves the stored floating-point sums without recalculation (IX-6).
instance ( Note n, Partition b
         , Binary n, Binary b, Binary (BasePart b)
         , Binary (PartKey b), Binary (Group b)
         ) => Binary (Ledger n b) where
    put (Ledger ledger) = do
        put $ C.journalOf settled
        putPairs (putPairs put) balances
        putPairs (putPairs put) sides
        putPairs putComponents flows
        putPairs (putPairs put) groups
      where
        putComponents :: [(PartKey b, [(PostSide, Amounts b)])] -> Put
        putComponents = putPairs
                      $ putPairs
                      $ putPairs put
        settled@(C.Ledger cols _) = C.settledLedger ledger
        dict  = C.names cols
        proxy = Proxy :: Proxy b
        parts = sort
              $ V.toList
              $ D.dictParts dict
        entries :: PartKey b -> [(BasePart b, Int)]
        entries = D.basesIn dict . D.rangeOf dict
        balances =
            [ (part, values)
            | part <- parts
            , let values = [(key, v) | (key, i) <- entries part
                                     , let v = C.nets cols U.! i, C.present v]
            , not (null values) ]
        sides =
            [ (part, [(key, (l, r)) | (key, i) <- entries part
                                    , let l = C.nots cols U.! i
                                    , let r = C.hats cols U.! i, l > 0 || r > 0])
            | part <- parts, Set.notMember part (C.missingSides cols) ]
        flows = [(note, flowPairs dict flow) | (note, flow) <- sortOn fst stored]
        stored = HashMap.toList (C.flows cols)
        groups = Map.toAscList $ Map.fromListWith (++)
            [(groupOf proxy part, [(part, ())]) | part <- reverse parts
                                                , Set.notMember part (C.missingGroups cols)]
    get = do
        recorded <- Journal.toMap <$> get
        balances <- getPairs (getPairs get)
        sides    <- getPairs
                  $ getPairs ((,) <$> getAmount <*> getAmount)
        let proxy = Proxy :: Proxy b
            keys :: [(PartKey b, [(BasePart b, a)])] -> [BasePart b]
            keys index = [key | (_, xs) <- index, (key, _) <- xs]
            start :: Numbering b
            start = Numbering HashMap.empty 0 []
            initial = foldl' register start (keys balances ++ keys sides)
            valid :: (PartKey b, [(BasePart b, a)]) -> Bool
            valid (part, xs) = inComponent proxy part xs
        unless (all valid balances && all valid sides) $
            fail "Ledger Binary: base in wrong component"
        (Numbering _ _ reversed, emptyFlows, restored) <- getFlows initial
        groups <- getPairs
                $ getPairs (pure ())
        let validGroup :: (Group b, [(PartKey b, ())]) -> Bool
            validGroup (g, ps) = all (\(part, _) -> groupOf proxy part == g) ps
        unless (all validGroup groups) $ fail "Ledger Binary: component in wrong group"
        let groupKeys = [p | (_, ps) <- groups, (p, _) <- ps]
            sideKeys  = map fst sides
            parts     = Set.fromList (map fst balances ++ sideKeys ++ groupKeys)
            indexed   = D.extendDict (reverse reversed)
                      $ D.emptyParts
                      $ Set.toList (Set.union parts emptyFlows)
            (dict, books) = restoreBooks indexed recorded
            bases = D.dictBases dict
            size  = V.length bases
            number :: BasePart b -> Int
            number = D.seek bases (D.dictSlots dict)
            everyPart = Set.fromList
                      $ V.toList
                      $ D.dictParts dict
            zero = U.replicate size 0
            totals :: ((Double, Double) -> Double) -> U.Vector Double
            totals pick = zero U.// [(number key, pick v) | (_, xs) <- sides, (key, v) <- xs]
            -- Mark every base absent before writing the balances. Filling a column with
            -- -0.0 would store 0: the memset behind replicate drops the sign of a zero.
            nets = U.map negate zero U.//
                [(number key, C.unmarked v) | (_, xs) <- balances, (key, v) <- xs]
            C.Ledger empty pending = C.emptyColumns :: C.Ledger n b
            cols = C.withMaps empty
                { C.names = dict, C.books = books, C.notes = HashMap.size books
                , C.nets = nets, C.nots = totals fst, C.hats = totals snd, C.flows = restored
                , C.missingSides  = Set.difference everyPart (Set.fromList sideKeys)
                , C.missingGroups = Set.difference everyPart (Set.fromList groupKeys) }
        pure
            $ Ledger
            $ C.Ledger cols pending
