{-# LANGUAGE CPP #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}

-- | Store journal terms as base numbers and positive amounts. 'encodeAlgebras'
-- preserves posting boundaries. 'forAdds' reads the changes to the indexes,
-- while 'algebraOf' recovers every individual term, including repeated amounts.
module ExchangeAlgebra.Simulation.Ledger.Entries
  ( Rows(..)
  , rowCount
  , renameRows
  , joinRows
  , forRows
  , Numbering(..)
  , numberKey
  , register
  , Batch(..)
  , Encoded(..)
  , batch
  , baseList
  , Builder(addAlgebra, finish)
  , newBuilder
  , OnePosting(..)
  , encodeOne
  , encodeAlgebras
  , postingRows
  , copyRows
  , joinEncoded
  , pureAdds
  , forAdds
  , algebraOf
  , exactSides
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Control.Monad (foldM, unless, when)
import Control.Monad.ST (ST, runST)
import Data.Bits ( shiftL
                 , shiftR
                 , testBit
                 , (.&.)
                 , (.|.) )
import Data.Functor.Identity (Identity(..))
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.STRef ( newSTRef
                  , readSTRef
                  , writeSTRef
                  , modifySTRef'
                  , STRef )
import qualified Data.Vector as V
import qualified Data.Vector.Mutable as VM
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word32)

import ExchangeAlgebra.Algebra (Alg((:@)), foldEntries)
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (Hat(..), HatBaseClass(..))
import ExchangeAlgebra.Algebra.Value (HatVal(..))
import ExchangeAlgebra.Simulation.Ledger.Dictionary (Partition, maxBases)

-- * Entries as columns

-- | Codes and amounts. A code is @4 * id + 2 * same + hat@. An entry with the @same@ bit repeats
-- the amount of the entry before it, which is stored once.
-- Invariant: each posting starts with its own amount, even after a chunk join.
data Rows = Rows
    { rowCodes   :: {-# UNPACK #-} !(U.Vector Word32)
    , rowAmounts :: {-# UNPACK #-} !(U.Vector Double) }

-- | Visit the terms in posting order without expanding shared amounts.
foldRows :: forall m acc. Monad m
         => (acc -> Int -> Bool -> Double -> m acc)
         -> acc
         -> Rows
         -> m acc
foldRows step start (Rows codes amounts) = go 0 (-1) start
  where
    size = U.length codes
    go :: Int -> Int -> acc -> m acc
    go !i !j !acc
        | i >= size = pure acc
        | otherwise = do
            let !code  = codes U.! i
                !at    = if testBit code 1 then j else j + 1
                !ident = fromIntegral (code `shiftR` 2)
            next <- step acc ident (testBit code 0) (amounts U.! at)
            go (i + 1) at next
{-# INLINE foldRows #-}

-- | Apply ordered updates to working columns.
forRows :: Rows -> (Int -> Bool -> Double -> ST s ()) -> ST s ()
forRows rows visit = foldRows (const visit) () rows
{-# INLINE forRows #-}

-- | Change only the high thirty bits when groups or carryover change the numbering.
renameRows :: (Word32 -> Word32) -> Rows -> Rows
renameRows rename (Rows codes amounts) =
    Rows (U.map (\code -> rename (code `shiftR` 2) `shiftL` 2 .|. (code .&. 3)) codes) amounts

-- | Count terms, including those that share an amount.
rowCount :: Rows -> Int
rowCount = U.length . rowCodes

-- | Give a note its own vectors so that it cannot retain another note's entries.
copyRows :: Rows -> Rows
copyRows (Rows codes amounts) = Rows (U.force codes) (U.force amounts)

-- | Concatenate both columns in the same order. Each posting starts its own amount.
combine :: [Rows] -> Rows
combine [row] = row
combine rows = Rows codes amounts
  where
    codes   = U.concat (map rowCodes rows)
    amounts = U.concat (map rowAmounts rows)

-- | Close a chunk at the first posting boundary at or beyond this many terms.
chunkSize :: Int
chunkSize = 1024

-- | Copy a surviving slice when joining groups. Whole journal chunks can be shared.
packRows :: (Rows -> Rows) -> [Rows] -> [Rows]
packRows _ [] = []
packRows own [row] = [own row]
packRows own (first : rest)
    | rowCount first >= chunkSize = own first : packRows own rest
    | otherwise = combine taken : packRows own left
  where
    (taken, left) = collect (0 :: Int) (first : rest)
    collect :: Int -> [Rows] -> ([Rows], [Rows])
    collect _ [] = ([], [])
    collect n (r : rs) | n >= chunkSize = ([], r : rs)
                       | otherwise = let (a, b) = collect (n + rowCount r) rs in (r : a, b)

-- | Join neighbors through the first posting that reaches the chunk size.
joinRows :: [Rows] -> [Rows]
joinRows = packRows id

-- | Counts of terms, stored amounts, and bases first encountered in this posting.
data Counts = Counts !Int !Int !Int
    deriving (Eq)

-- | Keep one count triple per run of equal lengths. A ledger that receives
-- no terms still records every agent without keeping a list cell per agent.
data Run = Run !Int {-# UNPACK #-} !Counts

-- | Extend the current run or start a new one.
remember :: Counts -> [Run] -> [Run]
remember entry (Run n previous : rest)
    | entry == previous = let !next = Run (n + 1) previous in next : rest
remember entry rest = let !first = Run 1 entry in first : rest

-- | Expand at the point where a posting position is needed.
positions :: [Run] -> [Counts]
positions runs = [entry | Run n entry <- runs, _ <- [1 .. n]]

-- | Keep new bases in blocks of up to 64 keys while parallel groups await renumbering.
-- Consuming a block releases duplicate keys even in round-robin order.
data Bases a = Remaining ![a] | Block !(V.Vector a) !(Bases a)

-- | Pack the spine without changing the order of first occurrences.
blocks :: [a] -> Bases a
blocks [] = Remaining []
blocks keys = Block (V.fromList here) (blocks rest)
  where (here, rest) = splitAt 64 keys

-- | Traverse the bases in number order.
baseList :: Bases a -> [a]
baseList (Remaining keys) = keys
baseList (Block keys rest) = V.foldr (:) (baseList rest) keys

-- | Chunks and new bases in encounter order, ready to append.
data Batch b = Batch ![Rows] ![BasePart b]

-- | Keep the counts until the postings are back in order or split by note.
-- An empty posting still occupies a position.
data Encoded b = Encoded ![Rows] !(Bases (BasePart b)) ![Run]

-- | Drop the posting boundaries once the chunks are in order.
batch :: Encoded b -> Batch b
batch (Encoded rows bases _) = Batch rows (baseList bases)

-- | Each addition consumes its algebra before returning. Finish once, after the last addition.
data Builder s b = Builder
    { addAlgebra :: Alg Double b -> ST s ()
    , finish     :: ST s (Encoded b) }

-- | Double the capacity before writing beyond the current end.
-- Invariant: a buffer starts with positive capacity and has a filled prefix.
grow :: U.Unbox a => STRef s (UM.MVector s a) -> UM.MVector s a -> ST s (UM.MVector s a)
grow ref buffer = do
    larger <- UM.grow buffer (UM.length buffer)
    writeSTRef ref larger
    pure larger

-- | Store the concrete side in the low bit of the code.
-- Invariant: checked postings and decoded algebras contain no wildcard sides.
sideBit :: Hat -> Word32
sideBit Hat    = 1
sideBit Not    = 0
sideBit HatNot = error "Ledger: Posting concrete-side invariant violated"

-- | Assign numbers in encounter order when building columns, joining groups,
-- or decoding stored indexes. Equal keys keep the first representative.
-- Invariant: the list contains the keys in reverse number order.
data Numbering b = Numbering !(HashMap (BasePart b) Int) !Int ![BasePart b]

-- | Preserve the first representative, including when a later amount is zero.
register :: Partition b => Numbering b -> BasePart b -> Numbering b
register names key = fst (numberKey names key)

-- | Return the number and register a new key in the same lookup.
numberKey :: Partition b => Numbering b -> BasePart b -> (Numbering b, Int)
numberKey before@(Numbering table size keys) key = case HashMap.lookup key table of
    Just i  -> (before, i)
    Nothing
        | size >= maxBases -> error "Ledger: too many bases"
        | otherwise -> (Numbering (HashMap.insert key size table) (size + 1) (key : keys), size)

-- | Use the same term loop for one posting and for a stream. A single
-- posting needs neither a chunk list nor a list of posting lengths.
withBuffers :: forall s b a. Partition b
            => Int
            -> (BasePart b -> Int)
            -> ((Alg Double b -> ST s (Int, Counts)) -> ST s Rows -> ST s [BasePart b] -> ST s a)
            -> ST s a
withBuffers known lookupBase use = do
    counts     <- UM.replicate 2 0
    codesRef   <- UM.new 8 >>= newSTRef
    amountsRef <- UM.new 8 >>= newSTRef
    namesRef   <- newSTRef (Numbering HashMap.empty known [] :: Numbering b)
    let number :: BasePart b -> ST s Int
        number key = do
            names <- readSTRef namesRef
            let (!next, !ident) = numberKey names key
            writeSTRef namesRef next
            pure ident

        push :: Int -> Double -> b -> ST s ()
        push _ 0 _ = pure ()
        push start !value term = do
            let !key = base term
            ident <- case lookupBase key of
                -1    -> number key
                found -> pure found
            size    <- UM.read counts 0
            held    <- UM.read counts 1
            first   <- readSTRef codesRef
            second  <- readSTRef amountsRef
            codes   <- if size < UM.length first then pure first else grow codesRef first
            amounts <- if held < UM.length second then pure second else grow amountsRef second
            same <- case size == start of
                True  -> pure False
                False -> (== value) <$> UM.read amounts (held - 1)
            let !side = sideBit (hat term)
                reuse | same      = 2
                      | otherwise = 0
            UM.write codes size (fromIntegral ident `shiftL` 2 .|. reuse .|. side)
            UM.write counts 0 (size + 1)
            unless same $ do
                UM.write amounts held value
                UM.write counts 1 (held + 1)

        takeRows :: ST s Rows
        takeRows = do
            size    <- UM.read counts 0
            held    <- UM.read counts 1
            first   <- readSTRef codesRef
            second  <- readSTRef amountsRef
            codes   <- U.freeze (UM.take size first)
            amounts <- U.freeze (UM.take held second)
            UM.write counts 0 0
            UM.write counts 1 0
            pure $! Rows codes amounts

        namesInOrder :: ST s [BasePart b]
        namesInOrder = do
            Numbering _ _ fresh <- readSTRef namesRef
            pure (reverse fresh)

        add :: Alg Double b -> ST s (Int, Counts)
        add algebra = do
            start                <- UM.read counts 0
            offset               <- UM.read counts 1
            Numbering _ before _ <- readSTRef namesRef
            case algebra of
                value :@ term -> push start value term
                _ -> foldEntries (\action v b -> action >> push start v b) (pure ()) algebra
            size                <- UM.read counts 0
            held                <- UM.read counts 1
            Numbering _ after _ <- readSTRef namesRef
            let !entry = Counts (size - start) (held - offset) (after - before)
            pure (size, entry)
    use add takeRows namesInOrder
{-# INLINE withBuffers #-}

-- | Keep one table of new bases across all chunks of a group. Copy the
-- filled prefixes at a posting boundary before reusing the buffers.
withBuilder :: forall s b a. Partition b
            => Int
            -> (BasePart b -> Int)
            -> ([BasePart b] -> Bases (BasePart b))
            -> (Builder s b -> ST s a)
            -> ST s a
withBuilder known lookupBase store use = withBuffers known lookupBase $ \add takeRows fresh -> do
    chunksRef  <- newSTRef []
    lengthsRef <- newSTRef []
    let close :: ST s ()
        close = do
            rows <- takeRows
            modifySTRef' chunksRef (rows :)

        push :: Alg Double b -> ST s ()
        push algebra = do
            (size, entry) <- add algebra
            modifySTRef' lengthsRef (remember entry)
            when (size >= chunkSize) close

        done :: ST s (Encoded b)
        done = do
            lastRows <- takeRows
            chunks   <- readSTRef chunksRef
            names    <- fresh
            lengths  <- readSTRef lengthsRef
            let tailRows = [lastRows | rowCount lastRows > 0]
                rows     = foldl' (flip (:)) tailRows chunks
            pure $! Encoded rows (store names) (reverse lengths)
    use (Builder push done)
{-# INLINE withBuilder #-}

-- | Create a group builder for use alongside the other ledger of the same stage.
newBuilder :: Partition b => Int -> (BasePart b -> Int) -> ST s (Builder s b)
newBuilder known lookupBase = withBuilder known lookupBase blocks pure

-- | The rows and new bases of one posting.
data OnePosting b = OnePosting !Rows ![BasePart b]

-- | A single posting needs no boundary metadata. A single positive
-- term also needs neither a numbering table nor working buffers.
encodeOne :: Partition b => Int -> (BasePart b -> Int) -> Alg Double b -> OnePosting b
encodeOne known lookupBase (value :@ term)
    | value > 0 = OnePosting rows new
  where
    key = base term
    (ident, new) = case lookupBase key of
        -1 | known >= maxBases -> error "Ledger: too many bases"
           | otherwise         -> (known, [key])
        i  -> (i, [])
    code = fromIntegral ident `shiftL` 2 .|. sideBit (hat term)
    rows = Rows (U.singleton code) (U.singleton value)
encodeOne known lookupBase algebra = runST
                                   $ withBuffers known lookupBase
                                   $ \add takeRows fresh -> do
    _ <- add algebra
    OnePosting <$> takeRows <*> fresh

-- | Encode a sequence against one ledger, retaining empty positions.
encodeAlgebras :: forall b. Partition b
               => Int
               -> (BasePart b -> Int)
               -> [Alg Double b]
               -> Encoded b
encodeAlgebras known lookupBase postings = runST
                                         $ withBuilder known lookupBase Remaining
                                         $ \builder -> do
    mapM_ (addAlgebra builder) postings
    finish builder

-- * Reassemble groups

-- | Slice at posting boundaries. A zero count consumes no part of a chunk,
-- even after the last nonempty posting.
postingRows :: Encoded b -> [Rows]
postingRows (Encoded chunks _ lengths) = go 0 0 chunks (positions lengths)
  where
    go :: Int
       -> Int
       -> [Rows]
       -> [Counts]
       -> [Rows]
    go _ _ _ [] = []
    go i j rows (Counts 0 _ _ : rest) = Rows U.empty U.empty : go i j rows rest
    go i j rows@(Rows codes amounts : more) (Counts n m _ : rest) = slice : after
      where
        slice = Rows (U.slice i n codes) (U.slice j m amounts)
        after | i + n == U.length codes = go 0 0 more rest
              | otherwise = go (i + n) (j + m) rows rest
    -- Invariant: every positive term count has a corresponding chunk.
    go _ _ [] _ = error "Ledger: missing posting chunk"

-- | Pair each posting's new keys with their slots in the group's translation
-- table. The group keeps only the rows, lengths, and table after this pass.
type Assignment s b = (UM.MVector s Word32, [BasePart b])

-- | Consume one group's keys in order, regardless of the order among groups.
assignments :: forall s b. Int -> Encoded b -> ST s ([Assignment s b], ST s [Rows])
assignments known (Encoded chunks bases lengths) = do
    table <- UM.new total
    let pieces :: Int -> [BasePart b] -> [Counts] -> [Assignment s b]
        pieces _ _ [] = []
        pieces offset keys (Counts _ _ n : rest) =
            (UM.slice offset n table, here) : pieces (offset + n) later rest
          where
            (here, later) = splitAt n keys

        -- Invariant: each new number of the group has one slot, written with the
        -- posting that introduced it.
        translated :: ST s [Rows]
        translated = do
            ids <- U.unsafeFreeze table
            let replace :: Word32 -> Word32
                replace i | fromIntegral i < known = i
                          | otherwise              = ids U.! (fromIntegral i - known)
                rows = map (renameRows replace) chunks
            pure
                $ postingRows
                $ (Encoded rows (Remaining []) lengths :: Encoded b)
    pure (pieces 0 (baseList bases) (positions lengths), translated)
  where
    total :: Int
    total = foldl' (\n (Run k (Counts _ _ count)) -> n + k * count) 0 lengths

-- | Fill one posting's slots in agent order.
assign :: forall b s. Partition b
       => Numbering b
       -> Assignment s b
       -> ST s (Numbering b)
assign before (slots, keys) = go before 0 keys
  where
    go :: Numbering b -> Int -> [BasePart b] -> ST s (Numbering b)
    go names _ [] = pure names
    go names i (key : rest) = do
        let (!next, !ident) = numberKey names key
        UM.write slots i (fromIntegral ident)
        go next (i + 1) rest

-- | Restore agent order before packing slices. The supplied function reverses
-- the division of the inputs for any list with one element per agent.
joinEncoded :: forall b. Partition b
            => Int
            -> (forall a. [[a]] -> [a])
            -> [Encoded b]
            -> Batch b
joinEncoded _ _ [one] = batch one
joinEncoded known order groups
    | all noNew groups =
        pack (map postingRows groups) []
    | otherwise = runST $ do
        split <- mapM (assignments known) groups
        -- Separate the references eagerly so outputs cannot retain the old keys.
        let (!inputs, !outputs) = foldl' separate ([], []) split
        Numbering _ _ keys <- foldM assign start
                            $ order
                            $ reverse inputs
        rows <- sequence (reverse outputs)
        pure $! pack rows (reverse keys)
  where
    start :: Numbering b
    start = Numbering HashMap.empty known []

    separate :: ([x], [y]) -> (x, y) -> ([x], [y])
    separate (xs, ys) (x, y) = (x : xs, y : ys)

    noNew :: Encoded b -> Bool
    noNew (Encoded _ (Remaining []) _) = True
    noNew _ = False

    pack :: [[Rows]] -> [BasePart b] -> Batch b
    pack slices fresh = forceList rows `seq` Batch rows fresh
      where
        rows = packRows copyRows
             $ filter ((> 0) . rowCount)
             $ order slices

    forceList :: [a] -> ()
    forceList = foldl' (\_ x -> x `seq` ()) ()

-- * Index additions

-- | Apply net, Not, and Hat increments in posting order.
-- Invariant: each term contributes to the net and its own side.
foldAdds :: forall m a. Monad m
         => (a -> Int -> Double -> Double -> Double -> m a)
         -> a
         -> Rows
         -> m a
foldAdds step initial rows = foldRows single initial rows
  where
    single :: a
           -> Int
           -> Bool
           -> Double
           -> m a
    single acc i True  value = step acc i (negate value) 0 value
    single acc i False value = step acc i value value 0
{-# INLINE foldAdds #-}

-- | Sequence index writes in the same order as the deferred readouts.
forAdds :: Rows -> (Int -> Double -> Double -> Double -> ST s ()) -> ST s ()
forAdds chunk visit = foldAdds (const visit) () chunk
{-# INLINE forAdds #-}

-- | Use the same traversal for pure updates to the pending indexes.
pureAdds :: (a -> Int -> Double -> Double -> Double -> a) -> a -> Rows -> a
pureAdds step initial chunk = runIdentity
                            $ foldAdds (\a i n l r -> Identity (step a i n l r)) initial chunk
{-# INLINE pureAdds #-}

-- * Stable grouping

-- | Count terms per base and scatter their amount positions in posting order.
-- Invariant: the first pass stores counts one slot to the right. The prefix
-- sums become cursors, then exclusive ends. Each term packs a position and side.
byBase :: Int -> [Rows] -> (U.Vector Int, U.Vector Word32)
byBase size chunks = runST fill
  where
    fill :: forall s. ST s (U.Vector Int, U.Vector Word32)
    fill = do
        starts <- UM.replicate (size + 1) 0
        let index :: Word32 -> Int
            index code = fromIntegral (code `shiftR` 2)
            count :: Word32 -> ST s ()
            count code = UM.modify starts (+ 1) (index code + 1)
            accumulate :: Int -> Int -> ST s ()
            accumulate i !total
                | i > size = pure ()
                | otherwise = do
                    here <- UM.read starts i
                    UM.write starts i $! total + here
                    accumulate (i + 1) (total + here)
        mapM_ (U.mapM_ count . rowCodes) chunks
        accumulate 0 0
        terms <- UM.new
               $ sum
               $ map rowCount chunks
        let place :: Int -> [Rows] -> ST s ()
            place _ [] = pure ()
            place offset (Rows codes values : rest) = do
                let entry :: Int -> Int -> ST s ()
                    entry !k !at
                        | k >= U.length codes = pure ()
                        | otherwise = do
                            let !code = codes U.! k
                                !here | testBit code 1 = at
                                      | otherwise      = at + 1
                                !i = index code
                            slot <- UM.read starts i
                            UM.write starts i $! slot + 1
                            UM.write terms slot (fromIntegral here `shiftL` 1 .|. (code .&. 1))
                            entry (k + 1) here
                entry 0 (offset - 1)
                place (offset + U.length values) rest
        place 0 chunks
        (,) <$> U.unsafeFreeze starts <*> U.unsafeFreeze terms

-- | Extract a base's consecutive terms from a stable grouping.
termsAt :: (U.Vector Int, U.Vector Word32) -> Int -> U.Vector Word32
termsAt (ends, terms) i = U.slice start (ends U.! i - start) terms
  where
    start | i == 0    = 0
          | otherwise = ends U.! (i - 1)

-- | Check the 31-bit amount positions before packing any term.
checkAmounts :: [Rows] -> a -> a
checkAmounts chunks result
    | sum (map (U.length . rowAmounts) chunks) `shiftR` 31 /= 0 =
        error "Ledger: too many amounts in one note"
    | otherwise = result

-- * Journal and carryover

-- | Gather terms by base before merging long runs. Each stored amount is boxed once.
algebraOf :: forall b. Partition b => Int -> (Int -> BasePart b) -> [Rows] -> Alg Double b
algebraOf size name chunks = checkAmounts chunks (restore size name chunks)

-- | Build small algebras directly and group larger ones once per base.
restore :: forall b. Partition b => Int -> (Int -> BasePart b) -> [Rows] -> Alg Double b
restore size name chunks
    | 8 * count < size = Algebra.unionsMerge
        [ let !value = amounts V.! fromIntegral (term `shiftR` 1)
          in value Algebra..@ merge (if testBit term 0 then Hat else Not) (name i)
        | (i, term) <- inOrder 0 chunks ]
    | otherwise = Algebra.unionsMerge (go 0)
  where
    count = sum (map rowCount chunks)

    amounts :: V.Vector Double
    amounts = case chunks of
        [Rows _ vs] -> V.convert vs
        _           -> V.concat [V.convert vs | Rows _ vs <- chunks]

    -- Ids with twice the position of the amount plus one for the Hat side.
    inOrder :: Int -> [Rows] -> [(Int, Word32)]
    inOrder _ [] = []
    inOrder offset (Rows codes values : rest) = entry 0 (offset - 1)
      where
        entry :: Int -> Int -> [(Int, Word32)]
        entry k !at
            | k >= U.length codes = inOrder (offset + U.length values) rest
            | otherwise = (fromIntegral (code `shiftR` 2), packed) : entry (k + 1) here
          where
            packed = fromIntegral here `shiftL` 1 .|. (code .&. 1)
            code   = codes U.! k
            here   = if testBit code 1 then at else at + 1 :: Int

    buckets :: (U.Vector Int, U.Vector Word32)
    buckets = byBase size chunks

    go :: Int -> [Alg Double b]
    go i | i >= size = []
         | U.null terms = go (i + 1)
         | otherwise    = one (name i) terms (go (i + 1))
      where
        terms = termsAt buckets i

    -- For a pair, two inserts avoid constructing a separate map for one base.
    one :: BasePart b -> U.Vector Word32 -> [Alg Double b] -> [Alg Double b]
    one coordinates terms rest
        | width == 1 = scalar 0 : rest
        | width == 2 = scalar 0 : scalar 1 : rest
        | otherwise  = Algebra.unionsMerge [scalar at | at <- [0 .. width - 1]] : rest
      where
        width = U.length terms
        scalar :: Int -> Alg Double b
        scalar at = value Algebra..@ (if testBit term 0 then onHat else onNot)
          where
            term   = terms U.! at
            !value = amounts V.! fromIntegral (term `shiftR` 1)
        onNot = merge Not coordinates
        onHat = merge Hat coordinates

-- | Exact Not and Hat sums of some chunks, by id.
-- Invariant: both arrays start at zero. Each term updates only its own side.
-- Freeze both arrays after the final term, without retaining writable aliases.
exactSides :: Int -> [Rows] -> (V.Vector (Accum Double), V.Vector (Accum Double))
exactSides size chunks = runST $ do
    left  <- VM.replicate size emptyAccum
    right <- VM.replicate size emptyAccum
    mapM_ (\rows -> forRows rows (\i isHat' value -> do
        let column = if isHat' then right else left
        total <- VM.read column i
        VM.write column i $! addAccum value total)) chunks
    (,) <$> V.unsafeFreeze left <*> V.unsafeFreeze right
