{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeOperators #-}

-- | Column storage for checked, nonempty rows of terms.
module ExchangeAlgebra.Algebra.Core.Columnar
    ( Batch
    , Term(..)
    , Association(..)
    , maxRowWidth
    , Rows(..)
    , buildBatch
    , foldBatch
    , foldRows
    , batchSize
    ) where

import Control.Monad.ST (ST, runST)
import Data.Text (Text)
import GHC.Float (castDoubleToWord64)
import qualified Data.HashMap.Strict as H
import Control.Monad (when)
import Data.Bits (shiftL, shiftR, setBit, testBit)
import Data.Hashable (hash)
import Data.List (find)
import qualified Data.Vector.Generic.Mutable as GM
import qualified Data.Vector.Strict.Mutable as MV
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.STRef
import Type.Reflection (typeRep, eqTypeRep, (:~~:)(HRefl))
import qualified Data.Vector.Strict as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8, Word32, Word64)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)

import ExchangeAlgebra.Algebra.Base.Representation (Hat(..))
import ExchangeAlgebra.Algebra.Element.Representation
    ( CountUnit, Element, ElementKey(..), HasElementKeys(..) )
import ExchangeAlgebra.Algebra.Value.Class (HatVal(..), ValueStorage(..))

-- | A term whose value and hat base have passed the singleton check.
data Term v b = Term !v !b

-- | Parenthesization of a short sum. The old singleton insertion and map
-- union can build different collision buckets for the same ordered terms.
data Association = Leaf | Join !Association !Association deriving Eq

-- | Largest contiguous sum that the row builder keeps in term order.
maxRowWidth :: Int
maxRowWidth = 8

-- | A template has a fixed sequence of sides. Row offsets refer to rows of
-- that template only. A uniform batch has no per-row scheduling overhead.
data Schedule = Uniform !Int | Mixed !(U.Vector (Word8, Int))

-- | Column readers for a fixed shape, or offsets and columns for variable-width rows.
data Table v bp = Shaped !(Maybe Association) !(V.Vector (Hat, Int -> bp, Int -> v))
                | Generic !(V.Vector (Maybe Association)) !(U.Vector Int)
                          !(U.Vector Bool) !(ReadAt bp) !(ReadAt v)
                | Unused

-- | Number of terms, scheduling information, and the tables of a single sum.
data Batch v bp = Batch !Int !Schedule !(V.Vector (Table v bp))

-- | Return the number of stored terms in constant time.
batchSize :: Batch v bp -> Int
batchSize (Batch n _ _) = n

-- | Fold scalar terms in the input order without constructing a map.
{-# INLINABLE foldBatch #-}
foldBatch :: (a -> Hat -> bp -> v -> a) -> a -> Batch v bp -> a
foldBatch step = foldScheduled row
  where
    row acc Unused _ = acc
    row acc (Shaped _ terms) i = V.foldl' visit acc terms
      where
        visit a (side, basis, value) = step a side (basis i) (value i)
    row acc (Generic _ offsets hats bases values) i = loop (offsets U.! i) acc
      where
        !end = offsets U.! (i + 1)
        loop j !a
            | j == end = a
            | otherwise = loop (j + 1) (step a (if hats U.! j then Hat else Not) (bases j) (values j))

-- | Read complete rows, retaining the order and grouping of their short sums.
{-# INLINABLE foldRows #-}
foldRows :: (a -> Maybe Association -> Int -> (Int -> (Hat, bp, v)) -> a)
         -> a -> Batch v bp -> a
foldRows visit = foldScheduled row
  where
    row acc Unused _ = acc
    row acc (Generic origins offsets hats bases values) i =
        visit acc (origins V.! i) (offsets U.! (i + 1) - begin) term
      where
        !begin = offsets U.! i
        term k = let j = begin + k
                 in (if hats U.! j then Hat else Not, bases j, values j)
    row acc (Shaped origin terms) i = visit acc origin (V.length terms) term
      where
        term k = case terms V.! k of
            (side, bp, value) -> (side, bp i, value i)

-- | Visit each row with its table-local offset.
{-# INLINE foldScheduled #-}
foldScheduled :: (a -> Table v bp -> Int -> a) -> a -> Batch v bp -> a
foldScheduled row start (Batch _ schedule tables) = case schedule of
    Uniform 0 -> start
    Uniform n -> loop 0 start
      where
        !table = V.head tables
        loop i !acc
            | i == n = acc
            | otherwise = loop (i + 1) (row acc table i)
    Mixed slots -> U.foldl' next start slots
      where
        next acc (tag, i) = row acc (tables V.! fromIntegral tag) i

-- | A positive pointer test proves identity. A negative result is inconclusive.
sameObject :: a -> a -> Bool
sameObject !a !b = isTrue# (reallyUnsafePtrEquality# a b)

-- | For user-defined elements, Eq alone can discard a label visible in a
-- reconstructed tuple. Only reuse an actual shared object in those columns.
-- These built-in element types have equality on their entire payload.
sameElement :: forall a. Element a => a -> a -> Bool
sameElement
    | Just HRefl <- eqTypeRep (typeRep @a) (typeRep @Int) = (==)
    | Just HRefl <- eqTypeRep (typeRep @a) (typeRep @Text) = (==)
    | Just HRefl <- eqTypeRep (typeRep @a) (typeRep @CountUnit) = (==)
    | otherwise = sameObject

-- | Each element type has one pool per sigma. Only the dense forward vector
-- escapes runST. Freezing is deferred until all templates have registered.
data Pool s where
    Pool :: Element a => STRef s (H.HashMap a (a, Int), Int, [a])
         -> STRef s (Maybe (V.Vector a)) -> Pool s

-- | Look up a field at its zero-based row offset.
type ReadAt a = Int -> a

-- | Resolve a registered column after all dictionaries have been filled.
type Freeze s a = ST s (ReadAt a)

-- | Intern a low-cardinality column into the pool for its element type.
dictionary :: forall a s. Element a => STRef s [Pool s] -> V.Vector a -> ST s (Freeze s a)
dictionary pools values = readSTRef pools >>= choose
  where
    choose [] = do
        reverseIndex <- newSTRef (H.empty, 0, [])
        frozen <- newSTRef Nothing
        modifySTRef' pools (Pool reverseIndex frozen :)
        register reverseIndex frozen
    choose (Pool (index :: STRef s (H.HashMap b (b, Int), Int, [b])) frozen : rest) =
        case eqTypeRep (typeRep @a) (typeRep @b) of
            Just HRefl -> register index frozen
            Nothing -> choose rest

    register index frozen = do
        let intern value = do
                (codes, next, rev) <- readSTRef index
                case H.lookup value codes of
                    Just (old, i) | sameElement old value -> pure i
                    _ -> do
                        let !codes' = H.insert value (value, next) codes
                            !next' = next + 1
                        writeSTRef index (codes', next', value : rev)
                        pure next
        ids <- U.generateM (V.length values) (intern . (values V.!))
        (_, size, _) <- readSTRef index
        -- Freeze the code vector once, including when several positions reuse it.
        let !codeAt = if toInteger size <= toInteger (maxBound :: Word32)
                then let !short = U.map fromIntegral ids :: U.Vector Word32
                     in \i -> fromIntegral (short U.! i)
                else (ids U.!)
        pure $ do
            existing <- readSTRef frozen
            forward <- case existing of
                Just v -> pure v
                Nothing -> do
                    (_, _, rev) <- readSTRef index
                    let !v = V.fromList (reverse rev)
                    writeSTRef frozen (Just v)
                    pure v
            pure (\i -> forward V.! codeAt i)

-- | A candidate for reuse across positions within the current template.
data Previous s where
    Previous :: Element a => V.Vector a -> Freeze s a -> Previous s

-- | Choose a constant, an existing column, dictionary codes, or boxed elements.
elementColumn :: forall s a. Element a
              => STRef s [Pool s] -> STRef s [Previous s] -> V.Vector a -> ST s (Freeze s a)
elementColumn pools previous values = readSTRef previous >>= choose
  where
    equal = sameElement
    choose (Previous (old :: V.Vector b) reader : rest) =
        case eqTypeRep (typeRep @a) (typeRep @b) of
            Just HRefl | V.and (V.zipWith equal old values) -> pure reader
            _ -> choose rest
    choose [] = do
        let !first = V.head values
            limit = V.length values `div` 2
            many i !distinct seen
                | distinct > limit = True
                | i == V.length values = False
                | otherwise =
                    let x = values V.! i
                    in case H.lookup x seen of
                        Just old | sameElement x old -> many (i + 1) distinct seen
                                 | otherwise -> True
                        Nothing -> many (i + 1) (distinct + 1) (H.insert x x seen)
        reader <- if V.all (equal first) values
            then pure (pure (const first))
            else do
                dense <- highCardinality values
                if dense || many 0 0 H.empty
                    then pure (pure (values V.!))
                    else dictionary pools values
        modifySTRef' previous (Previous values reader :)
        pure reader

-- | Occupied hash buckets give a lower bound on distinct elements. A
-- collision can only leave the decision to the exact check. This avoids
-- building a temporary map of half a large column of distinct bases.
highCardinality :: Element a => V.Vector a -> ST s Bool
highCardinality values
    | n < 128 = pure False
    | otherwise = do
        bits <- UM.replicate wordsNeeded (0 :: Word64)
        let loop !i !occupied
                | occupied > n `quot` 2 = pure True
                | occupied + (n - i) <= n `quot` 2 = pure False
                | otherwise = do
                    let bucket = hash (values V.! i) `mod` (wordsNeeded * 64)
                        word = bucket `shiftR` 6
                        bit = bucket `rem` 64
                    mask <- UM.read bits word
                    if testBit mask bit then loop (i + 1) occupied
                    else UM.write bits word (setBit mask bit) >> loop (i + 1) (occupied + 1)
        loop 0 0
  where
    n = V.length values
    wordsNeeded = 1 + n `quot` 32

-- | Recover the tuple type from the first row's class dictionaries. Once
-- established, every projection below operates on the actual tuple.
data Layout bp r where
    Constant :: r -> Layout bp r
    (:$) :: Element a => Layout bp (a -> r) -> (bp -> a) -> Layout bp r
infixl 4 :$

-- | Match the actual tuple type once, with the first term as a witness.
basisLayout :: forall bp. HasElementKeys bp => bp -> Layout bp bp
basisLayout first = case toElementKeys first of
    [ElementKey (_ :: a), ElementKey (_ :: b)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b)) ->
            Constant (,)
                :$ (\(x, _) -> x)
                :$ (\(_, x) -> x)
    [ElementKey (_ :: a), ElementKey (_ :: b), ElementKey (_ :: c)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b, c)) ->
            Constant (,,)
                :$ (\(x, _, _) -> x)
                :$ (\(_, x, _) -> x)
                :$ (\(_, _, x) -> x)
    [ElementKey (_ :: a), ElementKey (_ :: b), ElementKey (_ :: c), ElementKey (_ :: d)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b, c, d)) ->
            Constant (,,,)
                :$ (\(x, _, _, _) -> x)
                :$ (\(_, x, _, _) -> x)
                :$ (\(_, _, x, _) -> x)
                :$ (\(_, _, _, x) -> x)
    [ElementKey (_ :: a), ElementKey (_ :: b), ElementKey (_ :: c), ElementKey (_ :: d), ElementKey (_ :: e)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b, c, d, e)) ->
            Constant (,,,,)
                :$ (\(x, _, _, _, _) -> x)
                :$ (\(_, x, _, _, _) -> x)
                :$ (\(_, _, x, _, _) -> x)
                :$ (\(_, _, _, x, _) -> x)
                :$ (\(_, _, _, _, x) -> x)
    [ElementKey (_ :: a), ElementKey (_ :: b), ElementKey (_ :: c), ElementKey (_ :: d), ElementKey (_ :: e), ElementKey (_ :: f)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b, c, d, e, f)) ->
            Constant (,,,,,)
                :$ (\(x, _, _, _, _, _) -> x)
                :$ (\(_, x, _, _, _, _) -> x)
                :$ (\(_, _, x, _, _, _) -> x)
                :$ (\(_, _, _, x, _, _) -> x)
                :$ (\(_, _, _, _, x, _) -> x)
                :$ (\(_, _, _, _, _, x) -> x)
    [ElementKey (_ :: a), ElementKey (_ :: b), ElementKey (_ :: c), ElementKey (_ :: d), ElementKey (_ :: e), ElementKey (_ :: f), ElementKey (_ :: g)]
        | Just HRefl <- eqTypeRep (typeRep @bp) (typeRep @(a, b, c, d, e, f, g)) ->
            Constant (,,,,,,)
                :$ (\(x, _, _, _, _, _, _) -> x)
                :$ (\(_, x, _, _, _, _, _) -> x)
                :$ (\(_, _, x, _, _, _, _) -> x)
                :$ (\(_, _, _, x, _, _, _) -> x)
                :$ (\(_, _, _, _, x, _, _) -> x)
                :$ (\(_, _, _, _, _, x, _) -> x)
                :$ (\(_, _, _, _, _, _, x) -> x)
    _ -> Constant id :$ id

-- | Select the boxed or unboxed executable at compile time.
unboxValues :: Bool
#ifdef EA_UNBOXED_COLUMNS
unboxValues = True
#else
unboxValues = False
#endif

-- | An AsDouble column preserves every bit. Other types require pointer identity.
sameAmount :: HatVal v => v -> v -> Bool
sameAmount = case valueStorage of
    Boxed -> sameObject
    AsDouble to _ -> \a b -> castDoubleToWord64 (to a) == castDoubleToWord64 (to b)

-- | Force the value vector before publishing its indexed reader.
valueReader :: HatVal v => V.Vector v -> ReadAt v
valueReader !values = case valueStorage of
    AsDouble to from | unboxValues ->
        let !raw = U.generate (V.length values) (to . (values V.!))
        in from . (raw U.!)
    _ -> (values V.!)

-- | Nonempty checked terms in the order supplied by the row builder.
type Row v bp = V.Vector (Hat, bp, v)

-- | Checked rows in input order. The end carries any legacy-map suffix.
data Rows v bp end = End end | Row !(Maybe Association) !(Row v bp) (Rows v bp end)

-- | Grow an array geometrically and return its current writable storage.
ensure :: GM.MVector m a => STRef s (m s a) -> Int -> ST s (m s a)
ensure ref i = do
    old <- readSTRef ref
    let capacity = GM.length old
    if i < capacity then pure old else do
        grown <- GM.grow old (max (i + 1 - capacity) (max 8 capacity))
        writeSTRef ref grown
        pure grown

-- | A constant column needs no array until its first differing row.
data Samples s a = EmptyColumn | ConstantColumn !a | ArrayColumn !(MV.MVector s a)

type WriteAt s a = Int -> a -> ST s ()

-- | Store each distinct position in a dense prefix once a constant splits.
newColumn :: (a -> a -> Bool)
          -> ST s (WriteAt s a, Int -> ST s (Either a (V.Vector a)))
newColumn same = do
    ref <- newSTRef EmptyColumn
    let put i !x = readSTRef ref >>= \state -> case state of
            EmptyColumn -> writeSTRef ref (ConstantColumn x)
            ConstantColumn first -> when (not (same first x)) $ do
                buffer <- MV.new (max 8 (i + 1))
                MV.set (MV.take i buffer) first
                MV.write buffer i x
                writeSTRef ref (ArrayColumn buffer)
            ArrayColumn buffer -> do
                target <- if i < MV.length buffer then pure buffer else do
                    grown <- MV.grow buffer (MV.length buffer)
                    writeSTRef ref (ArrayColumn grown)
                    pure grown
                MV.write target i x
        freeze n = readSTRef ref >>= \state -> case state of
            EmptyColumn -> pure (Right V.empty)
            ConstantColumn first -> pure (Left first)
            ArrayColumn buffer -> Right <$> V.freeze (MV.take n buffer)
    pure (put, freeze)

-- | Project a basis directly into its component columns while its row is live.
basisWriter :: STRef s [Pool s] -> STRef s [Previous s] -> Layout bp r
            -> ST s (WriteAt s bp, Int -> ST s (Freeze s r))
basisWriter _ _ (Constant result) = pure (\_ _ -> pure (), \_ -> pure (pure (const result)))
basisWriter pools previous (fn :$ project) = do
    (putLeft, endLeft) <- basisWriter pools previous fn
    (putRight, endRight) <- newColumn sameElement
    let put i bp = putLeft i bp >> putRight i (project bp)
        end n = do
            left <- endLeft n
            field <- endRight n
            right <- either (pure . pure . const) (elementColumn pools previous) field
            pure $ do
                f <- left
                x <- right
                pure (\i -> f i (x i))
    pure (put, end)

-- | Each table writes incoming rows and registers its columns in the shared pools.
data Writer s v bp = Writer
    (Int -> Maybe Association -> Row v bp -> ST s ())
    (Int -> ST s (ST s (Table v bp)))

shapedWriter :: (HatVal v, HasElementKeys bp) => Maybe Association -> Layout bp bp
             -> STRef s [Pool s] -> Row v bp -> ST s (Writer s v bp)
shapedWriter origin layout pools first = do
    previous <- newSTRef []
    amounts <- newSTRef []
    let position (side, _, _) = do
            (putBase, endBase) <- basisWriter pools previous layout
            (putValue, endValue) <- newColumn sameAmount
            let put i (_, bp, value) = putBase i bp >> putValue i value
                end n = do
                    basis <- endBase n
                    field <- endValue n
                    amount <- case field of
                        Left x -> pure (const x)
                        Right values -> do
                            readers <- readSTRef amounts
                            case find (V.and . V.zipWith sameAmount values . fst) readers of
                                Just (_, reader) -> pure reader
                                Nothing -> do
                                    let !reader = valueReader values
                                    modifySTRef' amounts ((values, reader) :)
                                    pure reader
                    pure $ do
                        bp <- basis
                        pure (side, bp, amount)
            pure (put, end)
    columns <- V.mapM position first
    let put i _ terms = V.imapM_ (\k (write, _) -> write i (terms V.! k)) columns
        end n = do
            pending <- V.mapM (\(_, finish) -> finish n) columns
            pure (Shaped origin <$> V.mapM id pending)
    pure (Writer put end)

-- | Append variable-width rows directly to flat term columns.
genericWriter :: (HatVal v, Element bp) => STRef s [Pool s] -> ST s (Writer s v bp)
genericWriter pools = do
    previous <- newSTRef []
    origins <- MV.new 0 >>= newSTRef
    offsets <- UM.replicate 1 (0 :: Int) >>= newSTRef
    hats <- UM.new 0 >>= newSTRef
    (putBase, endBase) <- newColumn sameElement
    (putValue, endValue) <- newColumn sameAmount
    let put i origin terms = do
            os <- ensure origins i
            MV.write os i origin
            ends <- ensure offsets (i + 1)
            start <- UM.read ends i
            let !next = start + V.length terms
            UM.write ends (i + 1) next
            bits <- ensure hats (next - 1)
            V.imapM_ (\k (side, bp, v) -> do
                let j = start + k
                UM.write bits j (side == Hat)
                putBase j bp
                putValue j v) terms
        end n = do
            os <- readSTRef origins >>= V.freeze . MV.take n
            ends <- readSTRef offsets >>= U.freeze . UM.take (n + 1)
            let total = U.last ends
            bits <- readSTRef hats >>= U.freeze . UM.take total
            field <- endBase total
            basis <- either (pure . pure . const) (elementColumn pools previous) field
            amount <- either const valueReader <$> endValue total
            pure $ do
                bp <- basis
                pure (Generic os ends bits bp amount)
    pure (Writer put end)

-- | Encode the width and sides of a short row without allocating a side vector.
shapeCode :: Row v bp -> Int
shapeCode = V.foldl' (\bits (h, _, _) -> (bits `shiftL` 1) + fromEnum (h == Hat)) 1

-- | Consume the input once. Table-local offsets retain the order of interleaved rows.
{-# INLINABLE buildBatch #-}
buildBatch :: (HatVal v, HasElementKeys bp) => Maybe Association -> Row v bp -> Rows v bp end
           -> (Batch v bp, end)
buildBatch origin first rest = runST $ do
    pools <- newSTRef []
    let (_, bp, _) = V.head first
        !layout = basisLayout bp
    shapes <- newSTRef []
    writers <- MV.replicate 5 Nothing
    counts <- UM.replicate 5 (0 :: Int)
    slots <- UM.new 0 >>= newSTRef
    let register tag action = do
            writer <- action
            MV.write writers tag (Just writer)
            pure (tag, writer)
        choose assoc terms
            | V.length terms > maxRowWidth = generic
            | otherwise = do
                known <- readSTRef shapes
                let !code = shapeCode terms
                case find (\(c, a, _, _) -> code == c && assoc == a) known of
                    Just (_, _, tag, writer) -> pure (tag, writer)
                    Nothing | length known < 4 -> do
                        (tag, writer) <- register (length known) (shapedWriter assoc layout pools terms)
                        writeSTRef shapes ((code, assoc, tag, writer) : known)
                        pure (tag, writer)
                    Nothing -> generic
        generic = MV.read writers 4 >>= maybe (register 4 (genericWriter pools)) (pure . (,) 4)
        add !n !total assoc terms tailRows = do
            (tag, Writer put _) <- choose assoc terms
            i <- UM.read counts tag
            put i assoc terms
            UM.write counts tag (i + 1)
            when (tag /= 0 || i /= n) $ do
                old <- readSTRef slots
                target <- ensure slots n
                when (UM.null old) $
                    let fill j | j == n = pure ()
                               | otherwise = UM.write target j (0, j) >> fill (j + 1)
                    in fill 0
                UM.write target n (fromIntegral tag, i)
            let !total' = total + V.length terms
            case tailRows of
                Row a r rs -> add (n + 1) total' a r rs
                End result -> do
                    stored <- readSTRef slots
                    schedule <- if UM.null stored then pure (Uniform (n + 1))
                                else Mixed <$> U.freeze (UM.take (n + 1) stored)
                    usedGeneric <- UM.read counts 4
                    numShapes <- length <$> readSTRef shapes
                    let numTables = if usedGeneric == 0 then numShapes else 5
                    pending <- V.generateM numTables $ \t -> do
                        table <- MV.read writers t
                        size <- UM.read counts t
                        case table of
                            Nothing -> pure (pure Unused)
                            Just (Writer _ finish) -> finish size
                    tables <- V.mapM id pending
                    pure (Batch total' schedule tables, result)
    add 0 0 origin first rest
