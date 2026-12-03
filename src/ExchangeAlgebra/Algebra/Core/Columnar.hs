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
    , buildBatch
    , foldBatch
    , foldRows
    , batchSize
    ) where

import Control.Monad.ST (ST, runST)
import Data.Text (Text)
import GHC.Float (castDoubleToWord64)
import qualified Data.HashMap.Strict as H
import qualified Data.IntMap.Strict as IM
import Data.List (findIndex, foldl')
import Data.STRef
import Type.Reflection (typeRep, eqTypeRep, (:~~:)(HRefl))
import qualified Data.Vector.Strict as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8, Word32)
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
foldBatch step = foldRows consume
  where
    consume acc _ width term = loop 0 acc
      where
        loop i !a
            | i == width = a
            | otherwise = case term i of
                (side, bp, value) -> loop (i + 1) (step a side bp value)

-- | Read complete rows, retaining the order and grouping of their short sums.
{-# INLINABLE foldRows #-}
foldRows :: (a -> Maybe Association -> Int -> (Int -> (Hat, bp, v)) -> a)
         -> a -> Batch v bp -> a
foldRows visit start (Batch _ schedule tables) = case schedule of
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
            many i seen
                | H.size seen > limit = True
                | i == V.length values = False
                | otherwise =
                    let x = values V.! i
                    in case H.lookup x seen of
                        Just old | sameElement x old -> many (i + 1) seen
                                 | otherwise -> True
                        Nothing -> many (i + 1) (H.insert x x seen)
        reader <- if V.all (equal first) values
            then pure (pure (const first))
            else if many 0 H.empty
                then pure (pure (values V.!))
                else dictionary pools values
        modifySTRef' previous (Previous values reader :)
        pure reader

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

-- | Compose the frozen field readers with the original tuple constructor.
compileBasis :: STRef s [Pool s] -> STRef s [Previous s]
             -> V.Vector bp -> Layout bp r -> ST s (Freeze s r)
compileBasis _ _ _ (Constant result) = pure (pure (const result))
compileBasis pools previous bases (fn :$ project) = do
    left <- compileBasis pools previous bases fn
    right <- elementColumn pools previous (V.map project bases)
    pure $ do
        f <- left
        x <- right
        pure (\i -> f i (x i))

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

-- | Register the columns for the rows of one recurring shape.
compileTable :: (HatVal v, HasElementKeys bp) => Maybe Association -> Layout bp bp
             -> STRef s [Pool s]
             -> V.Vector (Row v bp) -> ST s (ST s (Table v bp))
compileTable origin layout pools rows = do
    previous <- newSTRef []
    amounts <- newSTRef []
    let term k = do
            let !(side, _, _) = V.head rows V.! k
                bases  = V.map (\r -> let (_, b, _) = r V.! k in b) rows
                values = V.map (\r -> let (_, _, v) = r V.! k in v) rows
            bp <- compileBasis pools previous bases layout
            old <- readSTRef amounts
            let get [] = let !reader = valueReader values in reader
                get ((other, reader) : rest)
                    | V.and (V.zipWith sameAmount values other) = reader
                    | otherwise = get rest
                !amount = get old
            modifySTRef' amounts ((values, amount) :)
            pure $ do
                basis <- bp
                pure (side, basis, amount)
    pending <- V.generateM (V.length (V.head rows)) term
    pure (Shaped origin <$> V.mapM id pending)

-- | A row outside the four templates keeps its own boundaries and side bits.
compileGeneric :: (HatVal v, Element bp) => STRef s [Pool s]
               -> V.Vector (Maybe Association) -> V.Vector (Row v bp) -> ST s (ST s (Table v bp))
compileGeneric pools origins rows = do
    previous <- newSTRef []
    let !flat = V.concat (V.toList rows)
        !offsets = U.scanl' (+) 0 (U.generate (V.length rows) (V.length . (rows V.!)))
        !sides = U.generate (V.length flat) (\i -> let (h, _, _) = flat V.! i in h == Hat)
        !amount = valueReader (V.map (\(_, _, v) -> v) flat)
    basis <- elementColumn pools previous (V.map (\(_, b, _) -> b) flat)
    pure $ do
        readBasis <- basis
        pure (Generic origins offsets sides readBasis amount)

-- | The first four side sequences of at most eight terms get templates.
-- Grouping is local to the build. The schedule recovers original row order.
{-# INLINABLE buildBatch #-}
buildBatch :: (HatVal v, HasElementKeys bp) => [(Maybe Association, Row v bp)] -> Batch v bp
buildBatch [] = Batch 0 (Uniform 0) V.empty
buildBatch rows@((_, firstRow) : _) = runST $ do
    pools <- newSTRef []
    let (_, first, _) = V.head firstRow
        !layout = basisLayout first
        add (!shapes, !groups, !slots, !total) tagged@(origin, terms) =
            let shape = (origin, V.map (\(h, _, _) -> h) terms)
                (tag, shapes')
                    | V.length terms > maxRowWidth = (4, shapes)
                    | Just i <- findIndex (== shape) shapes = (i, shapes)
                    | length shapes < 4 = (length shapes, shapes ++ [shape])
                    | otherwise = (4, shapes)
                (n, rev) = IM.findWithDefault (0, []) tag groups
                !n' = n + 1
                !groups' = IM.insert tag (n', tagged : rev) groups
            in (shapes', groups', (fromIntegral tag, n) : slots, total + V.length terms)
        (_, groups, slots, count) = foldl' add ([], IM.empty, [], 0) rows
        compile tag = case IM.lookup tag groups of
            Nothing -> pure (pure Unused)
            Just (_, rev) ->
                let !tagged = V.fromList (reverse rev)
                    !ordered = V.map snd tagged
                    !origin = fst (V.head tagged)
                in if tag == 4 then compileGeneric pools (V.map fst tagged) ordered
                   else compileTable origin layout pools ordered
        !schedule = case IM.toList groups of
            [(0, (n, _))] -> Uniform n
            _ -> Mixed (U.fromList (reverse slots))
    pending <- V.generateM (fst (IM.findMax groups) + 1) compile
    tables <- V.mapM id pending
    pure (Batch count schedule tables)
