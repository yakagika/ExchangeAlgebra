{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE GADTs #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE TypeOperators #-}

-- | Column storage for checked, nonempty rows of terms.
module ExchangeAlgebra.Algebra.Core.Columnar
    ( Batch
    , Term(..)
    , Association(..)
    , maxRowWidth
    , Rows(..)
    , buildBatch
    , buildResidualBatch
    , foldBatch
    , foldBatchEntries
    , foldPreparedGroups
    , GroupMode(..)
    , foldBarBatch
    , barSteps
    , withoutOppositeStreams
    , largestPosition
    , supplementaryQuery
    , hasSupplementaryCoordinates
    , foldExact
    , foldSelected
    , foldAmounts
    , foldBalanceGroups
    , supportsColumnMap
    , foldRows
    , reverseBatch
    , mapBatchBases
    , canonicalPosition
    , sameBasis
    , sameObject
    , batchSize

    -- * Test support
    , hashBucket
    , reverseIndexDetails
    , residualPositionShapes
    , sharesAmountColumns
    , sharesVaryingColumn
    ) where

import Control.Monad.ST (ST, runST)
import Data.Text (Text)
import GHC.Float (castDoubleToWord64)
import qualified Data.HashMap.Strict as H
import Control.Monad (guard, unless, when)
import System.Mem.StableName (eqStableName, makeStableName)
import Data.Bits ((.&.), bit, popCount, countLeadingZeros, finiteBitSize, shiftL, shiftR, setBit, testBit, xor)
import Data.Hashable (hash)
import Data.List (find, foldl', partition)
import Data.Maybe (isNothing)
import qualified Data.IntSet as IS
import qualified Data.Vector.Generic.Mutable as GM
import qualified Data.Vector.Strict.Mutable as MV
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.STRef
import Type.Reflection
    ( SomeTypeRep(..), TyCon, eqTypeRep, splitApps, typeRep, typeRepTyCon, (:~~:)(HRefl) )
import qualified Data.Vector.Strict as V
import qualified Data.Vector.Unboxed as U
import Data.Word (Word8, Word16, Word32, Word64)
import GHC.Exts (isTrue#, reallyUnsafePtrEquality#)

import ExchangeAlgebra.Algebra.Base.Representation (Hat(..))
import ExchangeAlgebra.Algebra.Element.Representation
    ( CountUnit, Element(..), ElementKey(..), HasElementKeys(..), matchesQuery )
import ExchangeAlgebra.Algebra.Value.Accum (twoSum)
import ExchangeAlgebra.Algebra.Value.Class (HatVal(..), ValueStorage(..))

-- | A term whose value and hat base have passed the singleton check.
data Term v b = Term !v !b

-- | Parenthesization of a short sum. Singleton insertion and map union
-- can build different collision buckets for the same ordered terms.
data Association = Leaf | Join !Association !Association deriving Eq

-- | Largest contiguous sum that the row builder keeps in term order.
maxRowWidth :: Int
maxRowWidth = 8

-- | A template has a fixed sequence of sides. Row offsets refer to rows of
-- that template only. A uniform batch has no per-row scheduling overhead.
data Schedule = Uniform !Int | Mixed !(U.Vector (Word8, Int))

-- | Column readers for a fixed shape, or offsets and columns for variable-width rows.
data Table v bp = Shaped !(Maybe Association) !Int !(V.Vector (Position v bp))
                | Generic !(V.Vector (Maybe Association)) !(U.Vector Int)
                          !Bool !(U.Vector Bool) !(ReadAt bp) !(Columns bp) !(ReadAt v)
                | Unused

-- | Number of terms, scheduling information, and the tables of a single sum.
data Batch v bp = Batch !Int !Schedule !(V.Vector (Table v bp))

-- | Return the number of stored terms in constant time.
batchSize :: Batch v bp -> Int
batchSize (Batch n _ _) = n

-- | Reverse each template position and reinterpret the side bits of variable-width rows.
-- Cost is proportional to the number of template positions and tables.
reverseBatch :: Batch v bp -> Batch v bp
reverseBatch (Batch total schedule tables) = Batch total schedule (V.map flipTable tables)
  where
    flipTable Unused = Unused
    flipTable (Shaped origin n positions) = Shaped origin n (V.map flipPosition positions)
    flipTable (Generic origins offsets hatBit bits basis axes at) =
        Generic origins offsets (not hatBit) bits basis axes at
    flipPosition (Position Hat bp axes at) = Position Not bp axes at
    flipPosition (Position Not bp axes at) = Position Hat bp axes at
    -- Invariant: sigma supplies only Hat or Not by testing isHat at row entry.
    flipPosition (Position HatNot _ _ _) = error "reverseBatch: wildcard side in a posting"

-- | Compare row bits against the value representing the requested side.
hasSide :: U.Vector Bool -> Bool -> Hat -> Int -> Bool
hasSide bits hatBit side = (== wanted) . (bits U.!)
  where
    wanted = if side == Hat then hatBit else not hatBit

-- | Fold scalar terms in the input order without constructing a map.
{-# INLINABLE foldBatch #-}
foldBatch :: (a -> Hat -> bp -> v -> a) -> a -> Batch v bp -> a
foldBatch step = foldScheduled row
  where
    row acc Unused _ = acc
    row acc (Shaped _ _ terms) i = V.foldl' visit acc terms
      where
        visit a (Position side basis _ value) = step a side (basis i) (value i)
    row acc (Generic _ offsets hatBit hats bases _ values) i = loop (offsets U.! i) acc
      where
        !end = offsets U.! (i + 1)
        loop j !a
            | j == end = a
            | otherwise =
                let side = if hats U.! j == hatBit then Hat else Not
                in loop (j + 1) (step a side (bases j) (values j))

-- | Fold scalar terms in construction order. Open the positions of a
-- uniform batch before entering its row loop.
{-# INLINE foldBatchEntries #-}
foldBatchEntries :: (a -> Hat -> bp -> v -> a) -> a -> Batch v bp -> a
foldBatchEntries step = entries
  where
    entries start batch@(Batch _ schedule tables) = case schedule of
        Uniform 0 -> start
        Uniform n
            | Shaped _ _ positions <- V.head tables -> shaped start n positions
        _ -> foldBatch step start batch
    shaped start n positions
        | width == 1
        , Position side base _ amount <- V.head positions =
            rangeFold (\acc i -> step acc side (base i) (amount i)) start n
        | otherwise = rangeFold row start n
      where
        !width = V.length positions
        row acc i = visit 0 acc
          where
            visit !j !a
                | j == width = a
                | Position side base _ amount <- positions V.! j =
                    visit (j + 1) (step a side (base i) (amount i))

-- | Fold amounts alone. Avoid reconstructing any base or looking up a group.
foldAmounts :: (s -> v -> s) -> s -> Batch v bp -> s
{-# INLINE foldAmounts #-}
foldAmounts f start (Batch _ _ tables) = V.foldl' table start tables
  where
    table a Unused = a
    table a (Shaped _ n positions) = V.foldl' position a positions
      where position acc (Position _ _ _ at) = rangeFold (\z i -> f z (at i)) acc n
    table a (Generic _ _ _ hats _ _ at) =
        rangeFold (\z i -> f z (at i)) a (U.length hats)

-- | Emit signed contributions in row order. A dictionary shared by all
-- varying fields lets the selector run once per distinct stored base.
{-# INLINE foldBalanceGroups #-}
foldBalanceGroups :: HatVal v => (bp -> Maybe k) -> (a -> k -> Accum v -> a)
                  -> a -> Batch v bp -> a
foldBalanceGroups keyOf emit start (Batch _ _ tables) = V.foldl' table start tables
  where
    table z Unused = z
    table z (Shaped _ n positions) = V.foldl' (position n) z positions
    table z (Generic _ _ hatBit hats basis (Columns axes _) amount) =
        groups z (U.length hats) basis axes add id
      where
        add acc i
            | hats U.! i == hatBit = mergeAccum acc (negateAccum (addAccum (amount i) emptyAccum))
            | otherwise = addAccum (amount i) acc
    position n z (Position side basis (Columns axes _) amount) =
        groups z n basis axes (\acc i -> addAccum (amount i) acc)
            (if side == Hat then negateAccum else id)
    groups z n basis axes add finish
        | any opaque axes = byRow (keyOf . basis)
        | [] <- columns = case keyOf (basis 0) of
            Nothing -> z
            Just key -> byRow (const (Just key))
        | first@(Codes width digits) : rest <- columns
        , all (sameObject first) rest =
            let (rows, sampleAt) = sampleOffsets width digits n
                keys = V.generate (U.length rows) (keyOf . basis . (rows U.!))
                slot i = sampleAt U.! digit digits i
                lookupBoxed i = let k = slot i
                                    j = rows U.! k
                                in if i == j || all (samePayload i j) axes
                                   then keys V.! k else keyOf (basis i)
            in case digits of
                NarrowCodes{} | V.all isNothing keys -> z
                              | otherwise -> byRow ((keys V.!) . slot)
                _ -> byRow lookupBoxed
        | otherwise = byRow (keyOf . basis)
      where
        columns = axisDigits axes
        byRow lookupKey = rangeFold (\acc i -> case lookupKey i of
            Nothing -> acc
            Just key -> emit acc key (finish (add emptyAccum i))) z n
    samePayload i j (Axis _ (Varying at _ _ _)) = sameElement (at i) (at j)
    samePayload _ _ _ = True
    opaque Whole{} = True
    opaque Axis{} = False

-- | Opaque bases can expose ragged, heterogeneous coordinates. Exact queries
-- follow whole-base equality. Wildcard queries use the same concrete-coordinate
-- test as the map index, including the requirement that the coordinate exists.
-- As in the map index, the instance here can differ from the caller's. The
-- directories serve a query only if both divide it into the same coordinates.
wholeAxis :: HasElementKeys bp => Column bp -> Axis bp
wholeAxis col@(Fixed _) = Whole col (\_ _ -> Nothing)
wholeAxis col@(Varying at _ rows _) = Whole col candidates
  where
    candidates keys q
        | not (haveWildcard q) = Just (lookupRows q rows)
        | (p,key) : rest <- concreteKeys keys, toElementKeys q == keys = Just $ Several
            [lookupRows entry rows | entry <- H.lookupDefault [] key (directories !! p),
                all (present (toElementKeys entry)) rest, matchesQuery q entry]
        | otherwise = Nothing
    -- A ragged base can omit components. Index only the keys it supplies.
    directories = [H.foldlWithKey' (insert p) H.empty distinct | p <- [0..]]
    -- The row vector belongs to this column, including when positions share it.
    size = case rows of
        Small _ _ (Buckets _ ids) -> U.length ids
        Medium _ _ (Buckets _ ids) -> U.length ids
        Large groups -> H.foldl' (\n ids -> n + U.length ids) 0 groups
    distinct = rangeFold (\m i -> H.insertWith (+) (at i) (1 :: Int) m) H.empty size
    insert p groups entry _ = case drop p (toElementKeys entry) of
        [] -> groups
        key : _ -> H.insertWith (++) key [entry] groups
    present fields (p,key) = case drop p fields of
        actual : _ -> key == actual
        [] -> False

concreteKeys :: [ElementKey] -> [(Int,ElementKey)]
concreteKeys keys = [(i,k) | (i,k@(ElementKey x)) <- zip [0..] keys, not (haveWildcard x)]

axisDigits :: [Axis bp] -> [Codes]
axisDigits = foldr collect []
  where
    collect (Axis _ (Varying _ codes _ _)) rest = codes : rest
    collect (Whole (Varying _ codes _ _) _) rest = codes : rest
    collect _ rest = rest

-- A folded constant has the same local label as a one-value boxed column.
groupDigits :: [Axis bp] -> [Digits]
groupDigits = map labels
  where
    labels (Axis _ (Varying _ (Codes _ ds) _ _)) = ds
    labels (Whole (Varying _ (Codes _ ds) _ _) _) = ds
    labels _ = ConstantCode

-- | Reject patterns conflicting with a constant before demanding a row index.
compatible :: [Axis bp] -> bp -> Bool
compatible axes q = all agrees axes
  where
    agrees (Axis field (Fixed x)) = matchesQuery (field q) x
    agrees (Whole (Fixed x) _) = matchesQuery q x
    agrees _ = True

-- | Count-sort local row numbers one coordinate at a time. Equal label tuples
-- become adjacent. No product of dictionary sizes is allocated or encoded.
groupOrder :: Int -> [Codes] -> U.Vector Int
groupOrder n digits = runST $ do
    left <- UM.new n
    right <- UM.new n
    let sortByCode src dst [] = U.unsafeFreeze src
        sortByCode src dst (Codes width code : more) = do
            ends <- UM.replicate width (0 :: Int)
            let count i | i == n = pure ()
                        | otherwise = UM.modify ends (+1) (digit code i) >> count (i + 1)
                offsets i !end | i == width = pure ()
                               | otherwise = do
                                   k <- UM.read ends i
                                   UM.write ends i end
                                   offsets (i + 1) (end + k)
                copy i | i == n = pure ()
                       | otherwise = do
                           row <- UM.read src i
                           let k = digit code row
                           at <- UM.read ends k
                           UM.write dst at row
                           UM.write ends k (at + 1)
                           copy (i + 1)
            count 0
            offsets 0 0
            copy 0
            sortByCode dst src more
    let initialize !i | i == n = pure ()
                      | otherwise = UM.write left i i >> initialize (i+1)
    initialize 0
    sortByCode left right digits

-- | Group a position by its dictionary labels. For sparse shared dictionaries
-- the tuple-key fallback bounds scratch space by the number of local rows.
{-# INLINE foldPreparedGroups #-}
foldPreparedGroups :: Element bp => GroupMode -> Maybe [bp] -> (Hat -> bp -> Maybe k) -> (s -> v -> s) -> s
                   -> (a -> Hat -> k -> s -> a) -> a -> Batch v bp -> a
foldPreparedGroups mode patterns prepare add zero emit start batch = runST $
    foldPreparedGroupsST mode patterns prepare add zero (\z h k s -> pure $! emit z h k s) start batch

-- | Closing can skip a position with no eligible bases.
data GroupMode = LocalGroups | ClosingGroups deriving Eq

-- The product is bounded by the number of rows, including while multiplying.
-- Mixed-radix offsets identify actual tuples even when dictionaries overlap.
denseProduct :: Int -> [Codes] -> Maybe (Int, Int -> Int)
denseProduct n cs@(Codes w x : Codes u y : more)
    | w > 0, u > 0, w <= n `quot` u = extend (w*u) more
  where
    extend width [] = Just (width, case more of
        [] -> \i -> digit x i * u + digit y i
        _  -> \i -> foldl' (\j (Codes size ds) -> j * size + digit ds i) 0 cs)
    extend width (Codes size _:rest)
        | size > 0, width <= n `quot` size = extend (width * size) rest
        | otherwise = Nothing
denseProduct _ _ = Nothing

independentCodes :: [Codes] -> [Codes]
independentCodes = foldr keep []
  where
    keep code rest | any (sameObject code) rest = rest
                   | otherwise = code : rest

-- | Select a safe mixed-radix index for sparse, independently coded pairs.
-- Narrow dictionaries certify the payload as well as equality of the key.
{-# INLINE sparsePairIndex #-}
sparsePairIndex :: Int -> [Codes] -> Maybe (Int -> Int)
sparsePairIndex n [Codes w x@NarrowCodes{}, Codes u y@NarrowCodes{}]
    | n >= 16, n <= (maxBound - 1) `quot` 2
    , w > 0, u > 0, w <= maxBound `quot` u, w > n `quot` u
    , not (orderedDistinct n x y || orderedDistinct n y x) =
        Just (\i -> digit x i * u + digit y i)
sparsePairIndex _ _ = Nothing

-- A monotone outer code separates its runs. A bitset rules out most
-- duplicates within a run, and a bounded exact check resolves collisions.
-- An unsuccessful proof always leaves the decision to the full sparse index.
{-# INLINE orderedDistinct #-}
orderedDistinct :: Int -> Digits -> Digits -> Bool
orderedDistinct n outer inner = go 0 1 (digit outer 0) (setBit 0 (bucket (digit inner 0)))
  where
    bucket code = code `rem` 64
    go !start !i !previous !(seen :: Word64)
        | i == n = True
        | code < previous = False
        | code > previous = go i (i+1) code (setBit 0 b)
        | testBit seen b && (i - start > 64 || matches start i value) = False
        | otherwise = go start (i+1) previous (setBit seen b)
      where
        code = digit outer i
        value = digit inner i
        b = bucket value
    matches !j !end !value = j < end && (digit inner j == value || matches (j+1) end value)

-- | Row count, distinct dictionary widths and compound-array selection.
residualPositionShapes :: Batch v bp -> [(Int, [Int], Bool)]
residualPositionShapes (Batch _ _ tables) =
    [ (n, [w | Codes w _ <- cs], maybe False (const True) (denseProduct n cs))
    | Shaped _ n positions <- V.toList tables, Position _ _ (Columns axes _) _ <- V.toList positions
    , let cs = independentCodes (axisDigits axes) ]

-- | Upper bound on distinct tuples in the largest shaped position.
largestPosition :: Batch v bp -> Int
largestPosition (Batch _ _ tables) = V.foldl' table 0 tables
  where
    table z (Shaped _ n ps) = V.foldl' (position n) z ps
    table z _ = z
    position n z (Position _ _ (Columns axes _) _) = max z $ case independentCodes (axisDigits axes) of
        [] -> 1
        [Codes w _] -> min n w
        cs -> maybe n fst (denseProduct n cs)

-- | Consume completed groups in order, sharing the caller's mutable state.
{-# INLINE foldPreparedGroupsST #-}
foldPreparedGroupsST :: Element bp => GroupMode -> Maybe [bp] -> (Hat -> bp -> Maybe k) -> (s -> v -> s) -> s
                     -> (a -> Hat -> k -> s -> ST t a) -> a -> Batch v bp -> ST t a
foldPreparedGroupsST mode patterns prepare add zero emit start (Batch _ _ tables) = V.foldM' table start tables
  where
    table a Unused = pure a
    table a (Shaped _ n positions) = V.foldM' (position n) a positions
    table a (Generic _ _ hatBit hats base (Columns axes _) at) = each a Hat >>= \z -> each z Not
      where
        each acc side = groups acc side (U.length hats) base axes at
            (hasSide hats hatBit side)
    position n a (Position side base (Columns axes _) at) =
        groups a side n base axes at (const True)
    groups a side n base axes at keep
        | Just [] <- viable = pure a
        | mode == ClosingGroups, first : rest <- columns
        , any (not . sameObject first) rest, all dictionaryCodes columns, excluded 0 = pure a
        | otherwise = case digits of
            [] -> fixed 0
              where
                fixed i | i == n = pure a
                        | not (keep i) = fixed (i+1)
                        | otherwise = case target i of
                            Nothing -> pure a
                            Just k -> emit a side k (rangeFold amount zero n)
            [Codes width code] | dense width -> do
                firstRows <- UM.replicate width (-1 :: Int)
                keys <- MV.new width
                sums <- MV.new width
                let gather i
                        | i == n = pure ()
                        | otherwise = do
                            when (keep i) $ do
                                let k = digit code i
                                first <- UM.read firstRows k
                                case first of
                                    -1 -> case target i of
                                        Nothing -> UM.write firstRows k (-2)
                                        Just key -> do
                                            UM.write firstRows k i
                                            MV.write keys k key
                                            MV.write sums k (add zero (at i))
                                    -2 -> pure ()
                                    _ -> MV.modify sums (\old -> add old (at i)) k
                            gather (i + 1)
                    flush k !z
                        | k == width = pure z
                        | otherwise = do
                            first <- UM.read firstRows k
                            if first < 0 then flush (k + 1) z else do
                                key <- MV.read keys k
                                total <- MV.read sums k
                                emit z side key total >>= flush (k+1)
                gather 0
                flush 0 a
            [Codes w x, Codes u y] | dense w && dense u ->
                runs (\i j -> digit x i == digit x j && digit y i == digit y j) (groupOrder n digits)
            _ | all (\(Codes width _) -> dense width) digits ->
                    runs (\i j -> all (\(Codes _ code) -> digit code i == digit code j) digits) (groupOrder n digits)
              | otherwise -> H.foldr (\(first,s) rest z -> finish z first s >>= rest) pure buckets a
              where
                buckets = rangeFold (\m i -> if keep i then H.alter (update i) [digit code i | code <- groupDigits axes] m else m) H.empty n
      where
        -- Narrow codes identify the complete stored payload, even for an
        -- element whose equality ignores a label. Boxed columns may retain
        -- distinct payloads under a single code, so keep their usual groups.
        columns = axisDigits axes
        dictionaryCodes (Codes _ NarrowCodes{}) = True
        dictionaryCodes _ = False
        excluded i
            | i == n = True
            | keep i, Just _ <- prepare side (base i) = False
            | otherwise = excluded (i+1)
        viable = Prelude.filter (compatible axes) <$> patterns
        digits
            | all (\(Codes width _) -> dense width) columns = foldr distinct [] columns
            | otherwise = columns
          where
            -- Keep the last occurrence to preserve the radix ordering. A
            -- column shared by two fields supplies the same label each time.
            distinct codes rest
                | any (sameObject codes) rest = rest
                | otherwise = codes : rest
        target i = let !key = base i in
            if maybe True (any (\q -> matchesQuery q key)) viable then prepare side key else Nothing
        amount z i | keep i = add z (at i)
                   | otherwise = z
        dense width = toInteger width <= max 1024 (4 * toInteger n)
        runs equal order = nextGroup 0 a
          where
            nextGroup !j !z
                | j == n = pure z
                | otherwise =
                    let !first = order U.! j
                        skip !i | i == n || not (equal first (order U.! i)) = nextGroup i z
                                | otherwise = skip (i+1)
                        gather key !i !total
                            | i == n = emit z side key total >>= nextGroup i
                            | otherwise =
                                let !row = order U.! i in
                                if equal first row
                                    then gather key (i+1) (amount total row)
                                    else emit z side key total >>= nextGroup i
                    in if not (keep first) then nextGroup (j+1) z
                       else case target first of
                           Nothing -> skip (j+1)
                           Just key -> gather key (j+1) (add zero (at first))
        update i Nothing = let !s = add zero (at i) in Just (i, s)
        update i (Just (first,s)) = let !next = add s (at i) in Just (first,next)
        finish z first s = maybe (pure z) (\key -> emit z side key s) (target first)

-- | Fold one batch into the residual table. Indexed positions reconstruct a
-- key once per occupied bucket. Sparse pairs with repeated codes use an
-- unboxed index. Other sparse tuples go straight to the caller.
{-# INLINE foldBarBatch #-}
foldBarBatch :: HatVal v => (v -> Accum v -> Accum v) -> Accum v -> (Hat -> bp -> Accum v -> ST t ())
             -> (Hat -> bp -> v -> ST t ()) -> Batch v bp -> ST t ()
foldBarBatch add zero group single = mapM_ snd . barSteps add zero group single

-- The row readers belong to a shaped position with sparse varying fields.
data BarStream bp = BarStream !Hat !Int !(ReadAt bp) !(ReadAt Double)

-- | Keep each position's exact reduction together with its optional row readers.
{-# INLINE barSteps #-}
barSteps :: HatVal v => (v -> Accum v -> Accum v) -> Accum v
         -> (Hat -> bp -> Accum v -> ST t ()) -> (Hat -> bp -> v -> ST t ())
         -> Batch v bp -> [(Maybe (BarStream bp), ST t ())]
barSteps add zero group single (Batch _ _ tables) = concatMap table (V.toList tables)
  where
    table Unused = []
    table (Shaped _ n ps) = map (position n) (V.toList ps)
    table (Generic _ _ hatBit hats basis (Columns axes _) at) =
        [(Nothing, side Hat >> side Not)]
      where
        side h = collect h (U.length hats) basis axes at (hasSide hats hatBit h)
    position n (Position h basis (Columns axes _) at) =
        (candidate, collect h n basis axes at (const True))
      where
        candidate = case valueStorage of
            AsDouble to _
                | n >= 16
                , cs@(_ : _ : _) <- independentCodes (axisDigits axes)
                , Nothing <- denseProduct n cs -> Just (BarStream h n basis (to . at))
            _ -> Nothing
    collect side n basis axes at keep = case filter nonconstant (axisDigits axes) of
        [] -> fixed 0
        [Codes width ds] | toInteger width <= max 1024 (4 * toInteger n) ->
            indexed width (pure . digit ds)
        cs -> case denseProduct n cs of
            Just (width, index) -> indexed width (pure . index)
            Nothing -> case sparsePairIndex n cs of
                Just index -> sparse index
                Nothing -> stream 0
      where
        -- A radix of one is constant. Sparse-pair indexing counts only varying fields.
        nonconstant (Codes width _) = width /= 1
        fixed i
            | i == n = pure ()
            | keep i = group side (basis i) (rangeFold step zero n)
            | otherwise = fixed (i+1)
        step s i | keep i = add (at i) s
                 | otherwise = s
        stream i
            | i == n = pure ()
            | otherwise = do
                when (keep i) (single side (basis i) (at i))
                stream (i+1)
        {-# INLINE sparse #-}
        sparse index = do
            slots <- UM.replicate 32 (-1 :: Int)
            codes <- UM.new 16
            let {-# INLINE probe #-}
                probe table keys !code vacancy present = seek (hash code `mod` capacity)
                  where
                    capacity = UM.length table
                    seek !slot = do
                        j <- UM.read table slot
                        if j < 0 then vacancy slot else do
                            stored <- UM.read keys j
                            if stored == code then present j
                                else seek (if slot+1 == capacity then 0 else slot+1)
                gather table keys !i !used !repeated
                    | i == n =
                        if repeated then indexed used (readSlot table keys) else stream 0
                    | keep i =
                        let !code = index i
                        in probe table keys code (register table keys i used repeated code)
                            (\_ -> gather table keys (i+1) used True)
                    | otherwise = gather table keys (i+1) used repeated
                readSlot table keys i = probe table keys (index i)
                    (\_ -> error "sparse pair index lost an inserted code") pure
                register table keys !i !used !repeated !code !slot = do
                    UM.write table slot used
                    UM.write keys used code
                    let !next = used + 1
                        !capacity = UM.length table
                    if next < capacity `quot` 2 || next == n
                        then gather table keys (i+1) next repeated
                        else do
                            let !size = 2 * min capacity n + 1
                            bigger <- UM.replicate size (-1 :: Int)
                            moreKeys <- UM.new (size `quot` 2)
                            UM.copy (UM.take next moreKeys) (UM.take next keys)
                            let reinsert !j
                                    | j == next = pure ()
                                    | otherwise = do
                                        stored <- UM.read moreKeys j
                                        probe bigger moreKeys stored
                                            (\s -> UM.write bigger s j)
                                            (\_ -> error "sparse pair index stored a duplicate code")
                                        reinsert (j+1)
                            reinsert 0
                            gather bigger moreKeys (i+1) next repeated
            gather slots codes 0 0 False
        {-# INLINE indexed #-}
        indexed width index = case valueStorage of
            Boxed -> do
                amounts <- MV.new width
                buckets width index (\k v -> MV.write amounts k (add v zero))
                    (\k v -> MV.modify amounts (add v) k) (MV.read amounts)
            AsDouble to from -> do
                highs <- UM.new width
                lows <- UM.new width
                spills <- MV.replicate width Nothing
                -- The two unboxed components sum exactly. On overflow or a
                -- third component, replay the intact pair and the new value
                -- through the ordinary accumulator, then keep that slot there.
                let state hi lo = let s = add (from hi) zero
                                  in if lo == 0 then s else add (from lo) s
                    first k v = do
                        UM.write highs k (to v)
                        UM.write lows k (0 :: Double)
                    more k v = do
                        saved <- MV.read spills k
                        case saved of
                            Just s -> MV.write spills k $! Just $! add v s
                            Nothing -> do
                                hi <- UM.read highs k
                                lo <- UM.read lows k
                                let spill = MV.write spills k $! Just $! add v (state hi lo)
                                case twoSum hi (to v) of
                                    (# h, e #)
                                        | isInfinite h || isNaN h -> spill
                                        | otherwise -> case twoSum lo e of
                                            (# l, r #)
                                                | r == 0 && not (isInfinite l) ->
                                                    UM.write highs k h >> UM.write lows k l
                                                | otherwise -> spill
                    final k = do
                        saved <- MV.read spills k
                        case saved of
                            Just s -> pure s
                            Nothing -> state <$> UM.read highs k <*> UM.read lows k
                buckets width index first more final
        {-# INLINE buckets #-}
        buckets width index first more final = do
            rows <- UM.replicate width (-1 :: Int)
            let gather i
                    | i == n = pure ()
                    | otherwise = do
                        when (keep i) $ do
                            slot <- index i
                            original <- UM.read rows slot
                            if original < 0 then UM.write rows slot i >> first slot (at i)
                                            else more slot (at i)
                        gather (i+1)
                flush slot
                    | slot == width = pure ()
                    | otherwise = do
                        original <- UM.read rows slot
                        when (original >= 0) $ final slot >>= group side (basis original)
                        flush (slot+1)
            gather 0
            flush 0

-- | Select at most one pair, in linear time in the number of positions.
-- Omitting it is valid only if every row has the same finite amount on
-- opposite sides of an equal base, and that base occurs in no retained step.
{-# INLINE withoutOppositeStreams #-}
withoutOppositeStreams :: Eq bp => [(Maybe (BarStream bp), ST s ())]
                       -> r -> (ST s () -> ((bp -> ST s Bool) -> ST s Bool) -> r) -> r
withoutOppositeStreams steps ordinary selected = maybe ordinary match (foldl' largest Nothing candidates)
  where
    candidates = [(i, stream) | (i, (Just stream, _)) <- zip [0 :: Int ..] steps]
    largest old@(Just (_, BarStream _ m _ _)) (_, BarStream _ n _ _) | m >= n = old
    largest _ new = Just new
    match (left, BarStream side n base amount) = maybe ordinary run (find matches candidates)
      where
        matches (_, BarStream h m key at) =
            side /= h && n == m && all (same key at) [0, n `quot` 2, n - 1]
        same key at i = base i == key i && amount i == at i
        run (right, BarStream _ _ other values) = selected (remaining 0 steps) verify
          where
            remaining !_ [] = pure ()
            remaining !i ((_,action):rest)
                | i == left || i == right = remaining (i+1) rest
                | otherwise = action >> remaining (i+1) rest
            {-# INLINE verify #-}
            verify absent = go 0
              where
                go i | i == n = pure True
                     | otherwise =
                        let k = base i
                            x = amount i
                        in if k /= other i || x /= values i || isInfinite x then pure False
                           else do
                               missing <- absent k
                               if missing then go (i + 1) else pure False

-- | Fold both sides of one complete key with the batch's existing row index.
-- Each candidate still has to match the whole key when other columns vary.
{-# INLINE foldExact #-}
foldExact :: Element bp => bp -> (a -> Hat -> v -> a) -> a -> Batch v bp -> a
foldExact key step start (Batch _ _ tables) = V.foldl' table start tables
  where
    table z Unused = z
    table z (Shaped _ n positions) = V.foldl' (position n) z positions
    table z (Generic _ _ hatBit hats _ axes amount) =
        select (U.length hats) axes row z
      where
        row acc i = step acc (if hats U.! i == hatBit then Hat else Not) (amount i)
    position n z (Position side _ axes amount) =
        select n axes (\acc i -> step acc side (amount i)) z

    select n (Columns _ (fixed, varyingFields)) row z
        | not (all agrees fixed) = z
        | [Whole (Varying _ _ index _) _] <- varyingFields = foldCandidates row z (lookupRows key index)
        | otherwise = foldIntersection True key fixed varyingFields n row z
    agrees (Axis field (Fixed actual)) = field key == actual
    agrees (Whole (Fixed actual) _) = key == actual
    agrees _ = True

-- | Intersect concrete component predicates at common row offsets. Start with
-- the smallest bucket-size class and read the other columns at those
-- offsets. Only the starting column needs its reverse index. Hash collisions
-- affect the choice of column, but every predicate uses element equality.
{-# INLINE foldIntersection #-}
foldIntersection :: Bool -> bp -> [Axis bp] -> [Axis bp] -> Int -> (z -> Int -> z) -> z -> z
foldIntersection exact key fixed [Axis field (Varying at _ index _)] n step start
    | exact || not (haveWildcard x) = foldCandidates step start (lookupRows x index)
    | isWildcard x = scanMatching exact key fixed step start n
    | otherwise = scanMatching exact key fixed (\z i -> if matchesQuery x (at i) then step z i else z) start n
  where x = field key
foldIntersection exact key fixed axes n step start = select axes Nothing step
  where
    select [] Nothing apply = scanMatching exact key fixed apply start n
    select [] (Just (_, rows, _)) apply = foldCandidates apply start rows
    select (Axis field (Varying at _ index bins) : rest) best apply
        | exact || not (haveWildcard x) = case best of
            Nothing -> select rest (Just candidate) apply
            Just (bound, _, oldTest)
                | size < bound -> select rest (Just candidate) (require oldTest apply)
                | otherwise -> select rest best (require test apply)
        | isWildcard x = select rest best apply
        | otherwise = select rest best (require (matchesQuery x . at) apply)
      where
        x = field key
        size = bins U.! countBucket x
        test i = at i == x
        candidate = (size, lookupRows x index, test)
    select (_ : rest) best apply = select rest best apply
    require matches apply z i | matches i = apply z i
                              | otherwise = z

-- When no variable column supplies candidates, a concrete fixed field
-- stands for a reverse-index bucket covering every row. The caller tests an
-- opaque base.
scanMatching :: Bool -> bp -> [Axis bp] -> (z -> Int -> z) -> z -> Int -> z
scanMatching exact key fixed f start n
    | exact || any concrete fixed = down (n-1) start
    | otherwise = rangeFold f start n
  where
    concrete (Axis field _) = not (haveWildcard (field key))
    concrete (Whole _ _) = False
    down i !z | i < 0 = z
              | otherwise = down (i-1) (f z i)

-- | Select matching rows and union the offsets of overlapping patterns.
{-# INLINABLE foldSelected #-}
foldSelected :: forall bp a v s. HasElementKeys bp => [(Hat,bp)] -> (s -> v -> s) -> s
             -> (a -> Hat -> bp -> s -> a) -> a -> Batch v bp -> a
foldSelected queries add zero step start (Batch _ _ tables) = V.foldl' table start tables
  where
    table a Unused = a
    table a (Shaped _ n positions) = V.foldl' (position n) a positions
    table a (Generic _ _ hatBit hats base axes at) = foldl' each a [Hat, Not]
      where
        each acc side = select acc n side base axes at
            (hasSide hats hatBit side)
        n = U.length hats
    position n a (Position side base axes at) = select a n side base axes at (const True)
    select a n side base (Columns axes (fixed, varyingFields)) at keep = case patterns of
        [] -> a
        [q] | not (compatible fixed q) -> a
            | all (determined q) varyingFields -> maybe a emitOne (visit q accumulate Nothing)
            | otherwise -> finish (visit q group H.empty)
        qs -> finish (IS.foldl' group H.empty (foldl' collect IS.empty (filter (compatible fixed) qs)))
      where
        patterns = [q | (h,q) <- queries, h == HatNot || h == side]
        determined _ (Axis _ (Fixed _)) = True
        determined q (Axis field (Varying _ _ _ _)) = not (haveWildcard (field q))
        determined q (Whole _ _) = not (haveWildcard q)
        visit :: bp -> (z -> Int -> z) -> z -> z
        visit q f z | [Whole _ candidates] <- axes = case candidates (toElementKeys q) q of
            Just rows -> foldCandidates apply z rows
            Nothing ->
                let keys = concreteKeys (toElementKeys q)
                    check entry | haveWildcard q = matchesQuery q entry && all (present (toElementKeys entry)) keys
                                | otherwise = q == entry
                    exact = not (haveWildcard q) || not (null keys)
                    step' state i = if check (base i) then apply state i else state
                in scanMatching exact q fixed step' z n
          where
            apply state i | keep i = f state i
                          | otherwise = state
            present fields (p,key) = case drop p fields of
                x : _ -> key == x
                [] -> False
        visit q f z = foldIntersection False q fixed varyingFields n apply z
          where
            apply state i | keep i = f state i
                          | otherwise = state
        accumulate Nothing i = let !s = add zero (at i) in Just (i,s)
        accumulate (Just (first,s)) i = let !s' = add s (at i) in Just (first,s')
        group m i = H.alter (\old -> accumulate old i)
            [digit code i | code <- groupDigits axes] m
        emit z (first,s) = step z side (base first) s
        emitOne = emit a
        finish = H.foldl' emit a
        collect found q = visit q (flip IS.insert) found

-- | Read complete rows, retaining the order and grouping of their short sums.
{-# INLINABLE foldRows #-}
foldRows :: (a -> Maybe Association -> Int -> (Int -> (Hat, bp, v)) -> a)
         -> a -> Batch v bp -> a
foldRows visit = foldScheduled row
  where
    row acc Unused _ = acc
    row acc (Generic origins offsets hatBit hats bases _ values) i =
        visit acc (origins V.! i) (offsets U.! (i + 1) - begin) term
      where
        !begin = offsets U.! i
        term k = let j = begin + k
                 in (if hats U.! j == hatBit then Hat else Not, bases j, values j)
    row acc (Shaped origin _ terms) i = visit acc origin (V.length terms) term
      where
        term k = case terms V.! k of
            Position side bp _ value -> (side, bp i, value i)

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
type Freeze s a = ST s (Column a)

-- | Grouping uses integer labels local to one column. The boxed, high-cardinality
-- representation derives these only if a consumer needs groups.
data Digits = ConstantCode | NarrowCodes !(U.Vector Word32) | WideCodes !(U.Vector Int)
data Codes = Codes !Int !Digits

{-# INLINE digit #-}
digit :: Digits -> Int -> Int
digit ConstantCode _ = 0
digit (NarrowCodes xs) i = fromIntegral (xs U.! i)
digit (WideCodes xs) i = xs U.! i

-- | A varying reader shares lazy grouping, lookup and selectivity data across positions.
data Column a = Fixed !a | Varying !(ReadAt a) Codes (ReverseIndex a) (U.Vector Word8)

-- | One directory covers the whole column. Its offsets include the exclusive
-- end of the last bucket, so the column length determines the integer width.
data ReverseIndex a
    = Small !Int !(ReadAt a) !(Buckets Word16)
    | Medium !Int !(ReadAt a) !(Buckets Word32)
    | Large !(H.HashMap a (U.Vector Int))

data Buckets w = Buckets {-# NOUNPACK #-} !(BucketStarts w) !(U.Vector w)

-- | Identify directory storage separately from row storage in the heap census.
data BucketStarts w = BucketStarts !(U.Vector w)
                    | BucketStartsRanked !(U.Vector Word64) !(U.Vector w) !(U.Vector w)

data Candidates = Rows16 !(U.Vector Word16) !(Int -> Bool)
                | Rows32 !(U.Vector Word32) !(Int -> Bool)
                | Wide !(U.Vector Int)
                | Several [Candidates]

-- | Select a directory bucket from the high bits of the SplitMix64 finalizer.
-- The shift is 64 for a one-bucket directory.
{-# INLINE hashBucket #-}
hashBucket :: Int -> Int -> Int
hashBucket shift h = fromIntegral ((z2 `xor` (z2 `shiftR` 31)) `shiftR` shift)
  where
    z0 = fromIntegral h :: Word64
    z1 = (z0 `xor` (z0 `shiftR` 30)) * 0xbf58476d1ce4e5b9
    z2 = (z1 `xor` (z1 `shiftR` 27)) * 0x94d049bb133111eb

-- | Offsets delimit a contiguous slice of descending physical row numbers.
{-# INLINE bucketSlice #-}
bucketSlice :: (U.Unbox w, Integral w) => Int -> Buckets w -> U.Vector w
bucketSlice k (Buckets directory rows) = case directory of
    BucketStarts starts -> slice starts k
    BucketStartsRanked masks ranks starts
        | mask .&. flag == 0 -> U.empty
        | otherwise -> slice starts (fromIntegral (ranks U.! block) + popCount (mask .&. (flag - 1)))
      where
        block = k `quot` 64
        flag = bit (k `rem` 64)
        mask = masks U.! block
  where
    slice starts i = U.slice begin (end - begin) rows
      where
        begin = fromIntegral (starts U.! i)
        end = fromIntegral (starts U.! (i + 1))

-- | Select one bucket and compare its rows to the requested value.
lookupRows :: Element a => a -> ReverseIndex a -> Candidates
lookupRows x (Small bits at buckets) =
    Rows16 (bucketSlice (hashBucket bits (hash x)) buckets) (\i -> x == at i)
lookupRows x (Medium bits at buckets) =
    Rows32 (bucketSlice (hashBucket bits (hash x)) buckets) (\i -> x == at i)
lookupRows x (Large groups) = Wide (H.lookupDefault U.empty x groups)

-- | Visit matching physical rows in descending order within each bucket.
{-# INLINE foldCandidates #-}
foldCandidates :: (z -> Int -> z) -> z -> Candidates -> z
foldCandidates f z (Rows16 rows matches) = foldBucket f z rows matches
foldCandidates f z (Rows32 rows matches) = foldBucket f z rows matches
foldCandidates f z (Wide xs) = U.foldl' f z xs
foldCandidates f z (Several buckets) = foldl' (foldCandidates f) z buckets

{-# INLINE foldBucket #-}
foldBucket :: (U.Unbox w, Integral w) => (z -> Int -> z) -> z -> U.Vector w -> (Int -> Bool) -> z
foldBucket f z rows matches = U.foldl' step z rows
  where
    step acc offset | matches i = f acc i
                    | otherwise = acc
      where i = fromIntegral offset

data Axis bp where
    Axis :: Element a => !(bp -> a) -> !(Column a) -> Axis bp
    -- | The caller gives the coordinates of a query.
    Whole :: Element bp => !(Column bp) -> ([ElementKey] -> bp -> Maybe Candidates) -> Axis bp
-- The physical order also identifies copied fields during relabeling. Share
-- the split used by queries across all lookups on this position.
data Columns bp = Columns ![Axis bp] ([Axis bp], [Axis bp])

columnsOf :: [Axis bp] -> Columns bp
columnsOf axes = Columns axes (partition fixed axes)
  where
    fixed (Axis _ Fixed{}) = True
    fixed (Whole Fixed{} _) = True
    fixed _ = False

data Position v bp = Position !Hat !(ReadAt bp) !(Columns bp) !(ReadAt v)

readColumn :: Column a -> ReadAt a
readColumn (Fixed x) = const x
readColumn (Varying at _ _ _) = at

-- | The reverse index is shared by all positions reusing a column. It is
-- independent of the label reader and neither is forced by a construction fold.
varying :: Element a => Int -> ReadAt a -> Codes -> Column a
varying n at codes = Varying at codes index bins
  where
    -- Keep similarly selective columns tied across nearby query values.
    -- Otherwise small differences can force both reverse indexes in a sweep.
    sizeClass k = fromIntegral (finiteBitSize k - countLeadingZeros k) :: Word8
    bins = U.map sizeClass $ U.create $ do
        counts <- UM.replicate countBuckets (0 :: Int)
        let fill i | i == n = pure counts
                   | otherwise = do
                        UM.modify counts (+ 1) (countBucket (at i))
                        fill (i + 1)
        fill 0
    index = reverseIndex n at

-- A bounded frequency table is demanded only when two row indexes compete.
countBuckets :: Int
countBuckets = 64

countBucket :: Element a => a -> Int
countBucket x = hash x `mod` countBuckets

-- | Build the reverse index on the first demand for this column.
reverseIndex :: Element a => Int -> ReadAt a -> ReverseIndex a
reverseIndex n at
    | toInteger n > toInteger (maxBound :: Word32) =
        Large (H.map U.fromList (rangeFold insert H.empty n))
    | n <= fromIntegral (maxBound :: Word16) = Small bits at (buildBuckets n width bucket)
    | otherwise = Medium bits at (buildBuckets n width bucket)
  where
    insert groups i = H.insertWith (++) (at i) [i] groups
    logWidth = finiteBitSize n - 1 - countLeadingZeros (max 1 n)
    width = 1 `shiftL` logWidth
    bits = 64 - logWidth
    bucket i = hashBucket bits (hash (at i))

-- | Report the offset width in bits for a ranked directory and supply a
-- lookup on that same index. A dense or wide directory reports Nothing.
reverseIndexDetails :: Element a => Int -> ReadAt a -> (Maybe Int, a -> [Int])
reverseIndexDetails n at =
    (ranked, \key -> reverse (foldCandidates (flip (:)) [] (lookupRows key index)))
  where
    index = reverseIndex n at
    ranked = case index of
        Small _ _ (Buckets BucketStartsRanked{} _) -> Just 16
        Medium _ _ (Buckets BucketStartsRanked{} _) -> Just 32
        _ -> Nothing

-- | Count each bucket, then turn its exclusive end into its start by placing
-- rows from the end backwards. Ascending input yields descending lookup order.
-- Invariant: n fits in w, and every bucket number is in [0, width).
{-# INLINE buildBuckets #-}
buildBuckets :: (U.Unbox w, Integral w) => Int -> Int -> (Int -> Int) -> Buckets w
buildBuckets n width bucket = runST $ do
    starts <- UM.replicate (width + 1) 0
    rows <- UM.new n
    let count i | i == n = pure ()
                | otherwise = UM.modify starts (+ 1) (bucket i) >> count (i + 1)
        prefix k !pos !used
            | k == width = UM.write starts k pos >> pure used
            | otherwise = do
                len <- UM.read starts k
                let !end = pos + len
                UM.write starts k end
                prefix (k + 1) end (if len == 0 then used else used + 1)
        scatter i | i == n = pure ()
                  | otherwise = do
                      let k = bucket i
                      end <- UM.read starts k
                      let !pos = end - 1
                      UM.write starts k pos
                      UM.write rows (fromIntegral pos) (fromIntegral i)
                      scatter (i + 1)
    count 0
    occupied <- prefix 0 0 0
    scatter 0
    offsets <- U.unsafeFreeze starts
    order <- U.unsafeFreeze rows
    directory <- if occupied <= width `quot` 64
        then compactStarts occupied offsets
        else pure (BucketStarts offsets)
    pure (Buckets directory order)

-- | For mostly empty directories, store one occupancy mask and one prefix
-- count per 64 buckets. The rank of a set bit selects its packed start.
compactStarts :: (U.Unbox w, Integral w) => Int -> U.Vector w -> ST s (BucketStarts w)
compactStarts occupied offsets = do
    masks <- UM.replicate blocks 0
    ranks <- UM.new blocks
    starts <- UM.new (occupied + 1)
    let copy k !rank
            | k == width = UM.write starts rank (offsets U.! width)
            | otherwise = do
                let (block, position) = k `quotRem` 64
                    start = offsets U.! k
                when (position == 0) (UM.write ranks block (fromIntegral rank))
                if start == offsets U.! (k + 1)
                    then copy (k + 1) rank
                    else do
                        UM.modify masks (\mask -> setBit mask position) block
                        UM.write starts rank start
                        copy (k + 1) (rank + 1)
    copy 0 0
    BucketStartsRanked <$> U.unsafeFreeze masks <*> U.unsafeFreeze ranks <*> U.unsafeFreeze starts
  where
    width = U.length offsets - 1
    blocks = (width + 63) `quot` 64

boxedColumn :: Element a => V.Vector a -> Column a
boxedColumn xs = varying n (xs V.!) codes
  where
    n = V.length xs
    codes = runST $ do
        seen <- newSTRef (H.empty, 0 :: Int)
        labels <- U.generateM n $ \i -> do
            (index, next) <- readSTRef seen
            let x = xs V.! i
            case H.lookup x index of
                Just code -> pure code
                Nothing -> do
                    let !index' = H.insert x next index
                        !next' = next + 1
                    writeSTRef seen (index', next')
                    pure next
        (_, width) <- readSTRef seen
        pure (Codes width (WideCodes labels))

rangeFold :: (a -> Int -> a) -> a -> Int -> a
{-# INLINE rangeFold #-}
rangeFold f start end = go 0 start
  where
    go i !a | i == end = a
            | otherwise = go (i + 1) (f a i)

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
        let !count = V.length values
        ids <- U.generateM count (intern . (values V.!))
        (_, size, _) <- readSTRef index
        -- Freeze the code vector once, including when several positions reuse it.
        let !encoded = if toInteger size <= toInteger (maxBound :: Word32)
                then NarrowCodes (U.map fromIntegral ids)
                else WideCodes ids
        pure $ do
            existing <- readSTRef frozen
            forward <- case existing of
                Just v -> pure v
                Nothing -> do
                    (_, _, rev) <- readSTRef index
                    let !v = V.fromList (reverse rev)
                    writeSTRef frozen (Just v)
                    pure v
            pure (varying count (\i -> forward V.! digit encoded i) (Codes (V.length forward) encoded))

-- | A candidate for reuse across positions within the current template.
data Previous s where
    Previous :: Element a => V.Vector a -> Freeze s a -> Previous s

-- | Choose a constant, an existing column, dictionary codes, or boxed elements.
elementColumn :: forall s a. Element a
              => STRef s [Pool s] -> STRef s [Previous s] -> V.Vector a -> ST s (Freeze s a)
elementColumn pools = sharedColumn encode
  where
    encode values = do
        let limit = V.length values `div` 2
            many i !distinct seen
                | distinct > limit = True
                | i == V.length values = False
                | otherwise =
                    let x = values V.! i
                    in case H.lookup x seen of
                        Just old | sameElement x old -> many (i + 1) distinct seen
                                 | otherwise -> True
                        Nothing -> many (i + 1) (distinct + 1) (H.insert x x seen)
        dense <- highCardinality values
        if dense || many 0 0 H.empty
            then pure (pure (boxedColumn values))
            else dictionary pools values

-- | Share identical fields within a template and freeze each distinct column once.
sharedColumn :: forall s a. Element a
             => (V.Vector a -> ST s (Freeze s a))
             -> STRef s [Previous s] -> V.Vector a -> ST s (Freeze s a)
sharedColumn encode previous values = readSTRef previous >>= choose
  where
    choose (Previous (old :: V.Vector b) reader : rest) =
        case eqTypeRep (typeRep @a) (typeRep @b) of
            Just HRefl | V.length old == V.length values
                       , V.and (V.zipWith sameElement old values) -> pure reader
            _ -> choose rest
    choose [] = do
        let !first = V.head values
        reader <- if V.all (sameElement first) values
            then pure (pure (Fixed first))
            else encode values
        cache <- newSTRef Nothing
        let shared = readSTRef cache >>= maybe freeze pure
            freeze = do
                column <- reader
                writeSTRef cache (Just column)
                pure column
        modifySTRef' previous (Previous values shared :)
        pure shared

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
    Opaque :: HasElementKeys bp => Layout bp bp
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
    _ -> Opaque

-- | An opaque base may expose a component that its Eq instance ignores.
-- Such a wildcard must inspect the representative of the complete base.
supplementaryQuery :: HasElementKeys bp => bp -> Bool
supplementaryQuery q =
    haveWildcard q && supplementaryCoordinates q keys && any isConcrete keys
  where
    keys = toElementKeys q
    isConcrete (ElementKey x) = not (haveWildcard x)

-- | Test for supplementary components before coalescing a repeated key.
hasSupplementaryCoordinates :: HasElementKeys bp => bp -> Bool
hasSupplementaryCoordinates q = supplementaryCoordinates q (toElementKeys q)

-- Match the same tuple shape as basisLayout by comparing the types already
-- stored in the dictionaries. The caller needs neither a reconstructed tuple
-- TypeRep nor the Layout's projection and reconstruction functions.
supplementaryCoordinates :: forall bp. HasElementKeys bp => bp -> [ElementKey] -> Bool
supplementaryCoordinates q keys = case keys of
    [key] -> key /= ElementKey q
    _ -> constructor `notElem` tupleConstructors || not (sameTypes arguments keys)
  where
    (constructor, arguments) = splitApps (typeRep @bp)
    sameTypes [] [] = True
    sameTypes (argument : rest) (ElementKey (_ :: a) : fields) =
        argument == SomeTypeRep (typeRep @a) && sameTypes rest fields
    sameTypes _ _ = False

-- | Only these source and target type constructors admit a component layout.
supportsColumnMap :: forall bp out. (HasElementKeys bp, HasElementKeys out) => (bp -> out) -> Bool
supportsColumnMap _ = typeRepTyCon (typeRep @bp) `elem` tupleConstructors
                   && typeRepTyCon (typeRep @out) `elem` tupleConstructors

tupleConstructors :: [TyCon]
tupleConstructors =
    [ typeRepTyCon (typeRep @(,))
    , typeRepTyCon (typeRep @(,,))
    , typeRepTyCon (typeRep @(,,,))
    , typeRepTyCon (typeRep @(,,,,))
    , typeRepTyCon (typeRep @(,,,,,))
    , typeRepTyCon (typeRep @(,,,,,,))
    ]

-- | Compare floating-point payloads bit for bit and other values by pointer identity.
sameAmount :: HatVal v => v -> v -> Bool
sameAmount = case valueStorage of
    Boxed -> sameObject
    AsDouble to _ -> \a b -> castDoubleToWord64 (to a) == castDoubleToWord64 (to b)

-- | Build an indexed reader using the value type's column storage.
valueReader :: HatVal v => V.Vector v -> ReadAt v
valueReader !values = case valueStorage of
    AsDouble to from ->
        let !raw = U.generate (V.length values) (to . (values V.!))
        in \i -> let !value = raw U.! i in from value
    Boxed -> (values V.!)

-- | Nonempty checked terms in the order supplied by the row builder.
type Row v bp = V.Vector (Hat, bp, v)

-- | Checked rows in input order. The end carries the remaining map-backed terms.
data Rows v bp end = End end
                   | Scalar !(Hat, bp, v) (Rows v bp end)
                   | Row !(Maybe Association) !(Row v bp) (Rows v bp end)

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
newColumn same = columnBuffer same <$> newSTRef EmptyColumn

-- | Append to a private buffer or to the representative of a group of columns.
{-# INLINE columnBuffer #-}
columnBuffer :: (a -> a -> Bool)
             -> STRef s (Samples s a)
             -> (WriteAt s a, Int -> ST s (Either a (V.Vector a)))
columnBuffer same ref =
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
    in (put, freeze)

-- | Positions with the same prefix follow the first position in traversal order.
-- The representative saves the state before each write. Its array prefix remains
-- valid even when that write grows the array or ends a run of constant values.
data Group s a r = Group
    { groupSamples  :: !(STRef s (Samples s a))
    , groupPrefix   :: !(STRef s (Samples s a))
    , groupBranches :: !(STRef s [(Int, a, Group s a r)])
    , groupResolved :: !(STRef s (Maybe r))
    }

-- | Keep element groups separate from amounts, even for the same Haskell type.
data FieldGroup s where
    FieldGroup :: Element a => Group s a (Freeze s a) -> FieldGroup s

-- | A split copies exactly the initialized prefix before appending the new value.
newGroup :: Int -> Samples s a -> ST s (Group s a r)
newGroup i prior = do
    initial <- case prior of
        ArrayColumn buffer -> ArrayColumn <$> MV.grow (MV.take i buffer) i
        other -> pure other
    Group <$> newSTRef initial <*> newSTRef EmptyColumn <*> newSTRef [] <*> newSTRef Nothing

-- | The first writer in each group appends the value. Later positions either
-- follow it or choose a branch created from that same prefix on this row.
-- Each position registers its column at most once, in original field order.
sharedWriter :: (a -> a -> Bool)
             -> (Either a (V.Vector a) -> ST s r)
             -> Maybe (Group s a r)
             -> ST s (WriteAt s a, Int -> ST s r, Group s a r)
sharedWriter same encode existing = do
    initial <- maybe (newGroup 0 EmptyColumn) pure existing
    slot <- newSTRef (isNothing existing, initial)
    let append g i x = do
            prior <- readSTRef (groupSamples g)
            writeSTRef (groupPrefix g) prior
            fst (columnBuffer same (groupSamples g)) i x
        put i !x = readSTRef slot >>= \state -> case state of
            (True, g) -> append g i x
            (False, g) -> do
                current <- readSTRef (groupSamples g)
                case current of
                    ConstantColumn y -> unless (same x y) (split g i x)
                    ArrayColumn xs -> do
                        y <- MV.read xs i
                        unless (same x y) (split g i x)
                    EmptyColumn -> split g i x
        split g i x = do
            siblings <- readSTRef (groupBranches g)
            case find (\(j, y, _) -> i == j && same x y) siblings of
                Just (_, _, peer) -> writeSTRef slot (False, peer)
                Nothing -> do
                    child <- readSTRef (groupPrefix g) >>= newGroup i
                    writeSTRef (groupBranches g) ((i, x, child) : siblings)
                    writeSTRef slot (True, child)
                    append child i x
        finish n = do
            (_, g) <- readSTRef slot
            readSTRef (groupResolved g) >>= \cached -> case cached of
                Just reader -> pure reader
                Nothing -> do
                    reader <- snd (columnBuffer same (groupSamples g)) n >>= encode
                    writeSTRef (groupResolved g) (Just reader)
                    pure reader
    pure (put, finish, initial)

-- | Type equality lets fields from any tuple position share one writer.
fieldWriter :: forall s a. Element a
            => Maybe (STRef s [FieldGroup s])
            -> (V.Vector a -> ST s (Freeze s a))
            -> ST s (WriteAt s a, Int -> ST s (Freeze s a))
fieldWriter groups encode = case groups of
    Nothing -> do
        (put, finish) <- newColumn sameElement
        pure (put, \n -> finish n >>= resolve)
    Just registry -> do
        prior <- lookupGroup <$> readSTRef registry
        (put, finish, group) <- sharedWriter sameElement resolve prior
        when (isNothing prior) (modifySTRef' registry (FieldGroup group :))
        pure (put, finish)
  where
    resolve = either (pure . pure . Fixed) encode
    lookupGroup [] = Nothing
    lookupGroup (FieldGroup (g :: Group s b (Freeze s b)) : rest) =
        case eqTypeRep (typeRep @a) (typeRep @b) of
            Just HRefl -> Just g
            Nothing -> lookupGroup rest

-- Assemble tuple readers once, so reading a row supplies its fields in a
-- single call. Fields are already forced by newColumn, so reading them now
-- avoids retaining per-coordinate thunks that close over the columns.
data RowReader a where
    Plain :: ReadAt a -> RowReader a
    Apply :: RowReader (a -> b) -> ReadAt a -> RowReader b

rowReader :: RowReader a -> ReadAt a
rowReader (Plain at) = at
rowReader (Apply (Apply (Apply (Apply f a) b) c) d) = readFour
  where
    at = rowReader f
    readFour i =
        let !x1 = a i
            !x2 = b i
            !x3 = c i
            !x4 = d i
        in at i x1 x2 x3 x4
rowReader (Apply (Apply (Apply f a) b) c) = readThree
  where
    at = rowReader f
    readThree i =
        let !x1 = a i
            !x2 = b i
            !x3 = c i
        in at i x1 x2 x3
rowReader (Apply (Apply f a) b) = readTwo
  where
    at = rowReader f
    readTwo i =
        let !x1 = a i
            !x2 = b i
        in at i x1 x2
rowReader (Apply f a) = readOne
  where
    at = rowReader f
    readOne i = let !x = a i in at i x

-- A single whole-base position has no sibling fields to share a pool with.
-- Codes follow insertion order, even when the lookup table grows.
localColumn :: Element a => V.Vector a -> ST s (Freeze s a)
localColumn values
    | toInteger n > toInteger (maxBound :: Word32) = boxed
    | otherwise = do
        digits <- UM.new n
        -- A pointer hit is conclusive under the Eq and Hashable laws. An
        -- equal key with a different pointer still needs a payload check.
        let direct !i !d rev
                | i == n = finish digits (V.fromListN d (reverse rev))
                | otherwise =
                    let !x = values V.! i
                        hit !k = UM.write digits i (fromIntegral k) >> direct (i + 1) d rev
                        seek !k (y:ys)
                            | sameObject x y = hit k
                            | otherwise = seek (k - 1) ys
                        seek _ []
                            | d >= 8 || elem x rev = start digits i d rev
                            | dense (d + 1) = boxed
                            | otherwise = do
                                UM.write digits i (fromIntegral d)
                                direct (i + 1) (d + 1) (x:rev)
                    in seek (d - 1) rev
        direct 0 0 []
  where
    n = V.length values
    boxed = pure (pure (boxedColumn values))
    dense d = d > div n 2
    finish digits !forward = do
        ids <- NarrowCodes <$> U.unsafeFreeze digits
        let codes = Codes (V.length forward) ids
        pure (pure (varying n (\j -> forward V.! digit ids j) codes))

    start digits i d rev = do
        reps <- MV.new 12
        V.copy (MV.take d reps) (V.fromListN d (reverse rev))
        rebuild digits i d reps 16

    -- Each slot holds a code or -1. Rehash only the distinct prefix, leaving
    -- the row codes intact. At most three slots in four are occupied.
    rebuild digits !i !d reps size = do
        slots <- UM.replicate size (-1 :: Int)
        let place !k
                | k == d = encode digits i d reps slots
                | otherwise = do
                    x <- MV.read reps k
                    probe reps slots x $ \j _ -> UM.write slots j k >> place (k + 1)
        place 0

    {-# INLINE probe #-}
    probe reps slots !x found = seek (hash x .&. mask) (16 :: Int)
      where
        mask = UM.length slots - 1
        seek !j !left
            | left == 0 = fallback
            | otherwise = do
                k <- UM.read slots j
                if k < 0 then found j k else do
                    y <- MV.read reps k
                    if sameObject x y then found j k
                    else if sameElement x y then found j k
                    else if x == y then boxed
                    else seek ((j + 1) .&. mask) (left - 1)

    encode digits !i !d reps slots
        | i == n = V.freeze (MV.take d reps) >>= finish digits
        | otherwise = probe reps slots x store
      where
        x = values V.! i
        store j k
            | k >= 0 = write k d
            | dense (d + 1) = boxed
            | d == MV.length reps = do
                -- Check once before growing a table that a dense column would discard.
                many <- if d == 24 then highCardinality values else pure False
                if many then boxed else do
                    grown <- MV.grow reps d
                    rebuild digits i d grown (2 * UM.length slots)
            | otherwise = do
                MV.write reps d x
                UM.write slots j d
                write d (d + 1)
        write k count = do
            UM.write digits i (fromIntegral k)
            encode digits (i + 1) count reps slots

    -- A whole base has no sibling columns, so a fresh dictionary preserves
    -- the same representatives and payload checks after a long probe.
    fallback = do
        pools <- newSTRef []
        previous <- newSTRef []
        elementColumn pools previous values

-- | Project a basis directly into its component columns while its row is live.
basisWriter :: STRef s [Pool s]
            -> STRef s [Previous s]
            -> Maybe (STRef s [FieldGroup s])
            -> Layout bp r
            -> ST s (WriteAt s bp, Int -> ST s (ST s (RowReader r, [Axis bp])))
basisWriter pools previous groups Opaque = do
    (put, finish) <- fieldWriter groups (elementColumn pools previous)
    let end n = do
            resolve <- finish n
            pure $ do
                column <- resolve
                pure (Plain (readColumn column), [wholeAxis column])
    pure (put, end)
basisWriter _ _ _ (Constant result) =
    pure (\_ _ -> pure (), \_ -> pure (pure (Plain (const result), [])))
basisWriter pools previous groups (fn :$ project) = do
    (putLeft, endLeft) <- basisWriter pools previous groups fn
    (putRight, endRight) <- fieldWriter groups (elementColumn pools previous)
    let put i bp = do
            putLeft i bp
            putRight i $! project bp
        end n = do
            left <- endLeft n
            right <- endRight n
            pure $ do
                (f, axes) <- left
                x <- right
                pure (Apply f (readColumn x), Axis project x : axes)
    pure (put, end)

wholeWriter :: HasElementKeys bp => (V.Vector bp -> ST s (Freeze s bp))
            -> ST s (WriteAt s bp, Int -> ST s (ST s (RowReader bp, [Axis bp])))
wholeWriter encode = do
    (put, finish) <- newColumn sameElement
    let end n = do
            raw <- finish n
            resolve <- either (pure . pure . Fixed) encode raw
            pure $ do
                column <- resolve
                pure (Plain (readColumn column), [wholeAxis column])
    pure (put, end)

-- | A single position already has one representative per base when each
-- varying field was interned after checking all equal values with sameElement.
-- Narrow encoders verify the entire payload. Wide codes also occur in
-- boxed columns, where equal elements can have different observable labels.
canonicalPosition :: Batch v bp -> Bool
canonicalPosition (Batch _ _ tables) = case V.toList tables of
    [Shaped _ _ positions] -> case V.toList positions of
        [Position _ _ (Columns axes _) _] -> all canonical axes
        _ -> False
    _ -> False
  where
    canonical (Axis _ (Fixed _)) = True
    canonical (Axis _ (Varying _ (Codes _ (NarrowCodes _)) _ _)) = True
    canonical _ = False

-- | Positive evidence that an arbitrary relabelling function receives the same
-- payload from both representatives, including fields ignored by their Eq.
sameBasis :: forall bp. HasElementKeys bp => bp -> bp -> Bool
sameBasis x y = sameObject x y || identical (basisLayout x)
  where
    identical :: Layout bp r -> Bool
    identical Opaque = sameElement x y
    identical (Constant _) = True
    identical (fn :$ field) = sameElement (field x) (field y) && identical fn

-- | Relabel the bases at their original row offsets. The flag certifies injectivity
-- on a single position when copies of input columns preserve every varying field.
-- Other shapes require the caller to check for collisions across positions.
mapBatchBases :: (HasElementKeys bp, HasElementKeys out)
              => (bp -> out) -> Batch v bp -> Maybe (Batch v out, Bool)
mapBatchBases f (Batch total schedule tables) = do
    mapped <- V.mapM mapTable tables
    let certified = V.length mapped == 1 && snd (V.head mapped)
    pure (Batch total schedule (V.map fst mapped), certified)
  where
    mapTable Unused = Just (Unused, False)
    mapTable (Shaped origin n positions) = do
        let singlePosition = V.length tables == 1 && V.length positions == 1
        mapped <- V.mapM (mapPosition n singlePosition) positions
        let certified = V.length mapped == 1 && snd (V.head mapped)
        pure (Shaped origin n (V.map fst mapped), certified)
    mapTable (Generic origins offsets hatBit bits basis (Columns axes _) amount) = do
        guard (tupleLayout (basis 0))
        let values = V.generate (U.length bits) (f . basis)
        (reader, output, _, _) <- mappedFields axes (denseRows values)
            (basisLayout (V.head values))
        pure (Generic origins offsets hatBit bits (rowReader reader) (columnsOf output) amount, False)

    mapPosition n singlePosition (Position side basis (Columns axes _) amount) = do
        guard (all component axes)
        let rows
                | singlePosition = mapPositionRows n (f . basis) axes
                | otherwise = denseRows (V.generate n (f . basis))
        (reader, output, sources, copied) <- mappedFields axes rows
            (basisLayout (mappedRow rows 0))
        let covered (i, Axis _ Varying{}) = elem i sources
            covered _ = True
        pure (Position side (rowReader reader) (columnsOf output) amount,
              copied && all covered (zip [0..] axes))

    component Axis{} = True
    component Whole{} = False
    tupleLayout bp = case basisLayout bp of
        Opaque -> False
        _ -> True

-- Map output samples to representative input offsets for comparison, and
-- map each input offset back to its sample for constructing a new column.
data MappedRows a = MappedRows !Int !(V.Vector a) !(ReadAt Int) !(ReadAt Int)

denseRows :: V.Vector a -> MappedRows a
denseRows values = MappedRows (V.length values) values id id

mappedRow :: MappedRows a -> ReadAt a
mappedRow (MappedRows _ values _ sampleAt) = (values V.!) . sampleAt

-- With one varying axis and narrow codes, each code fixes the complete
-- input payload. Use the first row of each code and retain the original row
-- order if a new column has to be written. Shared pools may have unused codes.
mapPositionRows :: Int -> ReadAt a -> [Axis bp] -> MappedRows a
mapPositionRows n f axes
    | [Codes width digits@NarrowCodes{}] <- axisDigits axes
    , width < n =
        let (representatives, samples) = sampleOffsets width digits n
        in MappedRows n (V.generate (U.length representatives) (f . (representatives U.!)))
            (representatives U.!) ((samples U.!) . digit digits)
    | otherwise = denseRows (V.generate n f)

sampleOffsets :: Int -> Digits -> Int -> (U.Vector Int, U.Vector Int)
sampleOffsets width digits n = runST $ do
    samples <- UM.replicate width (-1)
    rows <- UM.new width
    let visit !i !used
            | i == n = pure used
            | otherwise = do
                let code = digit digits i
                index <- UM.read samples code
                remember i used code index
        remember i used code index
            | index >= 0 = visit (i + 1) used
            | otherwise = do
                UM.write samples code used
                UM.write rows used i
                visit (i + 1) (used + 1)
    used <- visit 0 0
    (,) <$> U.unsafeFreeze (UM.take used rows) <*> U.unsafeFreeze samples

-- | Construct a tuple reader from the selected columns. Source indices identify
-- fields copied in full, including copies used twice by the output tuple.
mappedFields :: [Axis bp] -> MappedRows out -> Layout out r
             -> Maybe (RowReader r, [Axis out], [Int], Bool)
mappedFields _ _ Opaque = Nothing
mappedFields _ _ (Constant value) = Just (Plain (const value), [], [], True)
mappedFields axes values (fn :$ field) = do
    (left, fields, used, copied) <- mappedFields axes values fn
    let (col, source) = selectColumn values field axes
        preserved = case (col, source) of
            (Varying{}, Nothing) -> False
            _ -> True
    pure (Apply left (readColumn col), Axis field col : fields,
          maybe used (: used) source, copied && preserved)

-- | Compare every sample before sharing a frozen column. For a single varying
-- dictionary, all rows of a sample have the same input and output payload.
selectColumn :: forall a bp out. Element a
             => MappedRows out -> (out -> a) -> [Axis bp] -> (Column a, Maybe Int)
selectColumn rows@(MappedRows n values representative _) field axes
    | V.all (sameElement first . field) values = (Fixed first, Nothing)
    | otherwise = choose 0 axes
  where
    first = field (mappedRow rows 0)
    choose _ [] = (fresh, Nothing)
      where
        fresh = runST $ do
            pools <- newSTRef []
            previous <- newSTRef []
            elementColumn pools previous (V.generate n (field . mappedRow rows)) >>= id
    choose i (axis:rest) = case axis of
        Axis _ col -> match i col rest
        Whole col _ -> match i col rest

    match :: forall b. Element b => Int -> Column b -> [Axis bp] -> (Column a, Maybe Int)
    match i col rest = case eqTypeRep (typeRep @a) (typeRep @b) of
        Just HRefl | sameRows (readColumn col) -> (col, Just i)
        _ -> choose (i + 1) rest

    sameRows at = go 0
      where
        go i = i == V.length values ||
               (sameElement (field (values V.! i)) (at (representative i)) && go (i + 1))

-- | Compare amount readers in corresponding positions, including generic tables.
sharesAmountColumns :: Batch v a -> Batch v b -> IO Bool
sharesAmountColumns (Batch _ _ left) (Batch _ _ right) = do
    let readers = concatMap amounts . V.toList
        amounts Unused = []
        amounts (Shaped _ _ positions) = [at | Position _ _ _ at <- V.toList positions]
        amounts (Generic _ _ _ _ _ _ at) = [at]
        xs = readers left
        ys = readers right
    if null xs || length xs /= length ys
        then pure False
        else and <$> sequence (zipWith sameReference xs ys)

-- | Check that every varying output column occurs in the input. Repeated
-- output fields can point at the same column, including its codes and index.
sharesVaryingColumn :: Batch v a -> Batch v b -> IO Bool
sharesVaryingColumn (Batch _ _ left) (Batch _ _ right) = do
    let axes = concatMap fields . V.toList
        fields Unused = []
        fields (Shaped _ _ positions) = concat [xs | Position _ _ (Columns xs _) _ <- V.toList positions]
        fields (Generic _ _ _ _ _ (Columns axes _) _) = axes
        varyingAxis (Axis _ Varying{}) = True
        varyingAxis (Whole Varying{} _) = True
        varyingAxis _ = False
        same (Axis _ a) = matches a
        same (Whole a _) = matches a
        matches :: Column x -> Axis y -> IO Bool
        matches a (Axis _ b) = sameReference a b
        matches a (Whole b _) = sameReference a b
        sources = axes left
        targets = filter varyingAxis (axes right)
    if null targets
        then pure False
        else and <$> mapM (\t -> or <$> mapM (same t) sources) targets

sameReference :: a -> b -> IO Bool
sameReference !x !y = eqStableName <$> makeStableName x <*> makeStableName y

-- | Each table writes incoming rows and registers its columns in the shared pools.
data Writer s v bp = Writer
    (Int -> Maybe Association -> Row v bp -> ST s ())
    (Int -> (Hat, bp, v) -> ST s ())
    (Int -> ST s (ST s (Table v bp)))

shapedWriter :: (HatVal v, HasElementKeys bp) => Maybe Association -> Layout bp bp
             -> STRef s [Pool s] -> Row v bp -> ST s (Writer s v bp)
shapedWriter origin layout pools first = do
    previous <- newSTRef []
    fields <- case V.length first of
        1 -> pure Nothing
        _ -> Just <$> newSTRef []
    amounts <- newSTRef []
    group <- newSTRef Nothing
    let amountReader (Left x) = pure (const x)
        amountReader (Right values) = do
            readers <- readSTRef amounts
            case find (V.and . V.zipWith sameAmount values . fst) readers of
                Just (_, reader) -> pure reader
                Nothing -> do
                    let !reader = valueReader values
                    modifySTRef' amounts ((values, reader) :)
                    pure reader
        amountWriter = case fields of
            Nothing -> do
                (put, finish) <- newColumn sameAmount
                pure (put, \n -> finish n >>= amountReader)
            Just _ -> do
                prior <- readSTRef group
                (put, finish, initial) <- sharedWriter sameAmount amountReader prior
                writeSTRef group (Just initial)
                pure (put, finish)
        position (side, _, _) = do
            (putBase, endBase) <- case layout of
                Opaque | V.length first == 1 -> wholeWriter localColumn
                _ -> basisWriter pools previous fields layout
            (putValue, endValue) <- amountWriter
            let put i (_, bp, value) = putBase i bp >> putValue i value
                end n = do
                    basis <- endBase n
                    amount <- endValue n
                    pure $ do
                        (bp, axes) <- basis
                        pure (Position side (rowReader bp) (columnsOf axes) amount)
            pure (put, end)
    columns <- V.mapM position first
    let put i _ terms = V.imapM_ (\k (write, _) -> write i $! terms V.! k) columns
        end n = do
            pending <- V.mapM (\(_, finish) -> finish n) columns
            pure (Shaped origin n <$> V.mapM id pending)
    -- Only a registered one-position leaf shape receives a scalar here.
    let putScalar = fst (V.head columns)
    pure (Writer put putScalar end)

-- | Append variable-width rows directly to flat term columns.
genericWriter :: (HatVal v, HasElementKeys bp) => STRef s [Pool s] -> ST s (Writer s v bp)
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
            basis <- either (pure . pure . Fixed) (elementColumn pools previous) field
            amount <- either const valueReader <$> endValue total
            pure $ do
                bp <- basis
                pure (Generic os ends True bits (readColumn bp)
                    (columnsOf [wholeAxis bp]) amount)
    pure (Writer put (\i term -> put i (Just Leaf) (V.singleton term)) end)

-- | Pack surviving singleton terms in map traversal order. Each side has
-- one position, so the basis fields and amounts can be read by column.
-- Invariant: rows is nonempty and contains only finite Hat or Not terms.
buildResidualBatch :: forall v bp. (HatVal v, HasElementKeys bp)
                   => V.Vector (Hat, bp, v) -> Batch v bp
buildResidualBatch rows = runST $ do
    let (firstSide, firstBase, _) = V.head rows
        layout = basisLayout firstBase
        sameSide (side, _, _) = side == firstSide
        table side terms = do
            previous <- newSTRef []
            let bases = V.map (\(_, bp, _) -> bp) terms
                values = V.map (\(_, _, v) -> v) terms
                first = V.head values
                amount | V.all (sameAmount first) values = const first
                       | otherwise = valueReader values
            finish <- fields previous bases layout
            pure $ do
                (reader, axes) <- finish
                let pos = Position side (rowReader reader) (columnsOf axes) amount
                pure (Shaped (Just Leaf) (V.length terms) (V.singleton pos))
        n = V.length rows
    if V.all sameSide rows then do
        one <- table firstSide rows >>= id
        pure (Batch n (Uniform n) (V.singleton one))
    else do
        let (first, second) = V.partition sameSide rows
            (otherSide, _, _) = V.head second
            next (i, j) | sameSide (rows V.! (i + j)) = ((0, i), (i + 1, j))
                        | otherwise                   = ((1, j), (i, j + 1))
            slots = U.unfoldrExactN n next (0, 0)
        left <- table firstSide first
        right <- table otherSide second
        tables <- V.fromList <$> sequence [left, right]
        pure (Batch n (Mixed slots) tables)
  where
    fields :: STRef s [Previous s] -> V.Vector bp -> Layout bp r
           -> ST s (ST s (RowReader r, [Axis bp]))
    fields previous bases Opaque = do
        finish <- sharedColumn localColumn previous bases
        pure $ do
            col <- finish
            pure (Plain (readColumn col), [wholeAxis col])
    fields _ _ (Constant result) = pure (pure (Plain (const result), []))
    fields previous bases (fn :$ field) = do
        left <- fields previous bases fn
        right <- sharedColumn localColumn previous (V.map field bases)
        pure $ do
            (reader, axes) <- left
            col <- right
            pure (Apply reader (readColumn col), Axis field col : axes)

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
        choose width code assoc terms
            | width > maxRowWidth = generic
            | otherwise = do
                known <- readSTRef shapes
                case find (\(c, a, _, _) -> code == c && assoc == a) known of
                    Just (_, _, tag, writer) -> pure (tag, writer)
                    Nothing | length known < 4 -> do
                        (tag, writer) <- register (length known) (shapedWriter assoc layout pools terms)
                        writeSTRef shapes ((code, assoc, tag, writer) : known)
                        pure (tag, writer)
                    Nothing -> generic
        generic = MV.read writers 4 >>= maybe (register 4 (genericWriter pools)) (pure . (,) 4)
        add !n !total assoc terms tailRows = do
            let width = V.length terms
            (tag, Writer put _ _) <- choose width (shapeCode terms) assoc terms
            i <- UM.read counts tag
            put i assoc terms
            advance n (total + width) tag i tailRows
        chooseScalar term@(side, _, _) =
            choose 1 (2 + fromEnum (side == Hat)) (Just Leaf) (V.singleton term)
        scalar !n !total term tailRows = do
            (tag, Writer _ put _) <- chooseScalar term
            i <- UM.read counts tag
            put i term
            advance n (total + 1) tag i tailRows
        record n tag i = do
            old <- readSTRef slots
            target <- ensure slots n
            when (UM.null old) $
                let fill j | j == n = pure ()
                           | otherwise = UM.write target j (0, j) >> fill (j + 1)
                in fill 0
            UM.write target n (tag, i)
        advance !n !total' tag i tailRows = do
            UM.write counts tag (i + 1)
            when (tag /= 0 || i /= n) (record n (fromIntegral tag) i)
            resume (n + 1) total' tailRows
        resume n total (Scalar term rs) = scalar n total term rs
        resume n total (Row a r rs) = add n total a r rs
        resume n total (End result) = finishBatch n total result
        finishBatch !n !total result = do
            stored <- readSTRef slots
            schedule <- if UM.null stored then pure (Uniform n)
                        else Mixed <$> U.freeze (UM.take n stored)
            usedGeneric <- UM.read counts 4
            numShapes <- length <$> readSTRef shapes
            let numTables = if usedGeneric == 0 then numShapes else 5
            -- Invariant: a writer is registered only in choose, immediately
            -- before writing its first nonempty row. Empty slots stay Unused.
            -- Scalar rows have only Hat or Not because sigma tests isHat and
            -- buildPostings rejects HatNot through checkedNonzero.
            pending <- V.generateM numTables $ \t -> do
                table <- MV.read writers t
                size <- UM.read counts t
                case table of
                    Nothing -> pure (pure Unused)
                    Just (Writer _ _ finish) -> finish size
            tables <- V.mapM id pending
            pure (Batch total schedule tables, result)
        -- Leaf rows have only two possible shapes. Carry their writers and
        -- local row counts across the scalar prefix, then resume normal routing.
        leaves side firstPut = one
          where
            one !n (Scalar term@(nextSide, _, _) rs)
                | nextSide == side = firstPut n term >> one (n + 1) rs
                | otherwise = do
                    (_, Writer _ secondPut _) <- chooseScalar term
                    secondPut 0 term
                    record n 1 0
                    mixed secondPut n 1 rs
            one !n rs = UM.write counts 0 n >> resume n n rs
            mixed secondPut !left !right (Scalar term@(nextSide, _, _) rs) = do
                let n = left + right
                target <- ensure slots n
                if nextSide == side then do
                    firstPut left term
                    UM.write target n (0, left)
                    mixed secondPut (left + 1) right rs
                else do
                    secondPut right term
                    UM.write target n (1, right)
                    mixed secondPut left (right + 1) rs
            mixed _ !left !right rs = do
                UM.write counts 0 left
                UM.write counts 1 right
                let n = left + right
                resume n n rs
    case (origin, rest) of
        (Just Leaf, Scalar _ _) | V.length first == 1 -> do
            let term@(side, _, _) = V.head first
            (_, Writer _ put _) <- chooseScalar term
            put 0 term
            leaves side put 1 rest
        _ -> add 0 0 origin first rest
