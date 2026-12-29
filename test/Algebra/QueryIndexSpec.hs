{-# OPTIONS_GHC -Wall #-}

-- | Check the wildcard index buckets, the demand made by queries, and rebuilding.
module Algebra.QueryIndexSpec (runTests) where

import Control.DeepSeq (rnf)
import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified Data.Binary as Binary
import qualified Data.Binary.Put as Put
import qualified Data.HashMap.Strict as H
import Data.List (isInfixOf, nub, transpose)
import System.Exit (exitFailure)
import Test.QuickCheck hiding (label)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Cash))
import ExchangeAlgebra.Algebra hiding (filter, map)
import ExchangeAlgebra.Algebra.Internal (AxisIndex(..))
import qualified ExchangeAlgebra.Algebra.Internal as I
import Support (SimHatBase2, assertEqual, quickProp)

type Axis = Wild Int
type Quad = (Axis, Axis, Axis, Axis)
type QuadLedger = Alg Double (HatBase Quad)

-- | The identifier keeps bases distinct even when their coordinates are identical.
-- Deliberate hash collisions make the ordering within a bucket observable.
data Ragged = Ragged Int [Axis] deriving (Eq, Ord, Show)

instance Hashable Ragged where
    hashWithSalt salt _ = salt

instance Element Ragged where
    wildcard = Ragged 0 []

instance BaseClass Ragged

instance HasElementKeys Ragged where
    toElementKeys (Ragged _ coordinates) = map ElementKey coordinates

-- | A coordinate whose distinct values have identical hashes.
data Colliding = AnyKey | Key Int deriving (Eq, Ord, Show)

instance Hashable Colliding where
    hashWithSalt salt _ = salt

instance Element Colliding where
    wildcard = AnyKey

-- | The buckets of one position, for bases in the order of the map's left fold.
bucketsAt :: [(bp, [ElementKey])] -> Int -> H.HashMap ElementKey (Int, [bp])
bucketsAt basesWithAxes position = H.map (\keys -> (length keys, keys)) $
    foldr addKey H.empty basesWithAxes
  where
    addKey (key, axes) acc = case drop position axes of
        axis : _ -> H.insertWith (++) axis [key] acc
        []       -> acc

-- | Reconstruct one position at a time from the real map's left-fold order.
-- Besides all used positions, compare two unused positions against empty maps.
checkIndex :: (HatVal v, HatBaseClass b) => Int -> Alg v b -> Property
checkIndex 0 Zero = property True
checkIndex 1 (I.Single _ _) = property True
checkIndex expectedCount (I.Liner entries (AxisIndex divide index)) =
    conjoin
        [ counterexample "should have multiple bases" (expectedCount >= 2)
        , H.size entries === expectedCount
        , counterexample "should keep the function that divided the bases" $
            map divide ordered == map snd basesWithAxes
        , length examined === width + 2
        , conjoin
            [ counterexample ("position " ++ show position ++ diagnostic expected bucket) $
                bucket == expected
            | (position, bucket) <- zip [0 ..] examined
            , let expected = bucketsAt basesWithAxes position
            ]
        ]
  where
    ordered = reverse $ H.foldlWithKey' (\keys key _ -> key : keys) [] entries
    basesWithAxes = [(key, toElementKeys key) | key <- ordered]
    width = maximum (0 : [length axes | (_, axes) <- basesWithAxes])
    examined = take (width + 2) index
    diagnostic expected actual =
        "\nexpected: " ++ show (render expected) ++ "\nactual: " ++ show (render actual)
    render buckets = [(show axis, contents) | (ElementKey axis, contents) <- H.toList buckets]
checkIndex expectedCount _ =
    counterexample ("unexpected algebra shape for " ++ show expectedCount ++ " bases") False

-- | Draw fixed and varying widths, with a mix of skewed and dispersed components.
genRaggedBases :: Gen [Ragged]
genRaggedBases = do
    count <- frequency [(2, pure 0), (2, pure 1), (2, pure 2), (3, pure 9), (3, pure 96)]
    width <- elements [1, 2, 4, 5]
    varying <- arbitrary
    skewed <- arbitrary
    let genBase key = do
            size <- case varying of
                True  -> chooseInt (0, width)
                False -> pure width
            let coordinate position
                    | skewed && position == 1 = frequency
                        [ (1, pure Wild)
                        , (2, Exactly <$> chooseInt (2, 8))
                        , (5, pure (Exactly 1))
                        ]
                    | otherwise = Exactly <$> chooseInt (1, 96)
            values <- traverse coordinate [1 .. size]
            pure (Ragged key values)
    traverse genBase [1 .. count]

testIndexContents :: IO ()
testIndexContents = do
    putStrLn "Axis buckets preserve counts and map fold order"
    result <- quickCheckWithResult stdArgs { maxSuccess = 200 } $
        checkCoverage $ forAll genRaggedBases $ \keys ->
            let count = length keys
                coordinates = [axes | Ragged _ axes <- keys]
                widths = map length coordinates
                width = maximum (0 : widths)
                first = [axis | Ragged _ (axis : _) <- keys]
                popular = length (filter (== Exactly 1) first)
                distinct = map (length . nub) (transpose coordinates)
                unevenCardinality = case distinct of
                    [] -> False
                    _  -> 4 * minimum distinct <= maximum distinct
                input = fromList [1 .@ (Not :< key) | key <- keys]
                    :: Alg Double (HatBase Ragged)
            in cover 8 (count == 0) "zero bases"
                $ cover 8 (count == 1 && isSingle input) "one base (Single)"
                $ cover 8 (count == 2) "two bases"
                $ cover 12 (count > 64) "over 64 bases"
                $ cover 8 (width == 1) "one axis"
                $ cover 8 (width == 2) "two axes"
                $ cover 15 (width >= 4) "at least four axes"
                $ cover 12 (length (nub widths) > 1) "different widths in one ledger"
                $ cover 5 (length first >= 10 && popular * 2 > length first) "skewed first axis"
                $ cover 5 unevenCardinality "fourfold difference in distinct components by axis"
                $ checkIndex count input
    unless (isSuccess result) exitFailure
    quickProp "axis buckets preserve counts and map fold order (1000 bases)" $
        once (checkIndex 1000 largeLedger)
  where
    isSingle (I.Single _ _) = True
    isSingle _              = False

largeLedger :: Alg Double SimHatBase2
largeLedger = fromList
    [ 1 .@ (Not :< (Cash, company, 1, Yen))
    | company <- [1 .. 1000]
    ]

quadKey :: Int -> Quad
quadKey number = (Exactly 1, Exactly 2, Exactly 3, Exactly number)

-- | Two distinct bases, one of which holds multiple values on both sides.
quadLedger :: QuadLedger
quadLedger = quadLedgerAt 10

quadLedgerAt :: Double -> QuadLedger
quadLedgerAt value = fromList
    [ value .@ (Not :< quadKey 1)
    ,  2 .@ (Hat :< quadKey 1)
    ,  3 .@ (Not :< quadKey 1)
    , 20 .@ (Not :< quadKey 2)
    ]

quadEntries :: H.HashMap Quad (I.Pair Double)
quadEntries = I._realg quadLedger

-- | An index with these maps that divides a base as the queries do.
indexOf :: HasElementKeys bp => [H.HashMap ElementKey (Int, [bp])] -> AxisIndex bp
indexOf = AxisIndex toElementKeys

-- | Each bucket can name a different matching base, so the returned amount
-- identifies the selected position. Poisoned buckets also check demand.
testSelection :: IO ()
testSelection = do
    check "T-1 stops before the next count"
        [bucket 1 63 chosen, bucket 2 1 other, bucket 3 2 other] 13
    check "T stops before the next count"
        [bucket 1 64 chosen, bucket 2 1 other, bucket 3 2 other] 13
    check "T+1 continues to the next count"
        [bucket 1 65 other, bucket 2 64 chosen, bucket 3 1 other] 13
    check "later concrete index maps stay lazy after selecting 64"
        [bucket 1 64 chosen, unneededAxis, unneededAxis] 13
    check "an absent first component has count zero and stops"
        [H.empty, unneededAxis, unneededAxis] 0
    check "an absent second component wins over a count above T"
        [bucket 1 65 unneededList, H.empty, unneededAxis] 0
    check "equal counts above T retain the first axis"
        [bucket 1 70 chosen, bucket 2 70 other, bucket 3 80 other] 13
    check "all counts above T select the minimum, including the last axis"
        [bucket 1 91 other, bucket 2 81 other, bucket 3 65 chosen] 13
  where
    chosen = [quadKey 1]
    other = [quadKey 2]
    unneededList = error "query demanded an unselected candidate list"
    unneededAxis = error "query demanded a skipped axis index"
    bucket coordinate count = H.singleton (ElementKey (Exactly coordinate :: Axis)) . (,) count
    query = [Not :< (Exactly 1, Exactly 2, Exactly 3, Wild)]
    check label axes expected = do
        let source = I.Liner quadEntries (indexOf (axes ++ repeat unneededAxis)) :: QuadLedger
        assertEqual (label ++ " (proj)") expected (norm (proj query source))
        assertEqual (label ++ " (projNetNorm)") expected (projNetNorm query source)

-- | A wildcard component can be skipped even when it precedes a concrete axis.
testSkippedWildcardAxis :: IO ()
testSkippedWildcardAxis = do
    let skip = error "query demanded an index for a wildcard axis"
        selected = H.singleton (ElementKey (Exactly 2 :: Axis)) (1, [quadKey 1])
        poisoned = I.Liner quadEntries (indexOf (skip : selected : repeat skip)) :: QuadLedger
        query = [Not :< (Wild, Exactly 2, Wild, Wild)]
    assertEqual "proj skips wildcard axes" 13 (norm (proj query poisoned))
    assertEqual "projNetNorm skips wildcard axes" 13 (projNetNorm query poisoned)

-- | The parts that the instance of the tuple gives.
tupleParts :: [(String, Quad -> ElementKey)]
tupleParts =
    [ ("a", \(a, _, _, _) -> ElementKey a)
    , ("b", \(_, b, _, _) -> ElementKey b)
    , ("c", \(_, _, c, _) -> ElementKey c)
    , ("d", \(_, _, _, d) -> ElementKey d)
    ]

-- | Other parts. Each one has a wildcard exactly if one of its coordinates is Wild, so a
-- division into any of these parts satisfies the condition in 'HasElementKeys'.
otherParts :: [(String, Quad -> ElementKey)]
otherParts =
    [ ("ab", \(a, b, _, _) -> ElementKey (a, b))
    , ("cd", \(_, _, c, d) -> ElementKey (c, d))
    , ("da", \(a, _, _, d) -> ElementKey (d, a))
    , ("abcd", ElementKey)
    ]

-- | GHC can select one instance for the index and another one for the query. If both satisfy
-- the condition in 'HasElementKeys', the result is that of Definition 1.
testDivisions :: IO ()
testDivisions = do
    putStrLn "A query gives the result of Definition 1 with an index of any division"
    result <- quickCheckWithResult stdArgs { maxSuccess = 1000 } $ checkCoverage $
        forAllShow genParts (show . map fst) $ \parts -> forAll genRows $ \rows ->
            forAll genQuad $ \asked ->
                let entries = H.fromList [(held, I.NotOne value) | (held, value) <- rows]
                    source = I.Liner entries (indexBy (map snd parts) entries) :: QuadLedger
                    expected = sum [value | (held, value) <- rows, matches asked held]
                    wilds = [haveWildcard value | ElementKey value <- toElementKeys asked]
                    ofTuple = map fst parts == map fst tupleParts
                in cover 10 ofTuple "the division of the instance"
                    $ cover 50 (not ofTuple) "another division"
                    $ cover 50 (or wilds && not (and wilds)) "partly concrete query"
                    $ cover 25 (expected > 0) "matching postings"
                    $ conjoin [ norm (proj [Not :< asked] source) === expected
                              , projNetNorm [Not :< asked] source === expected ]
    unless (isSuccess result) exitFailure
    let AxisIndex alike empty = indexBy (map snd tupleParts) H.empty
        unevaluated = repeat (error "query demanded a map of another division")
        ask index = projNetNorm [Not :< (Exactly 1, Exactly 2, Wild, Exactly 1)]
            (I.Liner quadEntries index :: QuadLedger)
    assertEqual "a query uses the maps of the same division by another function" 0
        (ask (AxisIndex alike empty))
    assertEqual "a query leaves the maps of another division unevaluated" 13
        (ask (AxisIndex (reverse . alike) unevaluated))
  where
    genParts = frequency
        [(1, pure tupleParts), (4, resize 5 (listOf (elements (tupleParts ++ otherParts))))]
    genQuad = (,,,) <$> genAxis <*> genAxis <*> genAxis <*> genAxis
    genAxis = frequency [(1, pure Wild), (2, Exactly <$> chooseInt (1, 3))]
    genRows = do
        count <- elements [2, 12, 150]
        held <- nub <$> vectorOf count genQuad
        pure (zip held [1 ..])
    matches (a, b, c, d) (a', b', c', d') = and (zipWith fits [a, b, c, d] [a', b', c', d'])
    fits :: Axis -> Axis -> Bool
    fits asked held = asked == Wild || asked == held

-- | The index of these entries that gives each base these parts.
indexBy :: [bp -> ElementKey] -> H.HashMap bp p -> AxisIndex bp
indexBy parts entries = AxisIndex divide (map (bucketsAt divided) [0 ..])
  where
    divide key = map ($ key) parts
    divided = reverse $ H.foldlWithKey' (\found key _ -> (key, divide key) : found) [] entries

-- | None of these observers need the index, even to inspect the list spine.
testUnusedIndex :: IO ()
testUnusedIndex = do
    let message = "query forced a poisoned index"
        poisoned = I.Liner quadEntries (error message) :: QuadLedger
        check description query projected net = do
            assertEqual (description ++ " (proj)") projected (norm (proj query poisoned))
            assertEqual (description ++ " (projNetNorm)") net (projNetNorm query poisoned)
    check "empty query leaves the index lazy" [] 0 0
    check "concrete query leaves the index lazy" [Not :< quadKey 1] 13 13
    check "concrete base and HatNot leave the index lazy" [HatNot :< quadKey 1] 15 11
    check "all wildcard axes leave the index lazy" [HatNot :< wildcard] 35 31
    check "multiple queries without indexed axes leave the index lazy"
        [HatNot :< quadKey 1, Not :< wildcard] 35 31
    assertEqual "rnf leaves the index lazy" () (rnf poisoned)
    assertEqual "Eq leaves the index lazy" True (poisoned == quadLedger)
    assertEqual "compare leaves the index lazy" EQ (compare poisoned quadLedger)
    assertEqual "show leaves the index lazy" (show quadLedger) (show poisoned)
    assertEqual "Binary.put leaves the index lazy"
        (Put.runPut (Binary.put quadLedger)) (Put.runPut (Binary.put poisoned))
    let wildcardQuery = [Not :< (Exactly 1, Wild, Wild, Exactly 1)]
    assertEqual "a wildcard query with concrete axes uses its real index" 13
        (projNetNorm wildcardQuery quadLedger)
    demanded <- try (evaluate (projNetNorm wildcardQuery poisoned))
        :: IO (Either ErrorCall Double)
    assertEqual "a wildcard query with concrete axes demands the index" True $
        either (isInfixOf message . displayException) (const False) demanded

-- | Every wildcard is nested inside a tuple. The concrete halves of the
-- tuples still constrain the match.
testNestedWildcard :: IO ()
testNestedWildcard = do
    let source = fromList
            [ 11 .@ (Not :< ((Exactly 1, Exactly 2), (Exactly 4, Exactly 5)))
            , 17 .@ (Not :< ((Exactly 3, Exactly 2), (Exactly 4, Exactly 5)))
            ] :: Alg Double (HatBase ((Axis, Axis), (Axis, Axis)))
        poisoned = I.Liner (I._realg source) (error "nested wildcard demanded the index")
        scanQuery = [Not :< ((Exactly 1, Wild), (Exactly 4, Wild))]
        indexedQuery = [Not :< ((Exactly 1, Wild), (Exactly 4, Exactly 5))]
    assertEqual "proj with an inner wildcard scans and still matches the base"
        11 (norm (proj scanQuery poisoned))
    assertEqual "projNetNorm with an inner wildcard scans and still matches the base"
        11 (projNetNorm scanQuery poisoned)
    assertEqual "proj checks the nested component of each indexed candidate"
        11 (norm (proj indexedQuery source))
    assertEqual "projNetNorm checks the nested component of each indexed candidate"
        11 (projNetNorm indexedQuery source)

-- | The previous index inserted matches in the order of the source map's
-- left fold. Equal hashes make that insertion order visible in the result.
testIndexedCollisionOrder :: IO ()
testIndexedCollisionOrder = do
    let source = fromList
            [  7 .@ (Not :< (Exactly 1, Key 3))
            , 11 .@ (Not :< (Exactly 1, Key 1))
            , 17 .@ (Not :< (Exactly 2, Key 4))
            , 13 .@ (Not :< (Exactly 1, Key 2))
            ] :: Alg Double (HatBase (Axis, Colliding))
        query = [Not :< (Exactly 1, AnyKey)]
        select matches key@(axis, _) pair
            | axis == Exactly 1 = H.insert key pair matches
            | otherwise         = matches
        expected = H.foldlWithKey' select H.empty (I._realg source)
        actual = I._realg (proj query source)
        foldOrder = reverse . H.foldlWithKey' (\keys key _ -> key : keys) []
    assertEqual "indexed collision fixture selects three bases" 3 (H.size expected)
    assertEqual "indexed projection inserts colliding matches in source fold order"
        (foldOrder expected) (foldOrder actual)

-- | The same contents checks run with real cold and warm indices. Replacing
-- the source index as well makes accidental sharing observable even when the
-- transformation leaves the set of keys unchanged.
testRebuild :: IO ()
testRebuild =
    forM_ transformations $ \(description, source, operation, sourceCount) -> do
        let check state input = quickProp (description ++ " rebuilds its " ++ state) $
                once (checkIndex 2 (operation input))
            incorrectIndex = indexOf (repeat H.empty)
            stale = I.Liner (I._realg source) incorrectIndex :: QuadLedger
            poisoned = I.Liner (I._realg source) (error "operation used its source index")
                :: QuadLedger
        assertEqual (description ++ " source base count") sourceCount (H.size (I._realg source))
        check "index with a cold source" source
        _ <- evaluate (warm (I._axisIndex source))
        check "index with a warm source" source
        check "index with a poisoned source" poisoned
        _ <- evaluate (warm (I._axisIndex stale))
        check "index with an evaluated incorrect source index" stale
  where
    warm (AxisIndex _ maps) = rnf (take 4 maps)
    balanced = (5 .@ (Hat :< quadKey 3)) .+ (5 .@ (Not :< quadKey 3))
    -- A zero pair is reachable here only through the internal constructor.
    withZeroPair = I.linerFromMap $
        H.insert (quadKey 3) (I.NotOne 0) (I._realg (quadLedgerAt 60))
    transformations =
        [ (".^", quadLedgerAt 20, (.^), 2)
        , (".*", quadLedgerAt 25, (2 .*), 2)
        , ("bar", quadLedgerAt 30, bar, 2)
        , ("bar dropping a base", quadLedgerAt 40 .+ balanced, bar, 3)
        , ("compress", quadLedgerAt 50, compress, 2)
        , ("compress dropping a base", withZeroPair, compress, 3)
        ]

runTests :: IO ()
runTests = do
    testIndexContents
    testSelection
    testSkippedWildcardAxis
    testDivisions
    testUnusedIndex
    testNestedWildcard
    testIndexedCollisionOrder
    testRebuild
