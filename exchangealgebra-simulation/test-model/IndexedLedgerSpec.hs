{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- | Index, flow, and exact-journal laws for the ledger evaluator.
module IndexedLedgerSpec (indexedLedgerSpec) where

import Control.DeepSeq (NFData, force)
import Control.Exception (ErrorCall, evaluate)
import Control.Monad (forM_, replicateM, unless)
import Control.Parallel.Strategies (parListChunk, rdeepseq, using)
import GHC.Conc (getNumCapabilities)
import Data.Binary ( Binary(get, put)
                   , Get
                   , decode
                   , encode)
import qualified Data.Foldable as Foldable
import Data.Proxy (Proxy(Proxy))
import Data.Binary.Get (runGet)
import Data.Binary.Put (runPut)
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.HashMap.Strict as HashMap
import qualified Data.HashSet as HashSet
import Data.List ( groupBy
                 , inits
                 , isInfixOf
                 , nub
                 , sort
                 , sortOn )
import Data.Maybe (fromMaybe)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import Test.QuickCheck hiding (collect, label, sample, total)
import Test.Hspec ( Spec
                  , describe
                  , expectationFailure
                  , it
                  , shouldBe
                  , shouldThrow)

import ExchangeAlgebra.Algebra hiding (map, filter)
import ExchangeAlgebra.Algebra.Element (matchesQuery)
import ExchangeAlgebra.Accounting.Closing ( ClosingSide(..)
                                             , SettleRule
                                             , closingSide
                                             , retainedEarningsRule
                                             )
import qualified ExchangeAlgebra.Accounting.Closing as Settle
import ExchangeAlgebra.Simulation.Ledger.Indexed
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , Posted
                                       , Posting
                                       , entry
                                       , posted
                                       , postingAlg
                                       , sideHat
                                       )
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import qualified ExchangeAlgebra.Algebra.Internal as Raw (Alg(Single))
import qualified ExchangeAlgebra.Journal.Transfer.Rule as Carry
import qualified Oracle as LegacyLedger
import TreeCommitModel (roundRobin, treeSum)

-- | Three axes leave multiple bases in each partition component.
type TestBase = HatBase (AccountTitles, CountUnit, CountUnit)

-- | Coordinates without the posting side.
type TestPart = (AccountTitles, CountUnit, CountUnit)

-- | The first two coordinates identify a component.
type TestKey = (AccountTitles, CountUnit)

-- | Integer notes distinguish several postings in the same component.
type TestLedger = Ledger Int TestBase

-- | Fail a fixture immediately if the checked ledger operation fails.
requireLedger :: Either (LedgerError TestBase) TestLedger -> TestLedger
requireLedger result = case result of
    Right ledger -> ledger
    Left failure -> error ("indexed ledger fixture: " ++ show failure)

-- | Apply a carry in fixtures whose sums are within range.
carryOk :: (Int -> Bool) -> Int -> TestLedger -> TestLedger
carryOk selected note = requireLedger . carryBefore selected note

-- | Apply a settlement in fixtures whose sums are within range.
settleOk :: SettleRule -> (Int -> Bool) -> HashSet.HashSet TestPart
         -> Int -> TestLedger -> TestLedger
settleOk rule selected parts note = requireLedger
    . settle rule
             selected
             parts
             note

-- | A local axis with an NFData instance for the populated Liner fixture.
data Tiny
    = First
    | Second
    | Any
    deriving (Eq, Ord, Show, Enum, Generic)

instance Hashable Tiny where
    hashWithSalt salt = hashWithSalt salt . fromEnum

instance NFData Tiny

instance Element Tiny where
    wildcard = Any

-- | This independent base gives the NFData fixture fully strict axes.
type ForceBase = HatBase (Tiny, Tiny, Tiny)

instance Partition ForceBase where
    type PartKey ForceBase = (Tiny, Tiny)
    partKey _ (first, second, _) = (first, second)
    type Group ForceBase = Tiny
    groupOf _ = fst

instance Partition TestBase where
    type PartKey TestBase = TestKey
    partKey _ (title, unit, _) = (title, unit)
    type Group TestBase = AccountTitles
    groupOf _ = fst

-- | Settlement fixtures use the same three-axis base as the index laws.
instance ExBaseClass TestBase where
    getAccountTitle (_ :< (title, _, _)) = title
    setAccountTitle (side :< (_, unit, axis)) title = side :< (title, unit, axis)

-- | Each input posting may have several entries and a distinct note.
data LedgerCase = LedgerCase [(Int, [(PostSide, Double, TestPart)])] TestBase
    deriving (Show)

-- | Reject a malformed fixed or generated test amount immediately.
checked :: Double -> Posted Double
checked value = case posted value of
    Right result -> result
    Left failure -> error ("invalid ledger test amount: " ++ show failure)

-- | Combine checked entries through the posting monoid.
makePosting :: [(PostSide, Double, TestPart)] -> Posting Double TestBase
makePosting = foldMap (\(side, value, part) -> entry side (checked value) part)

-- | Post each generated record in list order.
build :: LedgerCase -> TestLedger
build (LedgerCase records _) = foldl step emptyLedger records
  where
    step ledger (note, entries) = post note (makePosting entries) ledger

-- | Include stored wildcards in every coordinate axis.
genPart :: Gen TestPart
genPart = (,,) <$> elements [Cash, Products, Sales, wildcard]
                  <*> elements [Yen, Amount, Dollar, wildcard]
                  <*> elements [Yen, Amount, Dollar, wildcard]

-- | Independently sample the three query hats.
genQuery :: Gen TestBase
genQuery = (:<) <$> elements [Hat, Not, HatNot] <*> genPart

-- | Generate several notes and posting lists, including empty lists.
genCaseWith :: Gen Double -> Gen LedgerCase
genCaseWith genValue = do
    count <- chooseInt (0, 12)
    records <- vectorOf count $ do
        note <- chooseInt (0, 3)
        entryCount <- chooseInt (0, 5)
        entries <- vectorOf entryCount $ do
            side <- elements [HatSide, NotSide]
            value <- genValue
            part <- genPart
            pure (side, value, part)
        pure (note, entries)
    LedgerCase records <$> genQuery

-- | Integer inputs include values near 2^50; IX-1 applies below 2^53.
genIntegerCase :: Gen LedgerCase
genIntegerCase = genCaseWith $ frequency
    [ (8, fromIntegral <$> chooseInt (0, 1000))
    , (2, fromIntegral <$> chooseInteger (2 ^ (50 :: Int) - 1000, 2 ^ (50 :: Int) + 1000))
    ]

-- | Mix ordinary integer cases with a fresh base whose positive postings cancel.
-- At most 60 generated entries leave a free base among the 64 possible coordinates.
genComponentCase :: Gen LedgerCase
genComponentCase = frequency [(1, genIntegerCase), (1, cancellationCase)]
  where
    -- A base absent from the other records makes the injected pair exactly zero.
    cancellationCase :: Gen LedgerCase
    cancellationCase = do
        LedgerCase records query <- genIntegerCase

        let occupied = [part | (_, entries) <- records, (_, _, part) <- entries]

        part   <- genPart `suchThat` (`notElem` occupied)
        amount <- fromIntegral <$> chooseInt (1, 1000)

        pure $ LedgerCase (records ++ [(1, [(NotSide, amount, part)]),
                                      (2, [(HatSide, amount, part)])]) query

-- | Decimal fractions and a large value expose floating-point order.
genFractionalCase :: Gen LedgerCase
genFractionalCase = genCaseWith $ elements
    [0, 0.1, 0.2, 0.3, 0.5, 1, 1.25, 2.5, 1000000000000000]

-- | Enumerate the scalar sequence in exactly the order used by post.
scalars :: LedgerCase -> [(Int, PostSide, Double, TestPart)]
scalars (LedgerCase records _) = concatMap expand records
  where
    -- Recover the scalar fold order used by the implementation.
    expand (note, entries) = reverse $ foldEntries collect [] (postingAlg (makePosting entries))
      where
        collect previous value postingBase =
            (note, concreteSide (hat postingBase), value, base postingBase) : previous
        concreteSide Hat = HatSide
        concreteSide Not = NotSide
        concreteSide HatNot = error "scalars: Posting concrete-side invariant violated"

-- | Project one base part to its component key.
keyOf :: TestPart -> TestKey
keyOf (title, unit, _) = (title, unit)

-- | Give a scalar its Not-minus-Hat sign without aggregating it.
signedScalar :: PostSide -> Double -> Double
signedScalar NotSide value = value
signedScalar HatSide value = negate value

-- | Read an exact net from all journal components.
exactAt :: TestPart -> Journal.Journal Int Double TestBase -> Double
exactAt = exactAtWith Just

-- | Read an exact net using an explicit component selection.
exactAtWith :: (TestPart -> Maybe TestPart)
            -> TestPart -> Journal.Journal Int Double TestBase
            -> Double
exactAtWith select part source = Map.findWithDefault 0 part
    (balanceMapBy select (Journal.toAlg source))

-- | Compute n*u*sum(abs input), u=2^-53, without rounding the test bound.
errorBound :: [Double] -> Rational
errorBound values = fromIntegral (length values) / (2 ^ (53 :: Int))
                  * sum (map toRational values)

-- | Compare one sequential index value with the E1 bound.
nearExact :: [Double] -> Double -> Double -> Bool
nearExact values actual expected =
    not (isNaN actual || isInfinite actual)
    && abs (toRational actual - toRational expected) <= errorBound values

-- | IX-1: bounded integer postings have exact signed addition per base.
propIntegerNet :: Property
propIntegerNet = forAll genIntegerCase $ \sample@(LedgerCase records _) ->
    forAll genPart $ \part ->
        forAll (chooseInt (0, 3)) $ \note ->
            forAll (listOf $ (,,) <$> elements [HatSide, NotSide]
                                  <*> frequency
                                      [ (8, fromIntegral <$> chooseInt (0, 1000))
                                      , (2, fromIntegral <$> chooseInteger
                                          (2 ^ (50 :: Int) - 1000, 2 ^ (50 :: Int) + 1000)) ]
                                  <*> genPart) $ \entries ->
                let ledger = build sample
                    next = post note (makePosting entries) ledger
                    delta = sum [signedScalar side value
                                | (side, value, item) <- entries, item == part]
                    bounded = sum [value | (_, _, value, _) <- scalars sample]
                            + sum [value | (_, value, _) <- entries] < 2 ^ (53 :: Int)
                in bounded ==> counterexample (show (records, part, entries)) $
                    netAt next part == netAt ledger part + Signed delta

-- | The same generated records can be appended one at a time or in groups.
type AppendCase = TestLedger -> LedgerCase -> Gen TestLedger

-- | Append each record with its own 'post'.
appendPosts :: AppendCase
appendPosts initial (LedgerCase records _) = pure $ Foldable.foldl' step initial records
  where
    step :: TestLedger -> (Int, [(PostSide, Double, TestPart)]) -> TestLedger
    step book (note, rows) = post note (makePosting rows) book

-- | Sort stably by note so each note receives one commit, preserving its posting order.
appendGroups :: AppendCase
appendGroups initial sample = do
    batches <- groupedNotes sample
    pure (Foldable.foldl' apply initial batches)
  where
    apply :: TestLedger -> (Int, Int, [Posting Double TestBase]) -> TestLedger
    apply book (note, groups, postings) = postGroups groups note postings book

-- | Collect the postings of each note and draw a number of groups for them, up to one more than
-- the postings can fill.
groupedNotes :: LedgerCase -> Gen [(Int, Int, [Posting Double TestBase])]
groupedNotes (LedgerCase records _) = traverse batch runs
  where
    runs :: [[(Int, Rows)]]
    runs = groupBy (\a b -> fst a == fst b) (sortOn fst records)

    batch :: [(Int, Rows)] -> Gen (Int, Int, [Posting Double TestBase])
    batch [] = pure (0, 1, [])
    batch items@((note, _) : _) = do
        groups <- chooseInt (1, length items + 1)
        pure (note, groups, map (makePosting . snd) items)

-- | Exercise trees with at least three leaves in the same generator as the error bounds.
propBatchCoverage :: Property
propBatchCoverage = checkCoverage $ forAll genFractionalCase $ \sample ->
    forAllBlind (groupedNotes sample) $ \batches ->
        cover 20 (any hasTree batches) "three or more groups in one commit" True
  where
    hasTree :: (Int, Int, [Posting Double TestBase]) -> Bool
    hasTree (_, groups, postings) = min groups (length postings) >= 3

-- | IX-2: both addition orders stay within E1 of the exact journal net.
propExactNet :: AppendCase -> Property
propExactNet append = forAll genFractionalCase $ \sample ->
    forAllBlind (append emptyLedger sample) $ \ledger ->
    let parts :: [TestPart]
        parts = Set.toList $ Set.fromList [part | (_, _, _, part) <- scalars sample]

        agrees :: TestPart -> Property
        agrees part =
                let expected = exactAt part (journal ledger)
                    values = [value | (_, _, value, item) <- scalars sample, item == part]
                in counterexample (show (part, values, netAt ledger part, expected)) $
                    nearExact values (getSigned (netAt ledger part)) expected
    in conjoin (map agrees parts)

-- | IX-3: components partition posted bases until carryover drops zero balances.
-- An all-wildcard query returns the same stored bases and balance bits.
propComponents :: Property
propComponents = checkCoverage $ forAll genComponentCase $ \sample ->
    let before = build sample
        after  = carryOk (< 2) 7 before

        parts :: Set.Set TestPart
        parts = Set.fromList [part | (_, _, _, part) <- scalars sample]

        -- Carry filters the domain using sequential balances, not journal recomputation.
        retained :: Set.Set TestPart
        retained = Set.filter ((/= 0) . netAt before) parts

        keys :: [TestKey]
        keys = Set.toList (Set.map keyOf parts)

        -- Check each partition against its expected domain and exact net readout.
        check :: TestLedger -> Set.Set TestPart -> Bool
        check ledger expected = actual == expected && disjoint && values && queriesAgree
          where
            members :: TestKey -> Set.Set TestPart
            members = Set.fromList . HashMap.keys . component ledger

            actual = Set.unions (map members keys)

            disjoint = and [left == right || Set.disjoint (members left) (members right)
                           | left <- keys, right <- keys]

            values = and [value == netAt ledger part
                         | key <- keys, (part, value) <- HashMap.toList (component ledger key)]

            queriesAgree = all agrees keys

            agrees :: TestKey -> Bool
            agrees key = sort [(part, balanceBits value)
                              | (part, value) <- HashMap.toList (component ledger key)]
                      == [(part, balanceBits value)
                         | (part, value) <- queryIn ledger key wildcardQuery]

        wildcardQuery :: TestBase
        wildcardQuery = merge HatNot (wildcard :: TestPart)

        balanceBits :: Signed -> Word64
        balanceBits = castDoubleToWord64 . getSigned
    in cover 30 (Set.size retained < Set.size parts) "zero balance before carry"
     $ counterexample (show sample)
     $ conjoin [counterexample "before carry" (check before parts)
               , counterexample "after carry" (check after retained)]

-- | IX-3/IX-1/IX-10: cancellation remains selectable before carry, then reposting
-- restores the dropped base with exact bounded integer addition and group membership.
propSettledReposting :: Property
propSettledReposting = forAll genPart $ \part ->
    forAll (chooseInt (1, 1000)) $ \amount ->
        forAll (chooseInt (1, 1000)) $ \nextAmount ->
            forAll (elements [NotSide, HatSide]) $ \side ->
                let key   = keyOf part
                    group = fst key

                    value :: Double
                    value = fromIntegral amount

                    nextValue :: Double
                    nextValue = fromIntegral nextAmount

                    -- Separate notes model cancellation in the current period.
                    cancelled :: TestLedger
                    cancelled = post 2 (makePosting [(HatSide, value, part)])
                              $ post 1 (makePosting [(NotSide, value, part)]) emptyLedger

                    carried = carryOk (const True) 3 cancelled
                    later   = post 4 (makePosting [(side, nextValue, part)]) carried
                in counterexample (show (part, amount, nextAmount, side)) $ conjoin
                    [ HashMap.lookup part (component cancelled key) === Just 0
                    , property (HashMap.null (component carried key))
                    , castDoubleToWord64 (getSigned (netAt cancelled part))
                      === castDoubleToWord64 (getSigned (netAt carried part))
                    , HashMap.lookup part (component later key) === Just (netAt later part)
                    , netAt later part === netAt carried part + Signed (signedScalar side nextValue)
                    , componentsOf carried group === componentsOf cancelled group
                    , componentsOf later group === componentsOf cancelled group
                    ]

-- | Observe each note's posting multiset, ignoring notes with no entries.
sameJournal :: Journal.Journal Int Double TestBase
            -> Journal.Journal Int Double TestBase -> Bool
sameJournal left right = observations left == observations right
  where
    -- Ignore empty note buckets when comparing posting multisets.
    observations = HashMap.filter (not . null) . HashMap.map toASCList . Journal.toMap

-- | Sequential flow accumulation deliberately uses old + new.
expectedFlow :: LedgerCase
             -> Int
             -> TestKey
             -> PostSide
             -> TestBase
             -> Map.Map TestPart Double
expectedFlow sample note key side query = foldl add Map.empty (scalars sample)
  where
    -- Only selected note, component, side, and query matches contribute.
    add totals (entryNote, entrySide, value, part)
        | entryNote == note && entrySide == side && keyOf part == key
          && ignoreWildcard part (base query) == part =
            Map.alter (Just . maybe value (+ value)) part totals
        | otherwise = totals

-- | The two gross sides are accumulated separately in posting order.
expectedSides :: LedgerCase -> TestKey -> Map.Map TestPart (Double, Double)
expectedSides sample key = foldl add Map.empty (scalars sample)
  where
    -- Each posting advances exactly one gross side in source order.
    add totals (_, side, value, part)
        | keyOf part == key = Map.alter (Just . advance . maybe (0, 0) id) part totals
        | otherwise = totals
      where
        advance (notTotal, hatTotal) = case side of
            NotSide -> (notTotal + value, hatTotal)
            HatSide -> (notTotal, hatTotal + value)

-- | IX-4: note/side flow has the same scalar addition order as foldEntries.
propFlows :: Property
propFlows = forAll genFractionalCase $ \sample@(LedgerCase _ query) ->
    let ledger = build sample
        keys = Set.toList $ Set.fromList [keyOf part | (_, _, _, part) <- scalars sample]
        check note key side =
            let expected = expectedFlow sample note key side query
                actual = flowIn ledger note key side query
            in counterexample (show (note, key, side, query, expected, actual))
                (actual == Map.toAscList expected)
        checkSides key =
            let expected = expectedSides sample key
                actual = Map.fromList (HashMap.toList (sidesIn ledger key))
            in counterexample (show (key, expected, actual)) (actual == expected)
        cleared = clearFlows ledger
        clearCheck = all (\note -> all (\key -> all (\side ->
            null (flowIn cleared note key side query)) [HatSide, NotSide]) keys) [0..3]
        reposted = post 1 (makePosting [(NotSide, 0.3, (Cash, Yen, Amount))]) cleared
        fresh = expectedFlow (LedgerCase [(1, [(NotSide, 0.3, (Cash, Yen, Amount))])] query)
                             1 (Cash, Yen) NotSide query
    in conjoin [conjoin [check note key side | note <- [0..3], key <- keys,
                                              side <- [HatSide, NotSide]],
                conjoin (map checkSides keys),
                property clearCheck,
                property (sameJournal (journal ledger) (journal cleared)),
                property (all (\part -> netAt ledger part == netAt cleared part)
                              [part | (_, _, _, part) <- scalars sample]),
                property (all (\key -> sidesIn ledger key == sidesIn cleared key) keys),
                property (all (\key -> component ledger key == component cleared key) keys),
                property (all (\group -> componentsOf ledger group
                                       == componentsOf cleared group)
                              [Cash, Products, Sales, wildcard]),
                property (flowIn reposted 1 (Cash, Yen) NotSide query
                          == Map.toAscList fresh)]

-- | IX-8b: query index agrees with exact projection within E1 per base.
propQuery :: AppendCase -> Property
propQuery append = forAll genFractionalCase $ \sample@(LedgerCase _ query) ->
    forAllBlind (append emptyLedger sample) $ \ledger ->
    let keys :: [TestKey]
        keys = keyOf (base query) : Set.toList stored

        stored :: Set.Set TestKey
        stored = Set.fromList [keyOf part | (_, _, _, part) <- scalars sample]
    in forAll (elements keys) $ \key ->
        let selected = [part | (_, _, _, part) <- scalars sample,
                               keyOf part == key,
                               ignoreWildcard part (base query) == part]
            projected = Journal.projWithBase
                [merge HatNot (base query)] (journal ledger)
            actualList = queryIn ledger key query
            actual = Map.fromList actualList
            expectedParts = Set.fromList selected

            selectPart :: TestPart -> Maybe TestPart
            selectPart part
                | keyOf part == key = Just part
                | otherwise = Nothing
            check :: TestPart -> Property
            check part =
                    let expected = exactAtWith selectPart part projected
                        values = [value | (_, _, value, item) <- scalars sample, item == part]
                    in counterexample (show (part, actual, expected)) $
                        maybe False (\observed ->
                            nearExact values (getSigned observed) expected)
                            (Map.lookup part actual)
        in counterexample (show (sample, key)) $
            actualList == Map.toAscList actual
            && Set.fromList (Map.keys actual) == expectedParts
            .&&. conjoin (map check (Set.toList expectedParts))

-- | The journal contains the multiset of raw scalar entries under each note.
propJournal :: Property
propJournal = forAll genFractionalCase $ \sample@(LedgerCase records _) ->
    let observed = journal (build sample)
        oracle = foldMap (\(note, entries) -> fromList (map raw entries) Journal..| note)
                         records
        raw (side, value, part) =
            value .@ merge (sideHat side) part
    in counterexample (show sample) (sameJournal observed oracle)

-- | Mix posting widths under one note, with one posting under another note at a random
-- place. Positive, distinct amounts expose any reordering within a note, base, and side,
-- even within one posting.
genMixedPostings :: Gen [(Int, [(PostSide, Double, TestPart)])]
genMixedPostings = do
    narrow <- chooseInt (2, 3)
    small  <- chooseInt (7, 8)
    large  <- chooseInt (9, 10)
    wide   <- chooseInt (20, 40)
    offset <- chooseInt (1, 1000)

    let shared :: TestPart
        shared = (Cash, Yen, wildcard)

        widths :: [(Int, Int)]
        widths = [(1, 1), (1, narrow), (1, small), (1, large), (1, wide), (2, narrow)]

        generatePosting :: (Int, (Int, Int)) -> Gen (Int, [(PostSide, Double, TestPart)])
        generatePosting (start, (note, width)) = do
            let fixed :: [(PostSide, TestPart)]
                fixed
                    | width >= 20 = [(NotSide, shared), (NotSide, shared), (HatSide, shared)]
                    | otherwise   = [(NotSide, shared)]

            rest <- vectorOf (width - length fixed) $
                (,) <$> elements [HatSide, NotSide] <*> genPart
            let entries :: [(PostSide, Double, TestPart)]
                entries = [ (side, fromIntegral value, part)
                          | (value, (side, part)) <- zip [start..] (fixed ++ rest)
                          ]
            pure (note, entries)

    groups <- mapM generatePosting (zip [offset, offset + 40..] widths)
    shuffle groups

-- | Check the input independently of the ledger and its internal representations.
hasMixedPostings :: [(Int, [(PostSide, Double, TestPart)])] -> Bool
hasMixedPostings records =
    1 `elem` widths
    && any (\width -> width >= 2 && width <= 3) widths
    && any (\width -> width >= 7 && width <= 8) widths
    && any (\width -> width >= 9 && width <= 10) widths
    && any (>= 20) widths
    && any repeats parts
    && any (\part -> length (filter (elem part) parts) >= 2) (concat parts)
    && all (`elem` sides) [HatSide, NotSide]
    && any hasWildcard (concat parts)
  where
    postings :: [[(PostSide, Double, TestPart)]]
    postings = [entries | (1, entries) <- records]

    widths :: [Int]
    widths = map length postings

    parts :: [[TestPart]]
    parts = [[part | (_, _, part) <- entries] | entries <- postings]

    repeats :: [TestPart] -> Bool
    repeats keys = Set.size (Set.fromList keys) < length keys

    sides :: [PostSide]
    sides = [side | entries <- postings, (side, _, _) <- entries]

    hasWildcard :: TestPart -> Bool
    hasWildcard (account, first, second) =
        account == wildcard || first == wildcard || second == wildcard

-- | Definition 5: every prefix preserves the exact value sequence for each
-- note, base, and side. Build the oracle from the input rows alone.
propMixedPostings :: Property
propMixedPostings = forAll genMixedPostings $ \records ->
    counterexample "missing mixed posting coverage" (hasMixedPostings records)
    .&&. conjoin (map checkPrefix (inits records))
  where
    checkPrefix :: [(Int, [(PostSide, Double, TestPart)])] -> Property
    checkPrefix prefix =
        let expected :: Map.Map (Int, TestPart, Hat) [Double]
            expected = Map.fromListWith (flip (++))
                [ ((note, part, sideHat side), [value])
                | (note, entries) <- prefix
                , (side, value, part) <- entries
                ]

            book :: TestLedger
            book = foldl record emptyLedger prefix

            byNote :: HashMap.HashMap Int (Alg Double TestBase)
            byNote = Journal.toMap (journal book)

            actual :: Map.Map (Int, TestPart, Hat) [Double]
            actual = Map.fromListWith (flip (++))
                [ ((note, part, side), [value])
                | (note, algebra) <- HashMap.toList byNote
                , value :@ (side :< part) <- toList algebra
                ]

            context :: String
            context = "prefix length " ++ show (length prefix)
        in counterexample context (actual === expected)

    record :: TestLedger -> (Int, [(PostSide, Double, TestPart)]) -> TestLedger
    record book (note, entries) = post note (makePosting entries) book

-- | IX-10: only posted components are listed, sorted within their group.
propGroup :: Property
propGroup = forAll genIntegerCase $ \sample ->
    let ledger = build sample
        keys = Set.toList $ Set.fromList [keyOf part | (_, _, _, part) <- scalars sample]
        groups = [Cash, Products, Sales, wildcard]
    in counterexample (show sample) $ all (\group ->
        componentsOf ledger group == sort [key | key <- keys, fst key == group]) groups

-- | Report a fixed assertion failure through the executable's exit status.
assertTest :: String -> Bool -> IO ()
assertTest label success = unless success $
    expectationFailure ("indexed ledger: " ++ label)

-- | Run 200 generated cases and fail the executable on a counterexample.
quickProperty :: Testable property => String -> property -> IO ()
quickProperty label proposition = do
    result <- quickCheckWithResult stdArgs { maxSuccess = 200, chatty = False } proposition
    unless (isSuccess result) $
        expectationFailure ("indexed ledger: " ++ label ++ ": " ++ output result)

-- | Fixed cases pin wildcard direction, empty and zero-only postings, and clear.
testRegressions :: IO ()
testRegressions = do
    let wild = (Cash, Yen, wildcard)
        concrete = (Cash, Yen, Amount)
        key = (Cash, Yen)
        query side part = side :< part
        empty = emptyLedger :: TestLedger
        ledger = post 1 (makePosting [(NotSide, 2, wild), (HatSide, 2, concrete)]) empty
        zeroOnly = post 1 (makePosting [(NotSide, 0, concrete)]) empty
    assertTest "stored wildcard is a value" $
        queryIn ledger key (query HatNot concrete) == [(concrete, Signed (-2))]
    assertTest "query wildcard selects stored wildcard" $
        Map.fromList (queryIn ledger key (query HatNot wild))
            == Map.fromList [(wild, Signed 2), (concrete, Signed (-2))]
    assertTest "query hat is ignored" $
        all (\side -> queryIn ledger key (query side wild)
                   == queryIn ledger key (query HatNot wild)) [Hat, Not]
    assertTest "flow stored wildcard is a value" $
        null (flowIn ledger 1 key NotSide (query HatNot concrete))
        && flowIn ledger 1 key NotSide (query HatNot wild) == [(wild, 2)]
    assertTest "flow query hat is ignored" $
        all (\side -> flowIn ledger 1 key NotSide (query side wild)
                   == flowIn ledger 1 key NotSide (query HatNot wild)) [Hat, Not]
    assertTest "absent and empty components" $
        HashMap.null (component empty key) && null (componentsOf empty Cash)
        && null (queryIn empty key (query HatNot wild))
        && netAt empty concrete == Signed 0
        && netAt ledger (Products, Yen, Amount) == Signed 0
        && HashMap.null (sidesIn ledger (Products, Yen))
        && null (flowIn ledger 99 key NotSide (query HatNot wild))
    assertTest "zero-only posting is not indexed" $
        HashMap.null (component zeroOnly key) && null (componentsOf zeroOnly Cash)
        && null (flowIn zeroOnly 1 key NotSide (query HatNot concrete))
    let cancelled = post 1 (makePosting [(NotSide, 0.1, concrete),
                                          (HatSide, 0.1, concrete)]) empty
    assertTest "cancelled component remains listed" $
        componentsOf cancelled Cash == [key]
        && HashMap.member concrete (component cancelled key)
    let ordered = post 1 (makePosting [(NotSide, 1e16, concrete),
                                        (NotSide, 1, concrete),
                                        (NotSide, 1, concrete)]) empty
        observed = Map.fromList (flowIn ordered 1 key NotSide (query HatNot concrete))
        oracle = foldEntries (\sumSoFar value _ -> sumSoFar + value) 0
                    (postingAlg (makePosting [(NotSide, 1e16, concrete),
                                         (NotSide, 1, concrete),
                                         (NotSide, 1, concrete)]))
    assertTest "flow uses foldEntries scalar order" (observed == Map.singleton concrete oracle)
    let mixed = makePosting [(NotSide, 1e16, concrete), (NotSide, 1, concrete),
                             (HatSide, 1e16, concrete), (HatSide, 0.3, concrete)]
        initial = post 1 (makePosting [(NotSide, 0.2, concrete)]) empty
        accumulated = post 1 mixed initial
        netStep total value postingBase = case hat postingBase of
            Not -> total + value
            Hat -> total - value
            HatNot -> error "netStep: Posting concrete-side invariant violated"
        sequentialNet = foldEntries netStep 0.2 (postingAlg mixed)
    assertTest "net uses each scalar in foldEntries order" $
        getSigned (netAt accumulated concrete) == sequentialNet
    let large = 2 ^ (53 :: Int)
        rounded = post 3 (makePosting [(HatSide, large, concrete)]) $
            post 2 (makePosting [(NotSide, 1, concrete)]) $
            post 1 (makePosting [(NotSide, large, concrete)]) empty
    assertTest "sequential net differs from exact cancellation within E1" $
        getSigned (netAt rounded concrete) == 0
        && exactAt concrete (journal rounded) == 1
        && nearExact [large, 1, large] (getSigned (netAt rounded concrete)) 1

-- | Forcing a populated Liner also forces the ledger indexes and key list.
testNFData :: IO ()
testNFData = do
    let forcePosting :: [(PostSide, Double, (Tiny, Tiny, Tiny))]
                     -> Posting Double ForceBase
        forcePosting = foldMap (\(side, value, part) ->
            entry side (checked value) part)
        ledger = post 1 (forcePosting
            [(NotSide, 2, (First, First, Second)),
             (HatSide, 1, (First, First, First)),
             (NotSide, 3, (Second, First, First))]) emptyLedger
            :: Ledger Int ForceBase
    forced <- evaluate (force ledger)
    assertTest "NFData Liner fixture" $
        length (componentsOf forced First) == 1
        && length (componentsOf forced Second) == 1

-- | Decode without access to the private ledger constructor.
roundTrip :: TestLedger -> TestLedger
roundTrip = decode . encode

-- | Observe every fixture index with IEEE bits, including signed zeros.
indexBits :: TestLedger -> Bytes.ByteString
indexBits ledger = encode (nets, sides, flows, groups)
  where
    -- Enumerate every group used by the fixed and generated fixtures.
    titles = [Cash, Products, Sales, SalesCost, RetainedEarnings, NetIncome, wildcard]
    -- Preserve the indexed component order within those groups.
    keys = concatMap (componentsOf ledger) titles
    query = HatNot :< (wildcard, wildcard, wildcard) :: TestBase
    ordered = Map.toAscList . Map.fromList . HashMap.toList
    bits = castDoubleToWord64
    -- Encode all index views independently of the ledger's Binary instance.
    nets = [(key, [(part, bits (getSigned value))
                  | (part, value) <- ordered (component ledger key)]) | key <- keys]
    sides = [(key, [(part, (bits nots, bits hats))
                   | (part, (nots, hats)) <- ordered (sidesIn ledger key)]) | key <- keys]
    flows = [(note, key, side, [(part, bits value)
                             | (part, value) <- flowIn ledger note key side query])
            | note <- [0..9], key <- keys, side <- [NotSide, HatSide]]
    groups = [(title, componentsOf ledger title) | title <- titles]

-- | Sum stored entries as rationals, keeping both sides before any rounding.
rationalSides :: Journal.Journal Int Double TestBase -> Map.Map TestPart (Rational, Rational)
rationalSides = foldEntries add Map.empty . Journal.toAlg
  where
    -- Keep the two sides distinct before any subtraction or rounding.
    add totals value postingBase = Map.insertWith combine (base postingBase) pair totals
      where
        pair = case hat postingBase of
            Not -> (toRational value, 0)
            Hat -> (0, toRational value)
            HatNot -> error "rationalSides: concrete-side invariant violated"
    -- Add exact contributions for a repeated base.
    combine (nots, hats) (oldNots, oldHats) = (nots + oldNots, hats + oldHats)

-- | Read the mathematical balance without rounding the oracle.
rationalNet :: TestPart -> Journal.Journal Int Double TestBase -> Rational
rationalNet part recorded = uncurry (-) (Map.findWithDefault (0, 0) part (rationalSides recorded))

-- | Independent one-rounding carry oracle built from rational entry sums.
carryOracle :: (Int -> Bool) -> Int -> TestLedger -> Journal.Journal Int Double TestBase
carryOracle expired note ledger = retained <> carried
  where
    original = journal ledger
    -- Retain unselected entries with their original notes and sides.
    retained = Journal.filterWithNote (\key _ -> not (expired key)) original
    old = Journal.filterWithNote (\key _ -> expired key) original
    -- Round one signed net for each expired base.
    carried = Map.foldlWithKey' append mempty (rationalSides old)
    append recorded part (nots, hats)
        | amount == 0 = recorded
        | amount > 0 = recorded <> ((fromRational amount .@ merge Not part) Journal..| note)
        | otherwise = recorded <> ((fromRational (negate amount) .@ merge Hat part) Journal..| note)
      where
        amount = nots - hats

-- | Exact size of the single rounding allowed for an expired base balance.
carryRounding :: (Int -> Bool) -> TestPart -> TestLedger -> Rational
carryRounding expired part ledger = abs (toRational rounded - exact)
  where
    -- Compare the exact expired net with its single Double rounding.
    exact = rationalNet part (Journal.filterWithNote (\note _ -> expired note) (journal ledger))
    rounded = fromRational exact :: Double

-- | Compare side totals with exact current entries rounded once per side.
exactSidesMatch :: TestLedger -> TestKey -> Bool
exactSidesMatch ledger key = observed == expected
  where
    pairBits (nots, hats) = (castDoubleToWord64 nots, castDoubleToWord64 hats)
    -- Observe the current side index without changing its floating-point bits.
    observed = Map.map pairBits (Map.fromList (HashMap.toList (sidesIn ledger key)))
    -- Round each exact journal-side sum only once.
    expected = Map.map (pairBits . roundPair) $
        Map.filterWithKey (\part _ -> keyOf part == key) (rationalSides (journal ledger))
    roundPair (nots, hats) = (fromRational nots, fromRational hats)

-- | IX-3/IX-5/IX-9/IX-10: carry drops zero net bases, preserves net/flow bits
-- and group membership, and rebuilds all side components.
propCarry :: Property
propCarry = forAll genFractionalCase $ \sample ->
    forAll (chooseInt (0, 4)) $ \cutoff ->
        let before = build sample
            expired = (< cutoff)
            after = carryOk expired 7 before
            parts = Set.toList (Set.fromList [part | (_, _, _, part) <- scalars sample])
            keys = Set.toList (Set.fromList (map keyOf parts))
            query = HatNot :< (wildcard, wildcard, wildcard) :: TestBase
            netMatches part = castDoubleToWord64 (getSigned (netAt before part))
                            == castDoubleToWord64 (getSigned (netAt after part))
            balanceMatches part = abs (rationalNet part (journal after)
                                      - rationalNet part (journal before))
                                <= carryRounding expired part before
            sidesMatch key = exactSidesMatch after key
            flowMatches note key side =
                [(part, castDoubleToWord64 value)
                | (part, value) <- flowIn before note key side query]
                == [(part, castDoubleToWord64 value)
                   | (part, value) <- flowIn after note key side query]
        in counterexample (show (sample, cutoff)) $ conjoin
            [ property (sameJournal (journal after) (carryOracle expired 7 before))
            , property (all netMatches parts)
            , property (all (all (/= 0) . HashMap.elems . component after) keys)
            , property (all balanceMatches parts)
            , property (all sidesMatch keys)
            , property (and [flowMatches note key side
                            | note <- [0..7], key <- keys, side <- [NotSide, HatSide]])
            , property (all (\title -> componentsOf before title == componentsOf after title)
                            [Cash, Products, Sales, wildcard])
            , property (indexBits after == indexBits (roundTrip after))
            , property (sameJournal (journal after) (journal (roundTrip after)))
            ]

-- | IX-2 and IX-8b: interleave two carries with fractional postings. Compare
-- against original postings for E1 and the current journal for E1 + E2.
propCarrySequence :: AppendCase -> Property
propCarrySequence append = forAll genFractionalCase $ \sample@(LedgerCase records query) ->
    let (first, rest) = splitAt (length records `div` 3) records
        (second, third) = splitAt (length rest `div` 2) rest
        sequenceBooks :: Gen (TestLedger, TestLedger, TestLedger)
        sequenceBooks = do
            beforeFirst  <- append emptyLedger (LedgerCase first query)
            beforeSecond <- append (carryOk (< 2) 7 beforeFirst) (LedgerCase second query)
            final        <- append (carryOk (< 8) 8 beforeSecond) (LedgerCase third query)

            pure (beforeFirst, beforeSecond, final)
    in forAllBlind sequenceBooks $ \(beforeFirst, beforeSecond, final) ->
    let original = build sample
        parts = Set.toList $ Set.fromList [part | (_, _, _, part) <- scalars sample]

        check :: TestPart -> Property
        check part =
            let values = [value | (_, _, value, item) <- scalars sample, item == part]
                e1 = errorBound values
                e2 = carryRounding (< 2) part beforeFirst + carryRounding (< 8) part beforeSecond
                actual = toRational (getSigned (netAt final part))
                queryResult = lookup part (queryIn final (keyOf part) query)
                queryMatches = case queryResult of
                    Nothing    -> ignoreWildcard part (base query) /= part
                               || (not (HashMap.member part (component final (keyOf part)))
                                   && netAt final part == 0
                                   && abs (rationalNet part (journal final)) <= e1 + e2)
                    Just value ->
                        let observed = toRational (getSigned value)
                            projected = Journal.projWithBase [merge HatNot (base query)]
                                (journal final)
                            roundedMatches =
                                abs (observed - toRational (exactAt part projected)) <= e1 + e2
                        in abs (observed - rationalNet part (journal final)) <= e1 + e2
                           && roundedMatches
                exactOracle = abs (actual - toRational (exactAt part (journal original))) <= e1
            in counterexample (show (part, actual, e1, e2)) $ conjoin
                [ property (abs (actual - rationalNet part (journal original)) <= e1)
                , property exactOracle
                , property queryMatches
                ]
    in counterexample (show sample) (conjoin (map check parts))

-- | IX-6: all readouts and journal entries survive serialization before and
-- after carryover, including clearFlows and subsequent updates.
propLedgerBinary :: Property
propLedgerBinary = forAll genFractionalCase $ \sample ->
    forAllBlind (appendGroups emptyLedger sample) $ \grouped ->
    let original = build sample
        carried = carryOk (< 2) 7 original
        states = [original, carried, clearFlows carried, grouped]

        append :: TestLedger -> TestLedger
        append ledger = post 9 (makePosting [(NotSide, 0.1, (Cash, Yen, Amount))]) ledger

        check :: TestLedger -> Bool
        check ledger = indexBits ledger == indexBits (roundTrip ledger)
                    && sameJournal (journal ledger) (journal (roundTrip ledger))
                    && indexBits (append ledger) == indexBits (append (roundTrip ledger))
    in counterexample (show sample) $ property $
        all check states && encode grouped == encode (roundTrip grouped)

-- | Integer settlement inputs include both directions, ineligible accounts,
-- multiple notes, and distinct bases sharing the same destination.
genSettlement :: Gen LedgerCase
genSettlement = genSettlementWith (fromIntegral <$> chooseInt (0, 10000))

genSettlementFractional :: Gen LedgerCase
genSettlementFractional = genSettlementWith $ elements [0, 0.1, 0.2, 0.3, 1.25, 2.5]

genSettlementWith :: Gen Double -> Gen LedgerCase
genSettlementWith genValue = do
    count <- chooseInt (1, 30)
    records <- vectorOf count $ do
        note <- chooseInt (0, 3)
        side <- elements [NotSide, HatSide]
        value <- genValue
        title <- elements [Sales, SalesCost, Cash, RetainedEarnings, NetIncome]
        unit <- elements [Yen, Dollar]
        axis <- elements [Amount, Yen]
        pure (note, [(side, value, (title, unit, axis))])
    pure (LedgerCase records (HatNot :< (wildcard, wildcard, wildcard)))

-- | IX-11 compares generated entries, never differences of accumulated indexes.
-- Selected flows come from the pre-call snapshot, also when output note 1 is selected.
propSettle :: Property
propSettle = forAll genSettlement $ \sample@(LedgerCase _ query) ->
    forAll (sublistOf (Set.toList (Set.fromList [part | (_, _, _, part) <- scalars sample]))) $
        \requested -> forAll (shuffle requested) $ \permuted ->
            let before = build sample
                wanted = HashSet.fromList requested
                selected = odd
                after = settleOk retainedEarningsRule
                                 selected
                                 wanted
                                 1
                                 before
                other = settleOk retainedEarningsRule
                                 selected
                                 (HashSet.fromList permuted)
                                 1
                                 before
                -- Entry multisets distinguish additions even if the output note already exists.
                entries recorded = Map.fromListWith (+)
                    [((note, hat postingBase, base postingBase, value), 1 :: Int)
                    | (note, algebra) <- HashMap.toList (Journal.toMap recorded)
                    , (value, postingBase) <- foldEntries (\xs v b -> (v, b) : xs) [] algebra]
                additions = Map.filter (/= 0) $ Map.unionWith (+)
                    (entries (journal after)) (Map.map negate (entries (journal before)))
                generated part = sum [fromIntegral count * signedScalar side value
                    | ((_, entryHat, item, value), count) <- Map.toList additions
                    , item == part
                    , let side = case entryHat of
                              Not    -> NotSide
                              Hat    -> HatSide
                              HatNot -> error "propSettle: concrete-side invariant violated"]
                eligible part@(title, _, _) = title /= RetainedEarnings
                    && closingSide title /= Nothing && HashSet.member part wanted
                sources = filter eligible requested
                flow part = sum [signedScalar side value
                                | (note, side, value, item) <- scalars sample
                                , selected note, item == part]
                target (_, unit, axis) = (RetainedEarnings, unit, axis)
                direction (title, _, _) = case closingSide title of
                    Just ClosingKeep -> 1
                    Just ClosingFlip -> -1
                    Nothing          -> 0
                destinations = Set.toList (Set.fromList (map target sources))
                sourceCheck part = castDoubleToWord64 (flow part + generated part)
                                == castDoubleToWord64 0
                targetCheck part = generated part == sum
                    [direction source * flow source | source <- sort sources, target source == part]
                unchanged = [part | (_, _, _, part) <- scalars sample
                                  , not (eligible part), part `notElem` destinations]
                newFlows = flowIn after
                                  1
                                  (Sales, Yen)
                                  NotSide
                                  query
            in counterexample (show (sample, requested, additions)) $ conjoin
                [ property (all sourceCheck sources)
                , property (all targetCheck destinations)
                , property (all (\part -> generated part == 0) unchanged)
                , property (all (> 0) (Map.elems additions))
                , property (Set.null (Set.intersection (Set.fromList sources)
                                                      (Set.fromList destinations)))
                , property (sameJournal (journal after) (journal other))
                , property (indexBits after == indexBits other)
                , property (indexBits after == indexBits (roundTrip after))
                , property (newFlows == flowIn (roundTrip after)
                                                 1
                                                 (Sales, Yen)
                                                 NotSide
                                                 query)
                ]

-- | IX-11: each selected source closes within E1 of its exact scalar sum.
propSettleFractional :: Property
propSettleFractional = forAll genSettlementFractional $ \sample ->
    let before = build sample
        selected = odd
        sources = Set.toList $ Set.fromList
            [part | (_, _, _, part@(title, _, _)) <- scalars sample
                  , title /= RetainedEarnings, closingSide title /= Nothing]
        after = settleOk retainedEarningsRule
                         selected
                         (HashSet.fromList sources)
                         31
                         before
        generated part =
            [signedScalar side value
            | (value, postingBase) <- foldEntries (\xs v b -> (v, b) : xs) []
                (HashMap.lookupDefault mempty 31 (Journal.toMap (journal after)))
            , base postingBase == part
            , let side = case hat postingBase of
                    Not -> NotSide
                    Hat -> HatSide
                    HatNot -> error "propSettleFractional: concrete-side invariant violated"]
        check part =
            let inputs = [signedScalar side value
                         | (note, side, value, item) <- scalars sample
                         , selected note, item == part]
                -- The output note is fresh, so its entries are exactly the reversal.
                exact = sum (map toRational (inputs ++ generated part))
                bound = fromIntegral (length inputs) / (2 ^ (53 :: Int))
                      * sum (map (abs . toRational) (inputs ++ generated part))
            in abs exact <= bound
        target (_, unit, axis) = (RetainedEarnings, unit, axis)
        sign :: TestPart -> Rational
        sign (title, _, _) = case closingSide title of
            Just ClosingKeep -> 1
            Just ClosingFlip -> -1
            Nothing          -> 0
        targets = Set.toList (Set.fromList (map target sources))
        targetCheck destination =
            let expected = sum
                    [ sign source * toRational (signedScalar side value)
                    | source <- sort sources
                    , target source == destination
                    , (note, side, value, item) <- scalars sample
                    , selected note
                    , item == source]
                observed = sum (map toRational (generated destination))
                inputs = [value | (note, _, value, item) <- scalars sample
                                , selected note, item `elem` sources
                                , target item == destination]
                bound = errorBound inputs
            in abs (observed - expected) <= bound
    in counterexample (show sample) $
        all check sources && all targetCheck targets

-- | Sequential settlement pairs preserve T, 1, -T at the shared destination.
testSettlementPairOrder :: IO ()
testSettlementPairOrder = do
    let titles = sort [Sales, InterestEarned, RentalIncome]
        source title = (title, Yen, Amount)
        retained = (RetainedEarnings, Yen, Amount)
        large = 2 ^ (53 :: Int)
        signedEntry (title, value)
            | value < 0 = (HatSide, abs value, source title)
            | otherwise = (NotSide, value, source title)
        entries = map signedEntry (zip titles [large, 1, negate large])
        before = post 1 (makePosting entries) emptyLedger
        after = settleOk retainedEarningsRule (== 1)
            (HashSet.fromList (map source titles)) 9 before
    assertTest "settlement pairs retain T, 1, -T order" $
        castDoubleToWord64 (getSigned (netAt after retained))
        == castDoubleToWord64 0

-- | Exercise concurrent readout of one fully evaluated shared ledger.
testParallelReads :: IO ()
testParallelReads = do
    capabilities <- getNumCapabilities
    unless (capabilities >= 4) $ fail "parallel ledger readout needs at least four capabilities"
    let amount i = checked (fromIntegral (i `mod` 11 + 1))
        shared = foldl (\ledger i -> post (i `mod` 7)
            (entry NotSide (amount i)
                (if even i then First else Second, First, Second)) ledger)
            emptyLedger [1 .. 100] :: Ledger Int ForceBase
    ledger <- evaluate (force shared)
    let part = (First, First, Second)
        key = (First, First)
        queryBase = HatNot :< (First, First, Any)
        readOne i = case i `mod` 5 of
            0 -> show (netAt ledger part)
            1 -> show (component ledger key)
            2 -> show (queryIn ledger key queryBase)
            3 -> show (sidesIn ledger key)
            _ -> show (flowIn ledger
                              (i `mod` 7)
                              key
                              NotSide
                              queryBase)
        jobs repetition = [repetition .. repetition + 999]
    let repeatCheck 0 = pure ()
        repeatCheck n = do
            expected <- evaluate (force (map readOne (jobs n)))
            actual <- evaluate (force
                (map readOne (jobs n) `using` parListChunk 8 rdeepseq))
            unless (actual == expected) $ fail "parallel ledger readout differs from sequential"
            repeatCheck (n - 1)
    repeatCheck (1000 :: Int)

-- | Compare finite journals by exact normalization.
sameBaseNet :: Journal.Journal Int Double TestBase
            -> Journal.Journal Int Double TestBase
            -> Bool
sameBaseNet left right = case bar
    (Journal.toAlg left .+ (.^) (Journal.toAlg right)) of
        Zero -> True
        _    -> False

-- | S0-5: exact normalization matches the legacy Rational comparison in range.
propSameBaseNet :: Property
propSameBaseNet = checkCoverage $ forAll (chooseInt (0, 8)) $ \kind ->
    forAll (chooseInt (1, 1000000)) $ \integer ->
        let partA = (Sales, Yen, Amount)
            partB = (Sales, Yen, Dollar)
            value = fromIntegral integer
            one note side amount part = fromList [amount .@ merge side part] Journal..| note
            baseJournal = one 1 Not value partA
            subnormal = encodeFloat 1 (-1074) :: Double
            (left, right) = case kind of
                0 -> (baseJournal, baseJournal)
                1 -> (baseJournal <> one 2 Hat 0.5 partA,
                      one 3 Hat 0.5 partA <> one 4 Not value partA)
                2 -> (baseJournal,
                      baseJournal <> one 3 Not 0.5 partA <> one 4 Hat 0.5 partA)
                3 -> (baseJournal,
                      one 2 Not (value + encodeFloat 1 (exponent value - 53)) partA)
                4 -> (baseJournal, baseJournal <> one 3 Not subnormal partA)
                5 -> (baseJournal, one 2 Not value partB)
                6 -> (baseJournal <> one 2 Hat 0.25 partB,
                      one 3 Hat 0.25 partB <> one 4 Not value partA)
                7 -> (one 1 Not 0.1 partA <> one 2 Not 0.2 partA,
                      one 3 Not 0.3 partA)
                _ -> (one 1 Not 0.25 partA <> one 2 Not 0.5 partA,
                      one 3 Not 0.75 partA)
            expected = kind `elem` [0, 1, 2, 6, 8]
        in cover 5 (kind == 0) "identical" $
           cover 5 (kind == 1) "new note" $
           cover 5 (kind == 2) "balanced sides" $
           cover 5 (kind == 3) "one ulp" $
           cover 5 (kind == 4) "subnormal" $
           cover 5 (kind == 5) "distinct bases" $
           cover 5 (kind == 6) "multiple bases equal" $
           cover 5 (kind == 7) "decimal rounded equal" $
           cover 5 (kind == 8) "binary decimal equal" $
               let result = sameBaseNet left right
               in counterexample (show (kind, integer, result)) $
                   result == expected
                   && LegacyLedger.balanceEq left right == Right result

-- | The public core operations expose their original failure constructors.
testCoreFailures :: IO ()
testCoreFailures = do
    let part = (Sales, Yen, Amount)
        huge = encodeFloat 1 1023 :: Double
        oversized :: Journal.Journal Int Double TestBase
        oversized = fromList [huge .@ merge Not part, huge .@ merge Not part]
            Journal..| (1 :: Int)
    case Carry.carryBefore (const True) 2 oversized of
        Left Carry.ResultOutOfRange -> pure ()
        Left failure -> fail ("core carry returned wrong error: " ++ show failure)
        Right _ -> fail "core carry must reject a side sum outside Double range"
    let nonFiniteNet = Map.singleton part (1 / 0) :: Map.Map TestPart Settle.SignedNet
        settlement = Settle.settleEntries Settle.retainedEarningsRule nonFiniteNet
            :: Either (Settle.SettleError TestBase) (Settle.SettlementBatch TestBase)
    case settlement of
        Left (Settle.NonFiniteNet item) -> assertTest "core SettleError" (item == part)
        Left other                      -> expectationFailure (show other)
        Right _                         -> fail "core settle must reject a non-finite net"

-- | Decode deliberately invalid fixtures to exercise unreachable range failures.
testLedgerFailurePropagation :: IO ()
testLedgerFailurePropagation = do
    let part = (Sales, Yen, Amount)
        key = (Sales, Yen)
        huge = encodeFloat 1 1023 :: Double
        oversized :: Journal.Journal Int Double TestBase
        oversized = fromList [huge .@ merge Not part, huge .@ merge Not part]
            Journal..| (1 :: Int)
        -- The five fields follow the ledger's public Binary encoding.
        withJournal :: TestLedger
        withJournal = decode $ runPut $ do
            put oversized
            mapM_ put ([0, 0, 0, 0] :: [Int])
        withInfiniteFlow :: TestLedger
        withInfiniteFlow = decode $ runPut $ do
            put (mempty :: Journal.Journal Int Double TestBase)
            put (0 :: Int)
            put (0 :: Int)
            put (1 :: Int)
            put (1 :: Int)
            put (1 :: Int)
            put key
            put (1 :: Int)
            put NotSide
            put (1 :: Int)
            put part
            put (1 / 0 :: Double)
            put (0 :: Int)
        expectCarry :: Either (LedgerError TestBase) TestLedger -> IO ()
        expectCarry result = case result of
            Left (CarryFailed Carry.ResultOutOfRange) -> pure ()
            Left failure -> fail ("kit carry returned wrong error: " ++ show failure)
            Right _ -> fail "kit carry must preserve CarryError"
    expectCarry (carryBefore (const True) 2 withJournal)
    expectCarry (carryBefore (const False) 2 withJournal)
    -- Check the sum before dropping closed bases, even when none survive.
    expectCarry (carryBeforeClosing (const True) 2 withJournal)
    case settle retainedEarningsRule (== 1) (HashSet.singleton part) 2 withInfiniteFlow of
        Left (SettleFailed (Settle.NonFiniteNet item)) ->
            assertTest "kit SettleFailed keeps base" (item == part)
        _ -> fail "kit settle must preserve SettleError"

-- | Fixed counterexamples expose recomputation, component deletion, note-order
-- changes, and side rebuilding at component rather than expired-base granularity.
testCarrySettleRegressions :: IO ()
testCarrySettleRegressions = do
    let part = (Cash, Yen, Amount)
        otherPart = (Cash, Yen, Dollar)
        large = 2 ^ (53 :: Int)
        one :: Int -> PostSide -> Double -> TestPart -> TestLedger -> TestLedger
        one note side value coordinates = post note (makePosting [(side, value, coordinates)])
        rounded = one 3 NotSide 1 part $ one 2 NotSide 1 part $ one 1 NotSide large part emptyLedger
        restored = roundTrip rounded
    assertTest "IX-6 preserves sequential net, side, and flow bits" $
        indexBits rounded == indexBits restored
        && getSigned (netAt restored part) == large
        && exactAt part (journal restored) == large + 2
    let sameNote = one 1 NotSide 1 part $ one 1 NotSide 1 part $
            one 1 NotSide large part emptyLedger
    assertTest "IX-6 flow is restored rather than exact-recomputed" $
        flowIn (roundTrip sameNote) 1 (Cash, Yen) NotSide (merge Not part) == [(part, large)]
        && exactAt part (journal (roundTrip sameNote)) == large + 2
    let cancelled = one 4 NotSide 1 part $ one 3 HatSide (2 * large) part $
            one 2 HatSide 1 part $ one 1 NotSide (2 * large) part emptyLedger
        carried = carryOk (const True) 7 cancelled
    assertTest "IX-10 empty carried journal retains nonzero net and component" $
        sameJournal (journal carried) mempty
        && getSigned (netAt carried part) == 1
        && componentsOf carried Cash == [(Cash, Yen)]
        && indexBits carried == indexBits (roundTrip carried)
    let componentCase = one 3 NotSide 1 otherPart $ one 3 NotSide 1 otherPart $
            one 3 NotSide large otherPart $ one 1 NotSide 2 part emptyLedger
        rebuilt = carryOk (< 2) 7 componentCase
    assertTest "IX-9 retained bases in affected component are rounded exactly once" $
        HashMap.lookup otherPart (sidesIn rebuilt (Cash, Yen)) == Just (large + 2, 0)
    let independent = one 5 NotSide 1 part $ one 5 NotSide 1 part $
            one 5 NotSide large part $ one 1 NotSide 3 (Products, Yen, Amount) emptyLedger
        independentCarry = carryOk (< 2) 7 independent
    assertTest "IX-9 unaffected component is rounded exactly once" $
        HashMap.lookup part (sidesIn independentCarry (Cash, Yen)) == Just (large + 2, 0)
    let updated = one 9 NotSide 1 otherPart rebuilt
    assertTest "IX-9 post resumes sequential side addition after carry" $
        HashMap.lookup otherPart (sidesIn updated (Cash, Yen)) == Just ((large + 2) + 1, 0)
    let sales = (Sales, Yen, Amount)
        cost = (SalesCost, Yen, Amount)
        retained = (RetainedEarnings, Yen, Amount)
        initial = one 1 NotSide 10 cost $ one 1 NotSide 20 sales emptyLedger
        settled = settleOk retainedEarningsRule (== 1)
            (HashSet.fromList [sales, cost, retained]) 9 initial
    assertTest "IX-11 Sales 20 and SalesCost 10 transfer retained earnings 10" $
        getSigned (netAt settled sales) == 0 && getSigned (netAt settled cost) == 0
        && getSigned (netAt settled retained) == 10
        && flowIn settled 9 (RetainedEarnings, Yen) NotSide (merge Not retained) == [(retained, 20)]
        && flowIn settled 9 (RetainedEarnings, Yen) HatSide (merge Hat retained) == [(retained, 10)]
    let orderCase = one 3 HatSide large sales $ one 2 NotSide 1 sales $
            one 1 NotSide large sales emptyLedger
        orderResult = settleOk retainedEarningsRule (const True)
            (HashSet.singleton sales) 9 orderCase
    assertTest "settleOk combines note nets in ascending order" $
        sameJournal (journal orderCase) (journal orderResult)
    let noteCase = one 2 NotSide 1 sales $ one 1 HatSide large sales $
            one 1 NotSide large sales emptyLedger
        noteResult = settleOk retainedEarningsRule (const True) (HashSet.singleton sales) 9 noteCase
    assertTest "settleOk subtracts sides within each note before summing notes" $
        getSigned (netAt noteResult retained) == 1
    let orderedSources = sort [(Sales, Yen, Amount), (InterestEarned, Yen, Amount),
                               (RentalIncome, Yen, Amount)]
        orderedInput = foldl (\ledger (source, value) -> one 1 NotSide value source ledger)
            emptyLedger (zip orderedSources [large, 1, 1])
        closeSources sources = settleOk retainedEarningsRule (== 1)
            (HashSet.fromList sources) 9 orderedInput
        ascendingResult = closeSources orderedSources
        descendingResult = closeSources (reverse orderedSources)
    -- Both requests construct the same HashSet, so this checks repeatability.
    assertTest "settleOk target addition is repeatable for the same HashSet" $
        getSigned (netAt ascendingResult retained) == large
        && encode ascendingResult == encode descendingResult
    assertTest "settleOk uses ascending source order" $
        let ascendingOracle = foldl (+) 0 [large, 1, 1]
            descendingOracle = foldl (+) 0 [1, 1, large]
        in ascendingOracle /= descendingOracle
           && getSigned (netAt ascendingResult retained) == ascendingOracle
    assertTest "settleOk uses flow index after clearFlows, not journal" $
        sameJournal (journal initial) (journal (settleOk retainedEarningsRule (const True)
            (HashSet.fromList [sales, cost]) 9 (clearFlows initial)))
    let carriedInitial = carryOk (const True) 7 initial
        settledCarry = settleOk retainedEarningsRule (== 1)
            (HashSet.fromList [sales, cost]) 9 carriedInitial
    assertTest "settleOk can read preserved flows after carry" $
        getSigned (netAt settledCarry retained) == 10
        && flowIn settledCarry 9 (RetainedEarnings, Yen) NotSide (merge Not retained)
           == flowIn settled 9 (RetainedEarnings, Yen) NotSide (merge Not retained)

-- | Check the public journal and index views across pending posts, Binary,
-- carry into an existing note, and settlement from preserved flows.
testPendingJournalSequence :: IO ()
testPendingJournalSequence = do
    let sales = (Sales, Yen, Amount)
        cost = (SalesCost, Yen, Amount)
        cash = (Cash, Yen, Amount)
        retained = (RetainedEarnings, Yen, Amount)
        one note side value part = post note (makePosting [(side, value, part)])
        initial = one 7 NotSide 4 cash $ one 1 NotSide 20 sales emptyLedger
        decoded = roundTrip initial
        pending = one 2 NotSide 3 sales $ one 2 NotSide 5 cost $
            one 7 HatSide 1 cash decoded
        pendingOracle = journal initial <>
            (fromList [1 .@ merge Hat cash] Journal..| 7) <>
            (fromList [5 .@ merge Not cost, 3 .@ merge Not sales] Journal..| 2)
        emptyPost = post 6 (makePosting []) pending
        zeroPost = one 6 NotSide 0 cash emptyPost
        carried = carryOk (< 3) 7 (roundTrip zeroPost)
        appended = one 2 NotSide 3 sales carried
        settled = settleOk retainedEarningsRule (< 3)
            (HashSet.fromList [sales, cost]) 7 appended
        generated = fromList
            [ 26 .@ merge Hat sales
            , 26 .@ merge Not retained
            , 5 .@ merge Hat cost
            , 5 .@ merge Hat retained
            ] Journal..| 7
        stable ledger = encode ledger == encode (roundTrip ledger)
                     && indexBits ledger == indexBits (roundTrip ledger)
                     && sameJournal (journal ledger) (journal (roundTrip ledger))
    bytesBeforeRead <- evaluate (force (encode pending))
    firstRead <- evaluate (force (journal pending))
    secondRead <- evaluate (force (journal pending))
    bytesAfterRead <- evaluate (force (encode pending))
    assertTest "pending journal merges notes after Binary and repeats reads" $
        sameJournal firstRead pendingOracle
        && sameJournal firstRead secondRead
        && bytesBeforeRead == bytesAfterRead
        && stable pending
    assertTest "empty and zero posts create no pending note" $
        not (HashMap.member 6 (Journal.toMap (journal zeroPost)))
        && sameJournal (journal pending) (journal zeroPost)
        && indexBits pending == indexBits zeroPost
        && stable zeroPost
    assertTest "carry merges with an existing note after Binary" $
        sameJournal (journal carried) (carryOracle (< 3) 7 zeroPost)
        && indexBits zeroPost == indexBits carried
        && stable carried
    assertTest "post and settleOk retain note entries and index bits after carry" $
        sameJournal (journal settled) (journal appended <> generated)
        && flowIn settled 7 (RetainedEarnings, Yen) NotSide (merge Not retained)
           == [(retained, 26)]
        && flowIn settled 7 (RetainedEarnings, Yen) HatSide (merge Hat retained)
           == [(retained, 5)]
        && stable appended
        && stable settled

-- | The stored side index, including empty components, decoded without recomputation.
type StoredSides = Map.Map TestKey (Map.Map TestPart (Double, Double))

-- | Read a length-prefixed ascending map in the ledger's Binary representation.
getStoredMap :: forall key value. (Ord key, Binary key) => Get value -> Get (Map.Map key value)
getStoredMap getValue = do
    count <- get :: Get Int
    pairs <- replicateM count ((,) <$> get <*> getValue)
    pure (Map.fromList pairs)

-- | Decode all five fields, retaining the side index rather than public readout defaults.
storedSides :: TestLedger -> StoredSides
storedSides = runGet readFields . encode
  where
    readFields :: Get StoredSides
    readFields = do
        _ <- get :: Get (Journal.Journal Int Double TestBase)

        _ <- getStoredMap (getStoredMap (get :: Get Signed)) :: Get (Map.Map TestKey
            (Map.Map TestPart Signed))

        sides <- getStoredMap (getStoredMap get)

        _ <- getStoredMap (getStoredMap (getStoredMap (getStoredMap (get :: Get Double))))
            :: Get (Map.Map Int (Map.Map TestKey (Map.Map PostSide (Map.Map TestPart Double))))

        _ <- getStoredMap (getStoredMap (get :: Get ()))
            :: Get (Map.Map AccountTitles (Map.Map TestKey ()))

        pure sides

-- | The old rebuildSides from base Indexed.hs:452-485, specialized to test axes.
-- Accumulation, component union, and round-once behavior are copied independently.
-- Invariant: every posting has a concrete side.
oldRebuildSides :: Journal.Journal Int Double TestBase
                -> Set.Set TestKey
                -> Either Carry.CarryError StoredSides
oldRebuildSides recorded previous = HashSet.foldl' replace (Right HashMap.empty) allKeys
    >>= pure . Map.fromList . map innerMap . HashMap.toList
  where
    innerMap :: (TestKey, HashMap.HashMap TestPart (Double, Double))
             -> (TestKey, Map.Map TestPart (Double, Double))
    innerMap (key, values) = (key, Map.fromList (HashMap.toList values))

    -- Keep components even when carry removes all their journal entries.
    allKeys :: HashSet.HashSet TestKey
    allKeys = HashSet.union (HashSet.fromList (Set.toList previous))
        (HashSet.fromList (HashMap.keys states))

    -- Accumulate each current base and side before rounding either total.
    states :: HashMap.HashMap TestKey
        (HashMap.HashMap TestPart (Rational, Rational))
    states = foldEntries collect HashMap.empty (Journal.toAlg recorded)

    collect :: HashMap.HashMap TestKey
                   (HashMap.HashMap TestPart (Rational, Rational))
            -> Double
            -> TestBase
            -> HashMap.HashMap TestKey
                   (HashMap.HashMap TestPart (Rational, Rational))
    collect totals value postingBase = HashMap.alter
        (Just . HashMap.alter (Just . accumulate
            . fromMaybe (0, 0)) (base postingBase)
            . fromMaybe HashMap.empty) key totals
      where
        key :: TestKey
        key = case base postingBase of (title, unit, _) -> (title, unit)

        accumulate :: (Rational, Rational)
                   -> (Rational, Rational)
        accumulate (nots, hats) = case hat postingBase of
            Not    -> let !next = toRational value + nots in (next, hats)
            Hat    -> let !next = toRational value + hats in (nots, next)
            HatNot -> error "oldRebuildSides: concrete-side invariant violated"

    -- Preserve the deleted Exact API's strict range check for this historical oracle.
    oldRoundAccum :: Rational -> Either Carry.CarryError Double
    oldRoundAccum total
      | abs total > toRational maximumFinite = Left Carry.ResultOutOfRange
      | otherwise = Right (fromRational total)
      where
        maximumFinite :: Double
        maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) (1024 - 53)

    rounded :: (Rational, Rational)
            -> Either Carry.CarryError (Double, Double)
    rounded (nots, hats) = do
        !notTotal <- oldRoundAccum nots
        !hatTotal <- oldRoundAccum hats
        pure (notTotal, hatTotal)

    replace :: Either Carry.CarryError
                   (HashMap.HashMap TestKey (HashMap.HashMap TestPart (Double, Double)))
            -> TestKey
            -> Either Carry.CarryError
                   (HashMap.HashMap TestKey (HashMap.HashMap TestPart (Double, Double)))
    replace totals key = do
        prior <- totals
        values <- traverse rounded (HashMap.lookupDefault HashMap.empty key states)
        pure (HashMap.insert key values prior)

-- | Restore a journal with deliberately absent indexes using the public Binary contract.
ledgerWithoutIndexes :: Journal.Journal Int Double TestBase -> TestLedger
ledgerWithoutIndexes recorded = decode $ runPut $ do
    put recorded
    mapM_ put ([0, 0, 0, 0] :: [Int])

-- | Observe both map domains and the sign and rounded bits of every side.
sideBits :: StoredSides -> Map.Map TestKey (Map.Map TestPart (Word64, Word64))
sideBits = fmap (fmap bits)
  where
    bits :: (Double, Double) -> (Word64, Word64)
    bits (notTotal, hatTotal) = (castDoubleToWord64 notTotal, castDoubleToWord64 hatTotal)

-- | R4c law 7: exact side sums stay below maximum finite Double.
-- The fixed ledger witnesses unequal sides, a deleted component, and changed totals;
-- the indexless ledger witnesses journal bases absent from the previous side index.
propRebuildSides :: LedgerCase -> Property
propRebuildSides generated = conjoin
    [ check selected ledger
    | selected <- [const False, const True, (< 2)]
    , ledger <- [fixture, ledgerWithoutIndexes (journal fixture), build generated]
    ]
  where
    fixture :: TestLedger
    fixture = post 3 (makePosting [(NotSide, 2, (Cash, Yen, Dollar))])
        $ post 1 (makePosting
            [(NotSide, 10, (Cash, Yen, Amount)), (HatSide, 3, (Cash, Yen, Amount)),
             (NotSide, 7, (Products, Yen, Amount)), (HatSide, 7, (Products, Yen, Amount))])
            emptyLedger

    check :: (Int -> Bool) -> TestLedger -> Property
    check selected ledger = case Carry.carryBefore selected 9 (journal ledger) of
        Left failure -> counterexample (show failure) False
        Right recorded -> case (oldRebuildSides recorded (Map.keysSet (storedSides ledger)),
                                carryBefore selected 9 ledger) of
            (Right expected, Right carried) -> counterexample
                ("side index mismatch: " ++ show (expected, storedSides carried))
                (sideBits (storedSides carried) === sideBits expected)
            (Left expected, Left (CarryFailed actual)) -> expected === actual
            _ -> counterexample "carry success/failure differs from old side oracle" False

-- | R4c law 7a(i): M + least positive subnormal rounds back to M.
-- The old oracle rejects this exact sum, outside law 7's bounded-sum premise.
testSideMaximumBoundary :: IO ()
testSideMaximumBoundary = do
    let maximumFinite :: Double
        maximumFinite = 1.7976931348623157e308

        epsilon :: Double
        epsilon = encodeFloat 1 (-1074)

        part = (Cash, Yen, Amount)

        recorded :: Journal.Journal Int Double TestBase
        recorded = fromList [maximumFinite .@ merge Not part, epsilon .@ merge Not part]
            Journal..| 1

        ledger = ledgerWithoutIndexes recorded

    case oldRebuildSides recorded Set.empty of
        Left Carry.ResultOutOfRange -> pure ()
        _ -> fail "old oracle must reject exact M + epsilon"

    case carryBefore (const False) 9 ledger of
        Left failure -> fail ("M + epsilon must round to finite M: " ++ show failure)
        Right carried -> assertTest "R4c law 7a(i) rounds once to M with positive-zero Hat" $
            sideBits (storedSides carried) == Map.singleton (Cash, Yen)
                (Map.singleton part (castDoubleToWord64 maximumFinite, castDoubleToWord64 0))

-- | Malformed raw postings preserve core diagnostics and are rejected at the Binary boundary.
-- Invariant: only this negative test bypasses the concrete-side posting contract.
testMalformedSideEntries :: IO ()
testMalformedSideEntries = do
    let part = (Cash, Yen, Amount)

        malformed :: Double -> Hat -> Journal.Journal Int Double TestBase
        malformed value side = Raw.Single value (merge side part) Journal..| (1 :: Int)

        expectSideFailure :: Carry.CarryError -> Double -> Hat -> IO ()
        expectSideFailure expected value side = do
            let recorded = malformed value side
            assertTest "R4c raw side failure preserves cause" $
                case Carry.sideTotalsBy id recorded of
                    Left actual -> actual == expected
                    Right _     -> False
            evaluate (ledgerWithoutIndexes recorded) `shouldThrow` decodeError expected

        decodeError :: Carry.CarryError -> ErrorCall -> Bool
        decodeError Carry.WildcardSide = isInfixOf "Alg: HatNot posting" . show
        decodeError cause = isInfixOf ("Alg: " <> show cause) . show

    expectSideFailure Carry.NonFiniteValue (0 / 0) Not
    expectSideFailure Carry.NegativeValue (-1) Not
    expectSideFailure Carry.WildcardSide 1 HatNot

-- | Rebuild every note as the original contract carry did. The public
-- component view supplies the signed nets for each fixture partition.
closingReference :: (Int -> Bool) -> Int -> TestLedger
                 -> Either Carry.CarryError (Journal.Journal Int Double TestBase)
closingReference expired destination before = do
    carried <- Carry.carryBefore expired destination original
    pure $ Journal.fromMap $ HashMap.map (foldEntries retain Zero) (Journal.toMap carried)
  where
    original = journal before
    window :: HashSet.HashSet TestPart
    window = foldEntries (\seen _ term -> HashSet.insert (base term) seen) HashSet.empty
           $ Journal.toAlg $ Journal.filterWithNote (\note _ -> not (expired note)) original
    retain :: Alg Double TestBase -> Double -> TestBase -> Alg Double TestBase
    retain acc value term
        | HashSet.member part window
          || HashMap.member part (HashMap.filter (/= 0) (component before (keyOf part))) =
            acc .+ (value .@ term)
        | otherwise = acc
      where
        part = base term

-- | Compare ordered terms and wire tags, then check both indexes independently.
-- Fixture totals are within the range of the rational side oracle.
checkClosing :: Int -> TestLedger -> Property
checkClosing destination before =
    case (closingReference expired destination before, carryBeforeClosing expired destination before) of
        (Right expected, Right after) ->
            let actual = journal after
                previous = Map.keysSet (storedSides before)
                keys = Set.toList (previous <> Map.keysSet (storedSides after))
                netBits :: HashMap.HashMap TestPart Signed -> HashMap.HashMap TestPart Word64
                netBits = HashMap.map (castDoubleToWord64 . getSigned)
                surviving :: TestKey -> HashMap.HashMap TestPart Signed
                surviving key = HashMap.filter (/= 0) (component before key)
                observed :: TestKey -> Map.Map TestPart (Double, Double)
                observed key = Map.fromList (HashMap.toList (sidesIn after key))
                observedSides :: StoredSides
                observedSides = Map.fromList [(key, observed key) | key <- keys]
                flows :: TestLedger -> [(Int, TestKey, PostSide, TestPart, Word64)]
                flows book =
                    [(note, key, side, part, castDoubleToWord64 amount)
                    | note <- HashMap.keys (Journal.toMap (journal before))
                    , key <- keys
                    , side <- [NotSide, HatSide]
                    , (part, amount) <- flowIn book note key side (HatNot :< (wildcard, wildcard, wildcard))]
            in conjoin
                [ Journal.toMap actual === Journal.toMap expected
                , encode actual === encode expected
                , flows after === flows before
                , Right (sideBits observedSides) === fmap sideBits (oldRebuildSides expected previous)
                , sideBits (storedSides after) === sideBits observedSides
                , conjoin [netBits (component after key) === netBits (surviving key) | key <- keys]
                , conjoin [componentsOf after title === componentsOf before title | (title, _) <- keys]
                ]
        _ -> counterexample "unexpected failure on bounded contract entries" False
  where
    expired :: Int -> Bool
    expired = (< 3)

-- | Exercise closed contracts, a retained residual, and a destination with existing terms.
testClosing :: IO ()
testClosing = do
    let closed = (Cash, Yen, Amount)
        retained = (Products, Dollar, Yen)
        open = (Sales, Amount, Dollar)
        integer = (Cash, Dollar, Amount)
        fixture :: TestLedger
        fixture = build $ LedgerCase
            [ (0, [ (NotSide, 1, closed)
                  , (NotSide, 1, retained)
                  , (NotSide, 7, integer)
                  , (NotSide, 5, open)])
            , (1, [ (HatSide, 0.1, closed)
                  , (HatSide, 0.1, retained)
                  , (HatSide, 7,   integer)])
            , (2, [ (HatSide, 0.9, closed)
                  , (HatSide, 0.9, retained)])
            , (3, [(NotSide, 4, open)])
            , (4, [ (NotSide, 3, retained)
                  , (NotSide, 2, retained)
                  , (NotSide, 3, retained)
                  , (HatSide, 8, retained)])
            ] (Not :< open)
        -- Decode a tag-2 map containing one Not term. Equality alone misses this case.
        oneMap :: Alg Double TestBase
        oneMap = decode $ runPut $ do
            put (2 :: Int)
            put (1 :: Int)
            put open
            put (0 :: Int)
            put (1 :: Int)
            put (4 :: Double)
        single = 4 .@ (Not :< open) :: Alg Double TestBase
        restored = ledgerWithoutIndexes (Journal.fromMap (HashMap.singleton 4 oneMap))
    assertTest "one-term map has a distinct wire tag" $
        oneMap == single && encode oneMap /= encode single
    assertTest "sequential zero with a nonzero exact residual" $
        all (\part -> netAt fixture part == 0 && rationalNet part (journal fixture) /= 0)
            [closed, retained]
    quickProperty "contract carry reference" $ once $ conjoin
        [checkClosing dest input | dest <- [1, 3, 7], input <- [fixture, restored]]
    quickProperty "contract carry generated" $
        forAll (oneof [genIntegerCase, genFractionalCase]) $ \sample ->
            forAll (chooseInt (0, 4)) $ \dest -> checkClosing dest (build sample)

-- | The tag distinguishes stored and requested elements with the same identity.
data Tagged = Tagged Tiny Int deriving (Show, Generic)

instance Binary Tagged

instance Binary Tiny

instance Eq Tagged where
    Tagged a _ == Tagged b _ = a == b

instance Ord Tagged where
    compare (Tagged a _) (Tagged b _) = compare a b

instance Hashable Tagged where
    -- Force the two concrete keys into one collision bucket.
    hashWithSalt salt (Tagged a _) = hashWithSalt salt (a == Any)

instance Element Tagged where
    wildcard = Tagged Any 0

-- | Keep all bases together so a partial wildcard can match several entries.
type TaggedBase = HatBase (Tiny, Tagged)

instance Partition TaggedBase where
    type PartKey TaggedBase = ()
    partKey _ _ = ()
    type Group TaggedBase = ()
    groupOf _ _ = ()

-- | Derive carried columns and exact side sums from posting prefixes.
checkCarried :: forall k. ( Partition (HatBase k)
                          , Show (PartKey (HatBase k))
                          , Group (HatBase k) ~ PartKey (HatBase k)
                          )
             => (k -> PartKey (HatBase k))
             -> [PartKey (HatBase k)]
             -> Ledger Int (HatBase k)
             -> [(Int, k, Hat, Double)]
             -> IO ()
checkCarried part parts book xs =
    forM_ [const False, (== 1), const True] $ \expired ->
    forM_ [1, 2, 3] $ \dest ->
    forM_ [(False, carryBefore), (True, carryBeforeClosing)] $ \(closing, carry) ->
    case carry expired dest book of
        Left _       -> expectationFailure "valid carry failed"
        Right result -> do
            let kept :: [(Int, k, Hat, Double)]
                kept = [row | row@(n, _, _, _) <- xs, not (expired n)]

                window :: Set.Set k
                window = Set.fromList [key | (_, key, _, _) <- kept]

                nets :: Map.Map k Rational
                nets = Map.fromListWith (+)
                    [ (key, sign side (toRational value))
                    | (n, key, side, value) <- xs
                    , expired n
                    ]

                carried :: [(Int, k, Hat, Double)]
                carried =
                    [ (dest, key, sideOf net, fromRational (abs net))
                    | (key, net) <- Map.toList nets
                    , net /= 0
                    , not closing || sequential key /= 0 || Set.member key window
                    ]

                expected :: [(Int, k, Hat, Double)]
                expected = kept ++ carried

                notes :: [(Int, Alg Double (HatBase k))]
                notes = HashMap.toList
                      $ Journal.toMap
                      $ journal result

                actual :: [(Int, k, Hat, Double)]
                actual =
                    [ (n, key, side, value)
                    | (n, alg) <- notes
                    , value :@ (side :< key) <- toList alg
                    ]

                gross :: k -> Hat -> Word64
                gross key side = bits
                               $ fromRational
                               $ sum
                                   [ toRational value
                                   | (_, other, direction, value) <- expected
                                   , other == key
                                   , direction == side
                                   ]

            columns actual `shouldBe` columns expected
            forM_ parts $ \p -> do
                let keys :: [(Int, k, Hat, Double)] -> [k]
                    keys rows = Set.toAscList
                              $ Set.fromList [key | (_, key, _, _) <- rows, part key == p]

                    hasKeys :: Bool
                    hasKeys = not
                            $ null
                            $ keys xs

                    balances :: [(k, Signed)]
                    balances = sortOn fst
                             $ HashMap.toList
                             $ component result p

                    sides :: [(k, (Double, Double))]
                    sides = sortOn fst
                          $ HashMap.toList
                          $ sidesIn result p

                componentsOf result p `shouldBe` [p | hasKeys]
                [(key, bits (getSigned value)) | (key, value) <- balances]
                    `shouldBe`
                        [ (key, bits (sequential key))
                        | key <- keys xs
                        , sequential key /= 0
                        ]
                [(key, bits left, bits right) | (key, (left, right)) <- sides]
                    `shouldBe` [(key, gross key Not, gross key Hat) | key <- keys expected]
                forM_ [1, 2, 3] $ \n -> forM_ [HatSide, NotSide] $ \side ->
                    [(key, bits value) | (key, value) <- flowIn result n p side (Not :< wildcard)]
                        `shouldBe`
                            [ (key, bits (foldl (+) 0 values))
                            | key <- keys xs
                            , let values :: [Double]
                                  values = [ v
                                           | (m, j, h, v) <- xs
                                           , m == n, j == key, h == sideHat side
                                           ]
                            , not (null values)
                            ]
  where
    bits :: Double -> Word64
    bits = castDoubleToWord64

    sign :: Num a => Hat -> a -> a
    sign Hat = negate
    sign _   = id

    sideOf :: Rational -> Hat
    sideOf net
        | net < 0   = Hat
        | otherwise = Not

    sequential :: k -> Double
    sequential key = foldl (+) 0 [sign h v | (_, j, h, v) <- xs, j == key]

    columns :: [(Int, k, Hat, Double)] -> Map.Map (Int, k, Hat) [Word64]
    columns rows = Map.fromListWith (flip (++)) [((n, k, h), [bits v]) | (n, k, h, v) <- rows]

-- | Compare amount bits and base identities with independent component scans.
checkSelection :: Spec
checkSelection = do
    it "carries every prefix of the single-component book" $ do
        let xs :: [(Int, (Tiny, Tagged), Hat, Double)]
            xs = [ (1, (First, Tagged Second 20), Not, 3)
                 , (1, (First, Tagged First 10), Not, 4)
                 , (1, (First, Tagged Any 30), Not, 5)
                 ]
        checkCarried (const ()) [()] notBook xs
        checkCarried (const ()) [()] book (xs ++ [(1, (First, Tagged Second 20), Hat, 3)])
    it "returns query tags for exact matches and agrees with component scans" $
        mapM_ (\q -> checkQuery (const q) q)
            [ (First, Tagged First 99)
            , (Second, Tagged Second 99)
            , (First, Tagged Second 99)
            ]
    it "returns stored tags for wildcard matches and agrees with component scans" $
        mapM_ (checkQuery id)
            [ (First, wildcard)
            , (wildcard, Tagged First 99)
            , wildcard
            ]
  where
    increases, decrease :: Posting Double TaggedBase
    increases =
        entry NotSide (checked 3) (First, Tagged Second 20) <>
        entry NotSide (checked 4) (First, Tagged First 10) <>
        entry NotSide (checked 5) (First, Tagged Any 30)
    decrease = entry HatSide (checked 3) (First, Tagged Second 20)
    -- The two single-side ledgers give flow magnitudes from net balances.
    book, notBook, hatBook :: Ledger Int TaggedBase
    notBook = post 1 increases emptyLedger
    hatBook = post 1 decrease emptyLedger
    book    = post 1 decrease notBook
    scan :: Ledger Int TaggedBase -> (Tiny, Tagged) -> [((Tiny, Tagged), Signed)]
    scan ledger q = sortOn fst $ filter (matchesQuery q . fst)
                  $ HashMap.toList (component ledger ())
    observe amount rows =
        [(a, b, tag, castDoubleToWord64 (amount value)) | ((a, Tagged b tag), value) <- rows]
    checkQuery resultBase q = do
        let expected ledger = [(resultBase key, value) | (key, value) <- scan ledger q]
        observe getSigned (queryIn book () (Not :< q)) `shouldBe` observe getSigned (expected book)
        observe id (flowIn book 1 () NotSide (Hat :< q))
            `shouldBe` observe getSigned (expected notBook)
        observe id (flowIn book 1 () HatSide (Not :< q))
            `shouldBe` observe (abs . getSigned) (expected hatBook)

-- | The first element identifies both the component and its group.
type CollisionBase = HatBase (Tagged, Tagged)

instance Partition CollisionBase where
    type PartKey CollisionBase = Tagged
    partKey _ = fst
    type Group CollisionBase = Tagged
    groupOf _ = id

-- | Keep the source rows independent of the implementation's entry traversal.
-- Each posting uses just one side per base, so cross-side order is unambiguous.
checkTaggedPosts :: Spec
checkTaggedPosts = it "preserves tagged posting prefixes and all four indexes" $ do
    let raw = concatMap snd rows
        keys = [k | (_, _, k) <- raw]
        widths = [Set.size (Set.fromList [fst k | (_, v, k) <- es, v /= 0]) | (_, es) <- rows]
        sensitive = [v | (NotSide, v, k) <- raw, k == a]
    assertTest "collisions and equal keys with distinct tags" $
        a `elem` keys && b `elem` keys && a /= b && hash a == hash b &&
        hash (fst a) == hash (fst c) &&
        any (\k -> k == a && tags k /= tags a) keys
    assertTest "one and multiple components, two notes, wildcard, empty and zero" $
        1 `elem` widths && 2 `elem` widths && Set.fromList (map fst rows) == Set.fromList [1, 2] &&
        any ((== wildcard) . snd) keys && any (null . snd) rows && any (\(_, v, _) -> v == 0) raw
    assertTest "both sides and order-sensitive repeats" $
        any (\(s, _, k) -> s == HatSide && k == a) raw &&
        length sensitive == 3 && bits (add sensitive) /= bits (add (reverse sensitive))
    forM_ rows $ \row@(n, es) -> do
        let inputs = reverse (foldEntries (\xs v (h :< k) -> (n, k, h, v) : xs)
                                          [] (postingAlg (make es)))
        columns inputs `shouldBe` columns (terms [row])
    mapM_ checkPrefix (inits rows)
    let cleared = clearFlows (record rows)
    flows cleared []
    flows (foldl applyRow cleared (take 1 rows)) (terms (take 1 rows))
    -- Carry a cancellation and revisit the dropped base with a new posting.
    let cancel = [(n, filter (\(_, _, k) -> k == b) es) | (n, es) <- rows]
    case carryBefore (const True) 3 (record cancel) of
        Left err -> expectationFailure (show err)
        Right carried -> do
            component carried (fst b) `shouldBe` HashMap.empty
            componentsOf carried (fst b) `shouldBe` [fst b]
            let reposted = applyRow carried (1, [(NotSide, 5, b)])
            netAt reposted b `shouldBe` Signed 5
            sidesIn reposted (fst b) `shouldBe` HashMap.singleton b (5, 0)
            flows reposted (terms (cancel ++ [(1, [(NotSide, 5, b)])]))
  where
    a = (Tagged First 10, Tagged First 11)
    b = (Tagged First 10, Tagged Second 12)
    c = (Tagged Second 20, Tagged First 21)
    tags (Tagged _ x, Tagged _ y) = (x, y)
    rows :: [(Int, [(PostSide, Double, (Tagged, Tagged))])]
    rows =
        [ (1, [(NotSide, v, a) | v <- [2 ^ (53 :: Int), 1, 1]])
        , (1, [(HatSide, 3, (Tagged First 90, Tagged First 91)), (NotSide, 5, b),
               (NotSide, 4, c), (HatSide, 2, (fst c, wildcard))])
        , (2, [(HatSide, 5, b), (HatSide, 0.1, c)])
        , (2, [(HatSide, 0.2, c)])
        , (1, [])
        , (2, [(NotSide, 0, (fst a, wildcard))]) ]
    applyRow :: Ledger Int CollisionBase -> (Int, [(PostSide, Double, (Tagged, Tagged))])
             -> Ledger Int CollisionBase
    applyRow book (n, es) = post n (make es) book
    make :: [(PostSide, Double, (Tagged, Tagged))] -> Posting Double CollisionBase
    make = foldMap (\(s, v, k) -> entry s (checked v) k)
    record = foldl applyRow (emptyLedger :: Ledger Int CollisionBase)
    terms rs = [(n, k, sideHat s, v) | (n, es) <- rs, (s, v, k) <- es, v /= 0]
    bits = castDoubleToWord64
    add = foldl (+) 0
    columns xs = Map.fromListWith (flip (++)) [((n, k, h), [bits v]) | (n, k, h, v) <- xs]
    parts = [fst a, fst c]
    flows :: Ledger Int CollisionBase -> [(Int, (Tagged, Tagged), Hat, Double)] -> IO ()
    flows book xs = sequence_
        [ [(k, bits v) | (k, v) <- flowIn book n p s (Not :< wildcard)] `shouldBe`
          [(k, bits (add vs)) | ((m, k, h), vs) <- Map.toAscList grouped,
                               m == n, fst k == p, h == sideHat s]
        | n <- [1, 2], p <- parts, s <- [NotSide, HatSide] ]
      where
        grouped = Map.fromListWith (flip (++)) [((n, k, h), [v]) | (n, k, h, v) <- xs]
    checkPrefix rs = do
        let book = record rs
            xs = terms rs
            keys = Set.toAscList (Set.fromList [k | (_, k, _, _) <- xs])
            net k = add [if h == Not then v else negate v | (_, j, h, v) <- xs, j == k]
            gross k h = add [v | (_, j, g, v) <- xs, j == k, h == g]
            actual = [(n, k, h, v) | (n, alg) <- HashMap.toList (Journal.toMap (journal book)),
                                     v :@ (h :< k) <- toList alg]
        checkCarried fst parts book xs
        columns actual `shouldBe` columns xs
        flows book xs
        forM_ parts $ \p -> do
            let ks = filter ((== p) . fst) keys
                balances = [(k, bits (net k)) | k <- ks]
                stored = sortOn fst (HashMap.toList (component book p))
                amounts = map (\(k, v) -> (k, bits (getSigned v)))
                found = queryIn book p (Not :< wildcard)
            componentsOf book p `shouldBe` [p | not (null ks)]
            amounts stored `shouldBe` balances
            amounts found `shouldBe` balances
            map (tags . fst) found `shouldBe` map (tags . fst) stored
            [(k, bits (getSigned (netAt book k))) | k <- ks] `shouldBe` balances
            [(k, bits l, bits r) | (k, (l, r)) <- sortOn fst (HashMap.toList (sidesIn book p))]
                `shouldBe` [(k, bits (gross k Not), bits (gross k Hat)) | k <- ks]

------------------------------------------------------------------
-- * Fixed-tree commits
------------------------------------------------------------------

-- | Raw entries of one posting, before the algebra chooses its fold order.
type Rows = [(PostSide, Double, TestPart)]

-- | The operations applied to the opening records before a commit.
data Entrance
    = EmptyBook
    | PostedBook
    | CarriedBook
    | ClearedBook
    | RepostedBook
    | ClosedBook
    deriving (Bounded, Enum, Eq, Show)

-- | The entrance, its records, the committed note, the number of groups, and the postings to
-- commit. Keep the original amounts for the exactness precondition, even after carryover.
data GroupInput = GroupInput Entrance [(Int, Rows)] Int Int [Rows]
    deriving Show

-- | The first base is shared by the entrance and the new postings. The second cancels
-- exactly, and the third has only one side. A fourth base appears only in the entrance.
genGroupInput :: Bool -> Gen GroupInput
genGroupInput exact = do
    state <- elements [minBound .. maxBound]
    note  <- elements [1, 5]
    input <- if exact then genIntegerCase else genFractionalCase

    let LedgerCase records _ = input
        shared = (Cash, Yen, Amount)
        cancel = closedPart
        fresh  = (Sales, Dollar, Yen)
        other  = (Cash, Amount, Dollar)

        large :: Double
        large = if exact then 11 else 2 ^ (53 :: Int)

        prefix :: [(Int, Rows)]
        prefix = [(1, [(NotSide, 5, shared), (HatSide, 3, other)]),
                  (2, [(HatSide, 2, shared)])]

        opening :: [(Int, Rows)]
        opening = case state of
            EmptyBook  -> []
            ClosedBook -> prefix ++ [(2, [(NotSide, 3, cancel), (HatSide, 3, cancel)])]
            _          -> prefix ++ records

        row :: Rows
        row = [(NotSide, large, shared), (NotSide, 1, shared), (NotSide, 1, shared)]

        zero :: Rows
        zero = [(HatSide, 0, fresh)]

        one :: Rows
        one = [(NotSide, 1, shared)]

        end :: Rows
        end = [(HatSide, 3, cancel), (NotSide, 3, cancel), (NotSide, 9, fresh)]

        extra = map snd records

        nothing :: (Int, [Rows])
        nothing = (2, [])

        zeroOnly :: (Int, [Rows])
        zeroOnly = (1, [zero])

        single :: (Int, [Rows])
        single = (1, [row, end] ++ extra)

        pair :: (Int, [Rows])
        pair = (2, [one, one, end] ++ extra)

        largeFirst :: Rows
        largeFirst = [(NotSide, large, shared)]

        oddTree :: (Int, [Rows])
        oddTree = (5, [largeFirst, one, one, one, end])

        secondRound :: (Int, [Rows])
        secondRound = (3, [largeFirst, one, one, one, one, end] ++ extra)

        spareGroups :: (Int, [Rows])
        spareGroups = (8, [largeFirst, one, one, one, end])

        twoOfMany :: (Int, [Rows])
        twoOfMany = (7, [one, end])

        withGap :: Gen (Int, [Rows])
        withGap = do
            gap      <- elements [[], zero]
            position <- chooseInt (1, 2)

            let (before, after) = splitAt position [largeFirst, one, one, end]

            pure (4, before ++ gap : after)

        shapes :: [(Int, [Rows])]
        shapes = [ nothing
                 , zeroOnly
                 , single
                 , pair
                 , oddTree
                 , secondRound
                 , spareGroups
                 , twoOfMany ]

    (groups, postings) <- case state of
        ClosedBook -> withGap
        _          -> oneof [elements shapes, withGap]

    pure (GroupInput state opening note groups postings)

-- | The closing carry drops this canceled base before the next commit.
closedPart :: TestPart
closedPart = (Products, Yen, Dollar)

-- | Use the same inputs with a distinct pair of colliding coordinates. The tags are
-- constant for each identity, so byte equality is meaningful for exact inputs.
collisionPart :: TestPart -> (Tagged, Tagged)
collisionPart (title, unit, _) = (Tagged first 0, Tagged second 0)
  where
    first :: Tiny
    first = case title of
        Cash     -> First
        Products -> Second
        _        -> Any
    second :: Tiny
    second = case unit of
        Yen    -> First
        Dollar -> Second
        _      -> Any

-- | Project to the same pair, with a tag that can differ between equal bases.
taggedPart :: TestPart -> (Tagged, Tagged)
taggedPart part@(_, _, measure) = (Tagged first tag, Tagged second tag)
  where
    (Tagged first _, Tagged second _) = collisionPart part

    tag :: Int
    tag = case measure of
        Yen    -> 1
        Dollar -> 2
        _      -> 3

-- | Derive the scalar sequence directly from each posting, including repeated bases.
groupEntries :: Partition b => [Posting Double b] -> [(BasePart b, PostSide, Double)]
groupEntries = reverse . Foldable.foldl' add []
  where
    add :: Partition b
        => [(BasePart b, PostSide, Double)]
        -> Posting Double b
        -> [(BasePart b, PostSide, Double)]
    add previous = foldEntries collect previous . postingAlg

    collect :: Partition b
            => [(BasePart b, PostSide, Double)]
            -> Double
            -> b
            -> [(BasePart b, PostSide, Double)]
    collect previous value key = case hat key of
        Not    -> (base key, NotSide, value) : previous
        Hat    -> (base key, HatSide, value) : previous
        HatNot -> error "Posting invariant: the side must be concrete"

-- | Stored flow tables retain empty maps that the public readouts cannot distinguish.
type FlowTables b = Map.Map Int
                      (Map.Map (PartKey b) (Map.Map PostSide (Map.Map (BasePart b) Double)))

-- | One commit and its sequential reference, with the raw terms in each leaf.
data GroupCommit b = GroupCommit
    { openingLedger   :: Ledger Int b
    , treeLedger      :: Ledger Int b
    , referenceLedger :: Ledger Int b
    , commitNote      :: Int
    , groupTerms      :: [[(BasePart b, PostSide, Double)]]
    , inputParts      :: [BasePart b]
    , observeIndex    :: Ledger Int b -> Bytes.ByteString
    }

-- | Build both ledgers from the same opening and the same ordered postings.
groupCommit :: forall b. Partition b
            => (Ledger Int b -> Bytes.ByteString)
            -> (TestPart -> BasePart b)
            -> GroupInput
            -> GroupCommit b
groupCommit observe project (GroupInput state records note groups input) = GroupCommit
    { openingLedger   = initial
    , treeLedger      = postGroups groups note postings initial
    , referenceLedger = Foldable.foldl' (flip (post note)) initial postings
    , commitNote      = note
    , groupTerms      = grouped
    , inputParts      = parts
    , observeIndex    = observe
    }
  where
    make :: Rows -> Posting Double b
    make = foldMap (\(side, value, part) -> entry side (checked value) (project part))

    append :: Ledger Int b -> (Int, Rows) -> Ledger Int b
    append book (n, rows) = post n (make rows) book

    opening :: Ledger Int b
    opening = Foldable.foldl' append emptyLedger records

    -- Invariant: the finite, bounded fixture amounts cannot overflow a carry.
    carried :: Ledger Int b
    carried = case carryBefore (< 3) 7 opening of
        Left _       -> error "bounded fixture carry"
        Right result -> result

    initial :: Ledger Int b
    initial = case state of
        EmptyBook    -> emptyLedger
        PostedBook   -> opening
        CarriedBook  -> carried
        ClearedBook  -> clearFlows opening
        ClosedBook   -> case carryBeforeClosing (const True) 7 opening of
            Left _       -> error "bounded fixture closing carry"
            Right result -> result
        RepostedBook -> append carried (1, [(HatSide, 1, (Cash, Yen, Amount))])

    postings :: [Posting Double b]
    postings = map make input

    grouped :: [[(BasePart b, PostSide, Double)]]
    grouped = map groupEntries (roundRobin groups postings)

    parts :: [BasePart b]
    parts = nub [project p | (_, _, p) <- concatMap snd records ++ concat input]

-- | Include every component touched by the opening or the new postings.
commitComponents :: forall b. Partition b => GroupCommit b -> [PartKey b]
commitComponents commit = nub
                        $ map (partKey (Proxy :: Proxy b))
                        $ inputParts commit

-- | Read the gross sides separately for a single base.
sideValue :: forall b. Partition b => Ledger Int b -> BasePart b -> (Double, Double)
sideValue book part = HashMap.lookupDefault (0, 0) part totals
  where
    totals = sidesIn book (partKey (Proxy :: Proxy b) part)

-- | Only the requested side contributes to a gross amount.
sideAmount :: PostSide -> PostSide -> Double -> Double
sideAmount wanted side value
    | wanted == side = value
    | otherwise      = 0

-- | Each missing base retains its position in the tree.
treeDelta :: Partition b => GroupCommit b -> BasePart b -> (PostSide -> Double -> Double) -> Double
treeDelta commit part select = treeSum
    [ [select side value | (key, side, value) <- group, key == part]
    | group <- groupTerms commit ]

-- | Read the public flow for one note and side, retaining all matching bases.
commitFlow :: Partition b
           => Ledger Int b
           -> Int
           -> PartKey b
           -> PostSide
           -> Map.Map (BasePart b) Double
commitFlow book n key side = Map.fromList (flowIn book n key side (merge HatNot wildcard))

-- | Only the committed note gains the tree sum, once per base and side.
expectedFlowAt :: forall b. Partition b
               => GroupCommit b
               -> Int
               -> PartKey b
               -> PostSide
               -> Map.Map (BasePart b) Double
expectedFlowAt commit n key side = Map.unionWith (+) old increments
  where
    old :: Map.Map (BasePart b) Double
    old = commitFlow (openingLedger commit) n key side

    increments :: Map.Map (BasePart b) Double
    increments = Map.fromList
        [ (part, treeDelta commit part (sideAmount side))
        | n == commitNote commit
        , (part, postingSide, _) <- concat (groupTerms commit)
        , postingSide == side
        , partKey (Proxy :: Proxy b) part == key ]

-- | The fixture uses only these notes, including the carry note.
commitNotes :: [Int]
commitNotes = [0, 1, 2, 3, 5, 7]

-- | Compare all three numeric readouts with independent sums and the entrance bits.
groupValues :: forall b. Partition b => GroupCommit b -> Property
groupValues commit = result
  where
    actual = treeLedger commit
    parts  = inputParts commit

    bits :: Double -> Word64
    bits = castDoubleToWord64

    result :: Property
    result = conjoin
        [ counterexample "net" $ property $ and
            [ bits observed == bits (old + treeDelta commit part signedScalar)
            | part <- parts
            , let old      = getSigned (netAt (openingLedger commit) part)
                  observed = getSigned (netAt actual part) ]
        , counterexample "sides" $ property $ and
            [ (bits l, bits r) == (bits (oldL + treeDelta commit part (sideAmount NotSide)),
                                   bits (oldR + treeDelta commit part (sideAmount HatSide)))
            | part <- parts
            , let (l, r) = sideValue actual part
                  (oldL, oldR) = sideValue (openingLedger commit) part ]
        , counterexample "flows" $ property $ and
            [ Map.map bits (commitFlow actual n key side)
                == Map.map bits (expectedFlowAt commit n key side)
            | n <- commitNotes, key <- commitComponents commit, side <- [NotSide, HatSide] ]
        ]

-- | Read the flow tables from the wire form of a ledger. 'flowIn' returns [] for both a missing and
-- an empty table, so only the wire form shows which tables exist.
storedFlows :: forall b. ( Partition b
                          , Binary b
                          , Binary (BasePart b)
                          , Binary (PartKey b)
                          , Binary (Group b) )
            => Ledger Int b -> FlowTables b
storedFlows = runGet decoder . encode
  where
    decoder :: Get (FlowTables b)
    decoder = do
        _ <- get :: Get (Journal.Journal Int Double b)
        _ <- getStoredMap (getStoredMap get) :: Get (Map.Map (PartKey b)
            (Map.Map (BasePart b) Signed))
        _ <- getStoredMap (getStoredMap get) :: Get (Map.Map (PartKey b)
            (Map.Map (BasePart b) (Double, Double)))
        getStoredMap
            $ getStoredMap
            $ getStoredMap
            $ getStoredMap get

-- | The flow tables after the commit. A note, component, or side without a flow has no table.
expectedFlows :: forall b. Partition b => GroupCommit b -> FlowTables b
expectedFlows commit = Map.fromList
    [ (n, byComponent)
    | n <- commitNotes
    , let byComponent = Map.fromList
            [ (key, bySide)
            | key <- commitComponents commit
            , let bySide = Map.fromList
                    [ (side, table)
                    | side <- [NotSide, HatSide]
                    , let table = expectedFlowAt commit n key side
                    , not (Map.null table) ]
            , not (Map.null bySide) ]
    , not (Map.null byComponent) ]

-- | Check public key sets and the wire domain, including empty side tables.
groupKeys :: forall b. ( Partition b
                        , Binary b
                        , Binary (BasePart b)
                        , Binary (PartKey b)
                        , Binary (Group b) )
          => GroupCommit b -> Property
groupKeys commit = result
  where
    actual = treeLedger commit
    added  = concat (groupTerms commit)

    proxy :: Proxy b
    proxy = Proxy

    components :: [PartKey b]
    components = commitComponents commit

    memberships :: [Group b]
    memberships = nub (map (groupOf proxy) components)

    flowDomain :: FlowTables b
               -> Map.Map Int (Map.Map (PartKey b) (Map.Map PostSide (Set.Set (BasePart b))))
    flowDomain = Map.map
               $ Map.map
               $ Map.map Map.keysSet

    touched :: PartKey b -> Set.Set (BasePart b)
    touched key = Set.fromList [part | (part, _, _) <- added, partKey proxy part == key]

    domain :: (Ledger Int b -> PartKey b -> HashMap.HashMap (BasePart b) a) -> Bool
    domain readIndex = and
        [ Set.fromList (HashMap.keys (readIndex actual key))
            == Set.union (touched key) prior
        | key <- components
        , let prior = Set.fromList
                    $ HashMap.keys
                    $ readIndex (openingLedger commit) key ]

    result :: Property
    result = conjoin
        [ counterexample "net domain" $ property (domain component)
        , counterexample "side domain" $ property (domain sidesIn)
        , counterexample "flow tables" $ property $
            flowDomain (storedFlows actual) == flowDomain (expectedFlows commit)
        , counterexample "group members" $ property $ and
            [ componentsOf actual group == Set.toAscList (Set.union old new)
            | group <- memberships
            , let old = Set.fromList (componentsOf (openingLedger commit) group)
                  new = Set.fromList [key | key <- components, groupOf proxy key == group,
                                           not (Set.null (touched key))] ]
        , counterexample "empty commit" $ property $
            not (null added) || encode actual == encode (openingLedger commit)
        ]

-- | Compare the order of every term under each note.
groupOrder :: forall b. Partition b => GroupCommit b -> Property
groupOrder commit = counterexample "ordered journal" $ property $
    ordered (treeLedger commit) == ordered (referenceLedger commit)
  where
    ordered :: Ledger Int b -> HashMap.HashMap Int [(Word64, b)]
    ordered book = HashMap.map terms
                 $ Journal.toMap
                 $ journal book
      where
        terms :: Alg Double b -> [(Word64, b)]
        terms algebra = [(castDoubleToWord64 value, key) | value :@ key <- toList algebra]

-- | Compare full serialization and the fixture's index projection for exact inputs.
groupExact :: ( Partition b, Binary b, Binary (BasePart b)
              , Binary (PartKey b), Binary (Group b) )
           => GroupCommit b -> Property
groupExact commit = counterexample "exact Binary and indexes" $ property $
    encode (treeLedger commit) == encode (referenceLedger commit) && not (groupDiffers commit)

-- | Detect a difference from sequential posting in the chosen observation.
groupDiffers :: GroupCommit b -> Bool
groupDiffers commit = observeIndex commit (treeLedger commit)
                   /= observeIndex commit (referenceLedger commit)

-- | Verify the IX-1 bound on the original scalars rather than rounded net balances.
boundedInput :: GroupInput -> Bool
boundedInput (GroupInput state records _ _ postings) = all integer amounts && all below totals
  where
    extra :: Rows
    extra = case state of
        RepostedBook -> [(HatSide, 1, (Cash, Yen, Amount))]
        _            -> []

    rows :: Rows
    rows = concatMap snd records ++ extra ++ concat postings

    amounts :: [Double]
    amounts = [value | (_, value, _) <- rows]

    totals :: Map.Map TestPart Rational
    totals = Map.fromListWith (+) [(part, toRational value) | (_, value, part) <- rows]

    integer :: Double -> Bool
    integer value = toRational value == fromInteger (floor value)

    below :: Rational -> Bool
    below value = value < 2 ^ (53 :: Int)

-- | A collision can combine multiple original bases, so bound the entire input here.
boundedCollision :: GroupInput -> Bool
boundedCollision input@(GroupInput _ records _ _ postings) =
    boundedInput input && sum [toRational v | (_, v, _) <- rows] + 1 < 2 ^ (53 :: Int)
  where
    rows :: Rows
    rows = concatMap snd records ++ concat postings

-- | The stored values are the opening values plus the fixed-tree sums.
propGroupValues :: Property
propGroupValues = checkCoverage $ forAll (genGroupInput False) $ \input ->
    let commit = groupCommit indexBits id input
    in coverShapes input commit
     $ coverOpenings input commit
     $ groupValues commit

-- | Require enough inputs of each group shape for which another tree gives other values.
coverShapes :: GroupInput -> GroupCommit TestBase -> Property -> Property
coverShapes (GroupInput _ _ _ count postings) commit law
    = cover 5 (used == 1) "one group"
    $ cover 5 (used == 2) "two groups"
    $ cover 5 (used >= 3 && odd used) "odd count at least three"
    $ cover 5 (used >= 5) "at least five groups"
    $ cover 5 (count >= 3 && size > count) "a second round over at least three groups"
    $ cover 5 (size > 0 && size < count) "more groups than postings"
    $ cover 5 (any isolated interior) "one entryless group between populated groups"
    $ cover 5 (any repeats groups) "repeated base"
    $ cover 5 (any zeroOnly groups) "zero-only group"
    $ cover 5 (groupDiffers commit) "different bits" law
  where
    size     = length postings
    used     = min count size
    groups   = roundRobin count postings
    leaves   = groupTerms commit
    interior = zip3 leaves (drop 1 leaves) (drop 2 leaves)

    isolated :: ([a], [a], [a]) -> Bool
    isolated (left, middle, right) = not (null left) && null middle && not (null right)

    repeats :: [Rows] -> Bool
    repeats group = length parts /= length (nub parts)
      where
        parts :: [TestPart]
        parts = [part | (_, value, part) <- concat group, value > 0]

    zeroOnly :: [Rows] -> Bool
    zeroOnly group = not (null values) && all (== 0) values
      where
        values :: [Double]
        values = [value | (_, value, _) <- concat group]

-- | Require enough inputs whose bases the opening ledger holds, lacks, or dropped at a carry.
coverOpenings :: GroupInput -> GroupCommit TestBase -> Property -> Property
coverOpenings (GroupInput state records _ _ postings) commit law
    = cover 5 (any (`elem` prior) incoming) "existing base"
    $ cover 5 (any (`notElem` prior) incoming) "fresh base"
    $ cover 5 restored "reposting a base dropped by closing carry" law
  where
    prior :: [TestPart]
    prior = [part | (_, rows) <- records, (_, value, part) <- rows, value > 0]

    incoming :: [TestPart]
    incoming = [part | (_, value, part) <- concat postings, value > 0]

    key :: TestKey
    key = keyOf closedPart

    restored :: Bool
    restored = state == ClosedBook
            && closedPart `elem` prior
            && closedPart `elem` incoming
            && key `elem` componentsOf (openingLedger commit) (fst key)
            && not (HashMap.member closedPart (component (openingLedger commit) key))
            && HashMap.member closedPart (component (treeLedger commit) key)

-- | Preserve all touched bases, even when their nets cancel.
propGroupKeys :: Property
propGroupKeys = forAll (genGroupInput False) $ \input ->
    groupKeys (groupCommit indexBits id input)

-- | Compare each note in journal order, including repeated entries.
propGroupOrder :: Property
propGroupOrder = forAll (genGroupInput False) $ \input ->
    groupOrder (groupCommit indexBits id input)

-- | Compare the complete wire image and index bits on bounded integer inputs.
propGroupExact :: Property
propGroupExact = forAll (genGroupInput True `suchThat` boundedInput) $ \input ->
    groupExact (groupCommit indexBits id input)

-- | Reuse the same laws on coordinates with only two hash values.
propGroupCollisions :: Property
propGroupCollisions = forAll (genGroupInput False) $ \input ->
    forAll (genGroupInput True `suchThat` boundedCollision) $ \integers ->
        let commit = groupCommit observe collisionPart input
            exact  = groupCommit observe collisionPart integers
        in conjoin [groupValues commit, groupKeys commit, groupOrder commit, groupExact exact]
  where
    observe :: Ledger Int CollisionBase -> Bytes.ByteString
    observe = encode

-- | Equal bases can differ in a field that equality ignores. The amounts do not depend on it.
propGroupTags :: Property
propGroupTags = checkCoverage $ forAll (genGroupInput False) $ \input ->
    let commit = groupCommit observe taggedPart input
    in cover 20 (mixed input) "equal bases with different tags"
     $ conjoin [groupValues commit, groupKeys commit, groupOrder commit]
  where
    observe :: Ledger Int CollisionBase -> Bytes.ByteString
    observe = encode

    -- A new entry meets an entry whose base is equal, but whose encoding differs in the tag.
    mixed :: GroupInput -> Bool
    mixed (GroupInput _ records _ _ postings) = or
        [ one == other && encode one /= encode other
        | one <- tagged new, other <- tagged (concatMap snd records ++ new) ]
      where
        new :: Rows
        new = concat postings

        tagged :: Rows -> [(Tagged, Tagged)]
        tagged rows = map taggedPart (nub [part | (_, value, part) <- rows, value > 0])

-- | A carry entry follows the exact journal residual only when the index stays open.
checkGroupRounding :: IO ()
checkGroupRounding = do
    let part = (Cash, Yen, Amount)

        large :: Double
        large = 2 ^ (53 :: Int)

        one :: Double -> Posting Double TestBase
        one value = makePosting [(NotSide, value, part)]
        entries :: [Posting Double TestBase]
        entries = map one [large, 1, 1, 1]
        tree :: TestLedger
        tree = postGroups 4 1 entries emptyLedger
        sequential :: TestLedger
        sequential = Foldable.foldl' (flip (post 1)) emptyLedger entries
        entrance :: TestLedger
        entrance = post 1 (one large) emptyLedger
        two :: TestLedger
        two = postGroups 2 1 [one 1, one 1] entrance
        twoSequential :: TestLedger
        twoSequential = post 1 (one 1)
                      $ post 1 (one 1) entrance
        reverseEntry :: Posting Double TestBase
        reverseEntry = makePosting [(HatSide, large, part)]
        after :: TestLedger
        after = post 2 reverseEntry tree
        afterSequential :: TestLedger
        afterSequential = post 2 reverseEntry sequential
        close :: TestLedger -> TestLedger
        close = requireLedger . carryBeforeClosing (const True) 3

    let check :: (Int, [Posting Double TestBase], Double) -> IO ()
        check (groups, postings, expected) = do
            let actual :: TestLedger
                actual = postGroups groups 1 postings emptyLedger

                reference :: TestLedger
                reference = Foldable.foldl' (flip (post 1)) emptyLedger postings
                terms :: TestLedger -> HashMap.HashMap Int [Alg Double TestBase]
                terms = HashMap.map toList . Journal.toMap . journal

            netAt actual part `shouldBe` Signed expected
            terms actual `shouldBe` terms reference

        big :: Posting Double TestBase
        big = one large

        unit :: Posting Double TestBase
        unit = one 1

        -- After the large amount, one, two, and five groups round to three different totals.
        units :: [Posting Double TestBase]
        units = replicate 4 unit

        twoTerms :: Posting Double TestBase
        twoTerms = makePosting [(NotSide, 1, part), (NotSide, 1, part)]

    -- Two groups in round-robin order cancel the large amounts first; halves would leave 1.
    forM_ [ (4, [big, mempty, unit, unit], large + 2)
          , (4, [big, one 0, unit, unit], large + 2)
          , (4, [big, unit, mempty, unit], large)
          , (1, [big, twoTerms], large)
          , (2, [big, unit, reverseEntry, unit], 2)
          , (2, big : units, large + 2)
          , (9, big : units, large + 4)
          , (1, big : units, large)
          , (0, big : units, large)
          , (-1, big : units, large) ] check

    netAt tree part `shouldBe` Signed (large + 2)
    netAt sequential part `shouldBe` Signed large
    netAt two part `shouldBe` Signed (large + 2)
    netAt twoSequential part `shouldBe` Signed large
    netAt after part `shouldBe` Signed 2
    netAt afterSequential part `shouldBe` Signed 0
    let carried = journal (close after)
        dropped = journal (close afterSequential)

    Journal.toMap carried `shouldBe` HashMap.singleton 3 (3 .@ (Not :< part))
    Journal.toMap dropped `shouldBe` HashMap.empty

-- | Run the fixed-tree laws alongside the existing sequential ledger tests.
treeLedgerSpec :: Spec
treeLedgerSpec = describe "tree ledger" $ do
    it "IX-12 values follow the fixed tree bit for bit" $
        quickProperty "tree values" propGroupValues
    it "IX-12 preserves index keys and leaves empty commits unchanged" $
        quickProperty "tree keys" propGroupKeys
    it "IX-12 preserves posting order within each note" $
        quickProperty "tree order" propGroupOrder
    it "bounded integers preserve sequential index and ledger bytes" $
        quickProperty "tree exact" propGroupExact
    it "commits at least three groups often enough to exercise the tree" $
        quickProperty "group coverage" propBatchCoverage
    it "IX-2 E1" $ quickProperty "tree net" (propExactNet appendGroups)
    it "IX-8b query" $ quickProperty "tree query" (propQuery appendGroups)
    it "IX-2 and IX-8b interleaved carry" $
        quickProperty "tree carry" (propCarrySequence appendGroups)
    it "IX-12 holds when distinct bases share a hash" $
        quickProperty "tree collisions" propGroupCollisions
    it "IX-12 amounts ignore a field that equality ignores" $
        quickProperty "tree tags" propGroupTags
    it "rounding follows the groups, entry order and closing residuals" checkGroupRounding

-- | Register indexed-ledger laws and fixed regressions with Hspec.
indexedLedgerSpec :: Spec
indexedLedgerSpec = describe "indexed ledger" $ do
    checkSelection
    checkTaggedPosts
    treeLedgerSpec
    it "IX-1 integer net" $ quickProperty "IX-1 integer net" propIntegerNet
    it "IX-2 exact net E1" $ quickProperty "IX-2 exact net E1" (propExactNet appendPosts)
    it "IX-3 component partition agrees with wildcard query before and after carry" $
        quickProperty "IX-3 component partition and wildcard query" propComponents
    it "IX-3/IX-1 settled base reposting and IX-10 membership" $
        quickProperty "IX-3/IX-1 settled base reposting" propSettledReposting
    it "IX-4 flows and clear" $ quickProperty "IX-4 flows and clear" propFlows
    it "IX-8b query exact E1" $ quickProperty "IX-8b query exact E1" (propQuery appendPosts)
    it "IX-10 component listing" $ quickProperty "IX-10 component listing" propGroup
    it "journal posting multiset" $ quickProperty "journal posting multiset" propJournal
    it "mixed posting widths preserve ordered values at every prefix" $
        quickProperty "mixed posting widths" propMixedPostings
    it "fixed readout regressions" testRegressions
    it "NFData forces a populated ledger" testNFData
    it "IX-5/IX-9 carry exact rounding" $
        quickProperty "IX-5/IX-9 carry exact rounding" propCarry
    it "IX-2/IX-8b interleaved carry" $
        quickProperty "IX-2/IX-8b interleaved carry" (propCarrySequence appendPosts)
    it "contract carry matches full rebuild, Binary and partition indexes" testClosing
    it "IX-6 ledger Binary" $ quickProperty "IX-6 ledger Binary" propLedgerBinary
    it "IX-11 settlement and determinism" $
        quickProperty "IX-11 settlement and determinism" propSettle
    it "IX-11 fractional close E1" $
        quickProperty "IX-11 fractional close E1" propSettleFractional
    it "IX-11 sequential settlement pair order" testSettlementPairOrder
    it "S0-5 sameBaseNet equals balanceEq" $
        quickProperty "S0-5 sameBaseNet equals balanceEq" propSameBaseNet
    it "core carry and settlement report Left" testCoreFailures
    it "kit carry and settlement propagate Left" testLedgerFailurePropagation
    it "parallel shared-ledger readout" testParallelReads
    it "carry and settlement regressions" testCarrySettleRegressions
    it "pending journal sequence" testPendingJournalSequence
    it "R4c law 7 side sums below maximum finite match old oracle bits and keys" $
        quickProperty "R4c law 7" $ forAll genFractionalCase propRebuildSides
    it "R4c law 7a(i) exact M plus epsilon rounds to finite M" testSideMaximumBoundary
    it
      "R4c malformed side entries keep their core diagnosis and are rejected at the Binary boundary"
      testMalformedSideEntries
