{-# LANGUAGE ScopedTypeVariables #-}

-- | Acceptance properties for explicit journal carryover.
module Journal.CarrySpec ( runTests
                         , groupedInput
                         , invalidPairs
                         , pairNote
                         ) where

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import Control.Monad (forM_, unless, void)
import Data.Decimal (DecimalRaw(Decimal))
import Data.Hashable (Hashable(..))
import qualified Data.Sequence as Seq
import qualified ExchangeAlgebra.Algebra as Algebra
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import System.Exit (exitFailure)
import Test.QuickCheck

import ExchangeAlgebra.Algebra (Alg((:@)), (.@), foldEntries)
import ExchangeAlgebra.Algebra.Value (HatVal, MoneyDecimal(..), MoneyDouble)
import GHC.Float (castDoubleToWord64)
import ExchangeAlgebra.Algebra.Base ( Element(wildcard)
                                    , CountUnit(..)
                                    , Hat(..)
                                    , HatBase(..)
                                    )
import ExchangeAlgebra.Journal (Journal, (.|))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Journal.Transfer.Rule (CarryError(..), carryBefore, carryEntries)

-- | Test postings use two base axes and integer note labels.
type Part = (CountUnit, AccountTitles)

-- | One scalar posting with its complete base coordinates.
type Row = (Int, Part, Hat, Double)

-- | The generated journal's concrete base has unit and account coordinates.
type TestJournal = Journal Int Double (HatBase Part)

-- | Include decimal values and the binary64 rounding boundary.
valueGen :: Gen Double
valueGen = elements [0.1, 0.2, 0.3, 1, 2, 2 ^ (53 :: Int), 2 ^ (53 :: Int) + 2]

-- | Vary selected notes, retained notes, sides, and complete bases.
rowsGen :: Gen [Row]
rowsGen = do
    count <- chooseInt (0, 18)
    vectorOf count $ do
        note <- elements [0, 1, 2, 3, 4, 9]
        unit <- elements [Yen, Dollar]
        account <- elements [Cash, Deposits, Products]
        side <- elements [Not, Hat]
        value <- valueGen
        pure (note, (unit, account), side, value)

-- | Retain the redundancy of each original scalar posting.
build :: [Row] -> TestJournal
build = foldMap (\(note, coordinates, side, value) ->
    (value .@ (side :< coordinates)) .| note)

-- | Extract individual scalar entries, including their original note.
rows :: TestJournal -> [Row]
rows journal = concatMap entries (HashMap.toList (Journal.toMap journal))
  where
    entries (note, algebra) = foldEntries
        (\previous value (side :< coordinates) ->
            (note, coordinates, side, value) : previous)
        []
        algebra

-- | Count repeated entries without relying on their storage order.
multiset :: Ord a => [a] -> Map.Map a Int
multiset = Map.fromListWith (+) . fmap (\entry -> (entry, 1))

-- | Compute exact signed balances directly from the scalar entries.
balances :: [Row] -> Map.Map Part Rational
balances = Map.fromListWith (+) . fmap contribution
  where
    contribution (_, coordinates, side, value) =
        (coordinates, case side of
            Not    -> toRational value
            Hat    -> negate (toRational value)
            HatNot -> error "CarrySpec: concrete-side invariant violated")

-- | Carry preserves retained scalars and rounds only each selected net.
propCarry :: Property
propCarry = forAll rowsGen $ \original ->
    case carryBefore (< 3) 9 (build original) of
      Left failure -> counterexample (show failure) False
      Right after  -> checkCarry original (rows after)

-- | Forgetting selected notes after adding carry entries matches replacement.
-- The carry note 9 is outside the selected notes 0, 1, and 2.
propCarryEntriesDecomposition :: Property
propCarryEntriesDecomposition = forAll rowsGen $ \original ->
    let journal = build original
        observed = do
            additions <- carryEntries (< 3) 9 journal
            pure (Journal.filterWithNote (\note _ -> note >= 3) (journal <> additions))
    in fmap (multiset . filter nonzero . rows) observed
        === fmap (multiset . filter nonzero . rows) (carryBefore (< 3) 9 journal)
  where
    nonzero (_, _, _, value) = value /= 0

-- | Each base's exact balance changes by the rounding of its selected net.
propCarryEntriesBalance :: Property
propCarryEntriesBalance = forAll rowsGen $ \original ->
    let journal = build original
        selectedBalances = balances
            (filter (\(note, _, _, _) -> note < 3) original)
        originalBalances = balances original
        observed = do
            additions <- carryEntries (< 3) 9 journal
            pure (balances (rows (journal <> additions)))
        check result = all (matches result) allCoordinates
        allCoordinates = Map.keys (Map.union originalBalances selectedBalances)
        matches result coordinates =
            let before = Map.findWithDefault 0 coordinates originalBalances
                after = Map.findWithDefault 0 coordinates result
                selected = Map.findWithDefault 0 coordinates selectedBalances
                rounded = toRational (fromRational selected :: Double)
            in after - before == rounded - selected
    in fmap check observed === Right True

-- | Compare exact balances and entry multisets after a successful carry.
checkCarry :: [Row] -> [Row] -> Property
checkCarry original observed =
    let retained = filter (\(note, _, _, _) -> note >= 3) original
        retainedCounts = multiset retained
        observedCounts = multiset observed
        originalBalances = balances original
        observedBalances = balances observed
        selectedBalances = balances
            (filter (\(note, _, _, _) -> note < 3) original)
        expectedCarried =
            [ (9, coordinates, netSide amount, fromRational (abs amount))
            | (coordinates, amount) <- Map.toAscList selectedBalances
            , amount /= 0
            ]
        allCoordinates = Map.keys (Map.unions
            [originalBalances, observedBalances, selectedBalances])
        retainedPresent = all (\(entry, count) ->
            Map.findWithDefault 0 entry observedCounts >= count)
            (Map.toList retainedCounts)
        otherRetained = filter (\(note, _, _, _) -> note /= 9) retained
        otherObserved = filter (\(note, _, _, _) -> note /= 9) observed
        roundedExactlyOnce coordinates =
            let beforeBalance = Map.findWithDefault 0 coordinates originalBalances
                afterBalance = Map.findWithDefault 0 coordinates observedBalances
                selectedBalance = Map.findWithDefault 0 coordinates selectedBalances
                roundedSelected = toRational (fromRational selectedBalance :: Double)
            in afterBalance - beforeBalance == roundedSelected - selectedBalance
        valid (_, _, side, value) =
            side /= HatNot && value > 0 && not (isNaN value) && not (isInfinite value)
    in conjoin
        [ multiset observed === multiset (retained ++ expectedCarried)
        , counterexample "retained scalar multiset" (property retainedPresent)
        , multiset otherObserved === multiset otherRetained
        , counterexample "carry difference is not the selected net's one rounding"
            (property (all roundedExactlyOnce allCoordinates))
        , counterexample "carry generated an invalid magnitude or side"
            (property (all valid observed))
        ]
  where
    netSide amount
        | amount > 0 = Not
        | otherwise  = Hat

-- | An exact cancellation adds nothing, even with an existing carry note.
propZeroAndExistingNote :: Property
propZeroAndExistingNote =
    let original =
            [ (0, (Yen, Cash), Not, 0.1)
            , (1, (Yen, Cash), Hat, 0.1)
            , (9, (Yen, Deposits), Not, 3)
            ]
        after = fmap rows (carryBefore (< 3) 9 (build original))
    in fmap multiset after === Right (multiset [(9, (Yen, Deposits), Not, 3)])

-- | An existing entry on the carry note and complete base is appended to.
propCarryNoteCollision :: Property
propCarryNoteCollision =
    let original =
            [ (0, (Yen, Cash), Not, 2)
            , (9, (Yen, Cash), Not, 2)
            , (0, (Dollar, Cash), Hat, 3)
            ]
        expected =
            [ (9, (Yen, Cash), Not, 2)
            , (9, (Yen, Cash), Not, 2)
            , (9, (Dollar, Cash), Hat, 3)
            ]
    in fmap (multiset . rows) (carryBefore (< 3) 9 (build original))
        === Right (multiset expected)

-- | Carry entries keep the existing carry-note entry and add a separate net.
propCarryEntriesCollision :: Property
propCarryEntriesCollision =
    let original =
            [ (0, (Yen, Cash), Not, 2)
            , (9, (Yen, Cash), Not, 2)
            ]
        expected =
            [ (0, (Yen, Cash), Hat, 2)
            , (9, (Yen, Cash), Not, 2)
            ]
    in fmap (multiset . rows) (carryEntries (< 3) 9 (build original))
        === Right (multiset expected)

-- | Both carry operations report the same checked aggregation failure.
propCarryEntriesFailureParity :: Property
propCarryEntriesFailureParity =
    let maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971 :: Double
        original = build
            [ (0, (Yen, Cash), Not, maximumFinite)
            , (1, (Yen, Cash), Not, maximumFinite)
            ]
        before = fmap (const ()) (carryBefore (< 3) 9 original)
        entries = fmap (const ()) (carryEntries (< 3) 9 original)
    in conjoin
        [ before === Left ResultOutOfRange
        , entries === before
        ]

-- | Selection of every or no note follows the same exact balance contract.
propSelectionExtremes :: Property
propSelectionExtremes =
    let original =
            [ (0, (Yen, Cash), Not, 0.1)
            , (1, (Yen, Cash), Not, 0.2)
            , (9, (Dollar, Cash), Hat, 4)
            ]
        none = fmap (multiset . rows) (carryBefore (const False) 12 (build original))
        allEntries = fmap (multiset . rows) (carryBefore (const True) 12 (build original))
        expectedAll =
            [ (12, (Yen, Cash), Not, fromRational
                (toRational (0.1 :: Double) + toRational (0.2 :: Double)))
            , (12, (Dollar, Cash), Hat, 4)
            ]
    in conjoin
        [ none === Right (multiset original)
        , allEntries === Right (multiset expectedAll)
        ]

-- | K4: a selected complete base whose rounded net exceeds Double fails.
testOverflow :: IO ()
testOverflow = do
    let maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971 :: Double
        original =
            [ (0, (Yen, Cash), Not, maximumFinite)
            , (1, (Yen, Cash), Not, maximumFinite)
            ]
        carried = carryBefore (< 3) 9 (build original)
        additions = carryEntries (< 3) 9 (build original)
    unless (fmap (const ()) carried == fmap (const ()) additions) $
        failTest "carryEntries and carryBefore disagree on overflow"
    case carried of
        Left ResultOutOfRange -> pure ()
        Left failure     -> failTest ("unexpected overflow error: " ++ show failure)
        Right _          -> failTest "overflowing selected side sum succeeded"

-- | K1: side overflow and a tiny addend still succeed when the rounded net is finite.
testExpandedRange :: IO ()
testExpandedRange = do
    let maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971 :: Double
        leastSubnormal = encodeFloat 1 (-1074) :: Double
        originals =
            [ [(0, (Yen, Cash), Not, maximumFinite)
              ,(1, (Yen, Cash), Not, maximumFinite)
              ,(2, (Yen, Cash), Hat, maximumFinite)]
            , [(0, (Yen, Cash), Not, maximumFinite)
              ,(1, (Yen, Cash), Not, leastSubnormal)]
            ]
    mapM_ (\original -> do
        let journal = build original
        case (carryBefore (< 3) 9 journal, carryEntries (< 3) 9 journal) of
            (Right carried, Right additions) -> do
                unless (fmap (castDoubleToWord64 . valueOf) (rows carried)
                    == [castDoubleToWord64 maximumFinite]) $
                    failTest "K1 expanded range has wrong rounded net"
                unless (all (\(_, _, _, value) -> not (isInfinite value)) (rows additions)) $
                    failTest "K1 carry entries contain infinity"
            failures -> failTest (show failures)) originals
  where
    valueOf :: Row -> Double
    valueOf (_, _, _, value) = value

-- | K2-K3: decimal carry preserves exact balances and the replacement decomposition.
propDecimalCarry :: Property
propDecimalCarry = forAll rowsGen $ \original ->
    let journal = foldMap posting original
        posting :: Row -> Journal Int MoneyDecimal (HatBase Part)
        posting (note, coordinates, side, value) =
            (fromRational (toRational value) .@ (side :< coordinates)) .| note
        scalarRows :: HatVal v => Journal Int v (HatBase Part) -> [(Int, Part, Hat, v)]
        scalarRows input = concatMap entries
                         $ HashMap.toList
                         $ Journal.toMap input
          where
            entries :: HatVal v => (Int, Alg v (HatBase Part)) -> [(Int, Part, Hat, v)]
            entries (note, algebra) = foldEntries
                (\previous value (side :< coordinates) ->
                    (note, coordinates, side, value) : previous) [] algebra
        exactBalances :: Journal Int MoneyDecimal (HatBase Part) -> Map.Map Part Rational
        exactBalances = Map.fromListWith (+) . fmap contribution . scalarRows
        contribution :: (Int, Part, Hat, MoneyDecimal) -> (Part, Rational)
        contribution (_, coordinates, side, value)
            | side == Hat = (coordinates, negate (toRational value))
            | otherwise   = (coordinates, toRational value)
    in case (carryEntries (< 3) 9 journal, carryBefore (< 3) 9 journal) of
        (Right additions, Right replaced) ->
            let decomposed = Journal.filterWithNote (\note _ -> note >= 3)
                    (journal <> additions)
            in conjoin
                [ property $ all (== 0) $ Map.elems $ Map.unionWith (-)
                    (exactBalances journal) (exactBalances (journal <> additions))
                , property $ all (== 0) $ Map.elems $ Map.unionWith (-)
                    (exactBalances journal) (exactBalances replaced)
                , multiset (scalarRows replaced) === multiset (scalarRows decomposed)
                ]
        failures -> counterexample (show failures) False

-- | K5: all selected inputs are checked before rounding, in a fixed priority.
propFailurePriority :: Property
propFailurePriority = forAll (shuffle [0 :: Int, 1, 2, 3, 4]) $ \order ->
    let maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971 :: Double
        invalid = [(HatNot, 1), (Not, 0 / 0), (Hat, -1)
                  ,(Not, maximumFinite), (Not, maximumFinite)]
        assemble :: [(Hat, Double)] -> TestJournal
        assemble postings = Journal.fromMap $ HashMap.fromList
            [ (note, value `Internal.Single` (side :< (Yen, Cash)))
            | (note, (side, value)) <- zip order postings ]
        check :: [(Hat, Double)] -> CarryError -> Property
        check postings expected = conjoin
            [ fmap (const ()) (carryBefore (const True) 9 (assemble postings)) === Left expected
            , fmap (const ()) (carryEntries (const True) 9 (assemble postings)) === Left expected
            ]
    in conjoin
        [ check invalid WildcardSide
        , check (drop 1 invalid) NonFiniteValue
        , check (drop 2 invalid) NegativeValue
        , check (drop 3 invalid) ResultOutOfRange
        ]

-- | K5: raw zero HatNot is absent from both the net and reversal.
testZeroWildcard :: IO ()
testZeroWildcard = do
    let wildcardJournal = Journal.fromMap $ HashMap.singleton 0
            (0 `Internal.Single` (HatNot :< (Yen, Cash))) :: TestJournal
        input = wildcardJournal <> build [(1, (Yen, Cash), Not, 3)]
        expected = build [(9, (Yen, Cash), Not, 3)]
    unless (fmap (multiset . rows) (carryBefore (< 3) 9 input)
        == Right (multiset (rows expected))) $ failTest "zero wildcard carryBefore"
    case carryEntries (< 3) 9 input of
        Left failure -> failTest (show failure)
        Right additions -> unless
            (multiset (rows additions) == multiset
                [(1, (Yen, Cash), Hat, 3), (9, (Yen, Cash), Not, 3)]) $
            failTest "zero wildcard reversal"

-- | Distinct concrete elements can share a hash. The wildcard is a stored value.
newtype Key = Key Int deriving (Eq, Ord, Show)

instance Element Key where
    wildcard = Key 0

instance Hashable Key where
    hashWithSalt salt (Key key) = hashWithSalt salt (key `mod` 3)

-- | Supply the source terms separately from the journal for both Rational oracles.
groupedInput :: forall v. HatVal v
             => Bool
             -> (Integer -> v)
             -> (Journal Int v (HatBase (Key, Key)), [((Key, Key), Hat, v)])
groupedInput collide value = (book, concat batches)
  where
    first :: (Key, Key)
    first = (wildcard, Key 1)

    second :: (Key, Key)
    second = (wildcard, Key number)
      where
        number :: Int
        number
            | collide   = 4
            | otherwise = 2

    third :: (Key, Key)
    third = (Key 1, Key 1)

    batches :: [[((Key, Key), Hat, v)]]
    batches =
        [ [(first, Not, value 3)]
        , [(third, Hat, value 7), (second, Not, value 2)]
        , [ (first, Not, value (2 ^ (53 :: Int)))
          , (first, Not, value 1)
          , (first, Not, value 1)
          , (first, Hat, value 3)
          , (third, Not, value 7)
          ] ++ replicate 5 (second, Hat, value 1)
        , [(second, Hat, value 1)]
        ]

    term :: ((Key, Key), Hat, v) -> Alg v (HatBase (Key, Key))
    term (key, side, amount) = amount .@ (side :< key)

    note :: [((Key, Key), Hat, v)] -> Alg v (HatBase (Key, Key))
    note [entry] = term entry
    note entries = Algebra.sigma entries term

    book :: Journal Int v (HatBase (Key, Key))
    book = Journal.fromMap
         $ HashMap.fromList
         $ zip [1..]
         $ map note batches

-- | Check both construction paths, including the scale retained by decimal sums.
testGrouped :: IO ()
testGrouped = forM_ [False, True] $ \collide -> do
    let (book, entries) = groupedInput collide (fromInteger :: Integer -> Double)
        first :: (Key, Key)
        first = (wildcard, Key 1)

        keys :: [(Key, Key)]
        keys = Map.keys (Map.fromList [(key, ()) | (key, _, _) <- entries])

        hashes :: Map.Map Int ()
        hashes = Map.fromList [(hash key, ()) | key <- keys]

        repeated :: [Double]
        repeated = [amount | (key, Not, amount) <- entries, key == first]

        sizes :: [Int]
        sizes = map (length . Algebra.toList)
              $ HashMap.elems
              $ Journal.toMap book

        rounded :: Double
        rounded = fromRational
                $ sum
                $ map toRational
                $ drop 1 repeated

    unless ((Map.size hashes < length keys) == collide
        && first `elem` keys
        && all (`elem` sizes) [1, 2, 10]
        && any (\(key, side, _) -> key == first && side == Hat) entries
        && sum (drop 1 repeated) /= rounded) $
        failTest "grouped input lost collision, note size, side or rounding coverage"
    check collide (fromInteger :: Integer -> Double) (const True)
    check collide (fromInteger :: Integer -> MoneyDouble) (const True)
    check collide decimal (\(MoneyDecimal (Decimal places _)) -> places == 2)
  where
    decimal :: Integer -> MoneyDecimal
    decimal 1      = MoneyDecimal (Decimal 2 100)
    decimal number = MoneyDecimal (Decimal 1 (10 * number))

    signed :: Hat -> Rational -> Rational
    signed Hat = negate
    signed _   = id

    sideOf :: Rational -> Hat
    sideOf amount
        | amount < 0 = Hat
        | otherwise  = Not

    check :: forall v. (HatVal v, Real v) => Bool -> (Integer -> v) -> (v -> Bool) -> IO ()
    check collide value validScale = do
        let (book, entries) = groupedInput collide value
            totals :: Map.Map (Key, Key) Rational
            totals = Map.fromListWith (+)
                [ (key, signed side (toRational amount))
                | (key, side, amount) <- entries
                ]

            expected :: [((Key, Key), Hat, v)]
            expected =
                [ (key, sideOf net, fromRational (abs net))
                | (key, net) <- Map.toList totals
                , net /= 0
                ]

        unless (0 `elem` totals) $ failTest "missing cancellation"
        forM_ [carryBefore, carryEntries] $ \carry ->
            case carry (const True) 9 book of
                Left err     -> failTest (show err)
                Right result -> case HashMap.lookup 9 (Journal.toMap result) of
                    Nothing   -> failTest "grouped net: missing carry note 9"
                    Just note -> do
                        let actual :: [((Key, Key), Hat, v)]
                            actual = [(k, h, v) | v :@ (h :< k) <- Algebra.toList note]
                        unless (multiset actual == multiset expected
                            && all (\(_, _, v) -> validScale v) actual) $
                            failTest "grouped net or scale differs from Rational oracle"

-- | An exact net keeps the most decimal places of its nonzero inputs.
testDecimalPlaces :: IO ()
testDecimalPlaces = forM_ books $ \(caseName, book) ->
    case carryBefore (const True) 9 book of
        Right result -> case HashMap.lookup 9 (Journal.toMap result) of
            Nothing      -> failTest ("missing carry note 9: " ++ caseName)
            Just carried -> case Algebra.toList carried of
                [MoneyDecimal (Decimal 2 100) :@ _] -> pure ()
                _                                   -> failTest ("decimal places: " ++ caseName)
        Left _       -> failTest ("decimal places: " ++ caseName)
  where
    books :: [(String, Journal Int MoneyDecimal (HatBase (Key, Key)))]
    books =
        [ ("zero beside another value", note [] [one, zero] .| 1)
        , ("zero alone on the Hat side", (note [] [one] .| 1) <> (note [zero] [] .| 2))
        , ("zero alone on the Not side", (note [] [one] .| 1) <> (note [] [zero] .| 2))
        , ("values that cancel in their note", (note [] [tenth] .| 1) <> (note [one] [one] .| 2))
        ]
    tenth :: MoneyDecimal
    tenth = MoneyDecimal (Decimal 1 10)
    one :: MoneyDecimal
    one = MoneyDecimal (Decimal 2 100)
    zero :: MoneyDecimal
    zero = MoneyDecimal (Decimal 6 0)

    -- Raw construction keeps zero values, which '.@' drops.
    note :: [MoneyDecimal] -> [MoneyDecimal] -> Alg MoneyDecimal (HatBase (Key, Key))
    note hatValues notValues = Internal.linerFromMap
                             $ HashMap.singleton (Key 1, Key 1)
                             $ Internal.Pair (Seq.fromList hatValues) (Seq.fromList notValues)

-- | Hold the given Hat and Not values on one base of a two-base note.
-- Raw construction keeps invalid and zero values, which '.@' rejects or drops.
pairNote :: [Double] -> [Double] -> Journal Int Double (HatBase (Key, Key))
pairNote hatValues notValues = Internal.linerFromMap pairs .| 1
  where
    pairs :: HashMap.HashMap (Key, Key) (Internal.Pair Double)
    pairs = HashMap.fromList
        [ ((Key 1, Key 1), first)
        , ((Key 2, Key 2), second)
        ]

    first :: Internal.Pair Double
    first = Internal.Pair (Seq.fromList hatValues) (Seq.fromList notValues)

    second :: Internal.Pair Double
    second = Internal.Pair Seq.empty (Seq.fromList [1, 2])

-- | Invalid values alone, beside valid ones, and beside one of another priority.
invalidPairs :: [(CarryError, [Double], [Double])]
invalidPairs =
    [ (NonFiniteValue, [-1], [0 / 0])
    , (NonFiniteValue, [0 / 0], [-1])
    ] ++
    [ (failure, hatValues, notValues)
    | (value, failure) <- [(0 / 0, NonFiniteValue), (1 / 0, NonFiniteValue), (-1, NegativeValue)]
    , (hatValues, notValues) <-
        [([value], []), ([], [value]), ([1, value], [1]), ([1], [1, value])]
    ]

-- | Check both sides of a note that holds several bases, not only single postings.
testInvalidPairs :: IO ()
testInvalidPairs =
    forM_ invalidPairs $ \(failure, hatValues, notValues) ->
    forM_ [carryBefore, carryEntries] $ \carry -> do
        let book :: Journal Int Double (HatBase (Key, Key))
            book = pairNote hatValues notValues

            carried :: Either CarryError (Journal Int Double (HatBase (Key, Key)))
            carried = carry (const True) 9 book
        unless (void carried == Left failure) $
            failTest "invalid value in a note with several bases"

-- | A hash collision takes a separate path, which must report the same overflow.
testCollisionOverflow :: IO ()
testCollisionOverflow = forM_ [carryBefore, carryEntries] $ \carry -> do
    let carried :: Either CarryError (Journal Int Double (HatBase (Key, Key)))
        carried = carry (const True) 9 book
    unless (void carried == Left ResultOutOfRange) $
        failTest "overflow beside a hash collision"
  where
    book :: Journal Int Double (HatBase (Key, Key))
    book = Algebra.sigma [(Key 1, large), (Key 1, large), (Key 4, 1)] posting .| 1
    large :: Double
    large = encodeFloat 1 1023

    posting :: (Key, Double) -> Alg Double (HatBase (Key, Key))
    posting (key, value) = value .@ (Not :< (key, key))

-- | Report a deterministic acceptance failure and stop the suite.
failTest :: String -> IO ()
failTest message = do
    putStrLn ("[FAIL] journal carry: " ++ message)
    exitFailure

-- | Run journal carry properties as part of the package test suite.
runTests :: IO ()
runTests = do
    testGrouped
    testDecimalPlaces
    testInvalidPairs
    testCollisionOverflow
    quickProperty 500 "carry" propCarry
    quickProperty 500 "carry decomposition" propCarryEntriesDecomposition
    quickProperty 500 "carry balance" propCarryEntriesBalance
    quickProperty 1 "carry zero" propZeroAndExistingNote
    quickProperty 1 "carry collision" propCarryNoteCollision
    quickProperty 1 "carry entries collision" propCarryEntriesCollision
    quickProperty 1 "carry error parity" propCarryEntriesFailureParity
    quickProperty 1 "carry selection" propSelectionExtremes
    testOverflow
    testExpandedRange
    quickProperty 500 "K2-K3 decimal carry" propDecimalCarry
    quickProperty 200 "K5 failure priority" propFailurePriority
    testZeroWildcard
    putStrLn "[PASS] journal carry (retention, rounding, zero, and carry note)"

-- | Run one named QuickCheck property and fail on a counterexample.
quickProperty :: Testable property => Int -> String -> property -> IO ()
quickProperty count label proposition = do
    result <- quickCheckWithResult stdArgs { maxSuccess = count, chatty = False } proposition
    unless (isSuccess result) $ failTest (label ++ ": " ++ output result)
