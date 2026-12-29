{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Compare accounting transfers and their journal lifting with the original
-- posting-by-posting fold, including error precedence and raw term order.
module Transfer.EntriesOracleSpec (runTests, TestBase, ownerId, genAmount, observe) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (unless)
import Data.Either (isLeft)
import qualified Data.HashMap.Strict as HashMap
import Data.List (find, foldl', tails)
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Proxy (Proxy(..))
import Data.Ratio ((%))
import qualified Data.Set as Set
import ExchangeAlgebra.Accounting.Account (AccountTitles(..), AccountVocabulary(vocabSpec))
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Accounting.Transfer
import ExchangeAlgebra.Algebra hiding (filter, map)
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import qualified ExchangeAlgebra.Journal.Core as Journal
import System.Exit (exitFailure)
import Test.QuickCheck hiding (collect, label)

-- | The constant-hash fixture in Algebra.ProjWildcardSpec is private. Use the
-- same hash with an account title so these collisions reach accounting transfers.
newtype Owner = Owner Int deriving (Eq, Ord, Show)

instance Hashable Owner where
    hashWithSalt salt _ = salt

-- | The source and destination of a test row.
type Part = (AccountTitles, Wild Owner)

-- | Definition 1 written out for 'Part', apart from the library's matching.
selects :: Part -> Part -> Bool
selects (title, owner) (entryTitle, entryOwner) =
    (title == AccountTitle || title == entryTitle) && (owner == Wild || owner == entryOwner)

-- | A test account and owner with its Hat/Not side.
type TestBase = HatBase Part

instance ExBaseClass TestBase

-- | TransferRow is abstract. Keep its construction arguments for the reference
-- and pass exactly those rows through public validation for the implementation.
data Row = Row Part Part TransferShare deriving (Eq, Show)

-- | Build a row using the same arguments supplied to the reference.
publicRow :: Row -> TransferRow TestBase
publicRow (Row source target share) = source .-> target |% share

-- | Copied from Accounting.Transfer at 0fdcae5, lines 332-477. The test-local
-- row exposes the fields used below. 'selects' replaces the library's matching.
-- The flag records whether any Portion row emitted a term.
referenceTransferEntriesWith :: forall v. HatVal v
                    => Rounding v
                    -> [Row]
                    -> Alg v TestBase
                    -> Either (TransferError TestBase) (Alg v TestBase, Bool)
referenceTransferEntriesWith rounding rows ledger =
    case Set.lookupMin wildcards of
        Just source -> Left (WildcardPosting source)
        Nothing -> case Map.lookupMin invalid of
            Just (source, failure) -> Left (InvalidPosting source failure)
            Nothing -> case process rows balances of
                (unclassified, failures, entries, emittedPortion) -> case Set.lookupMin unclassified of
                    Just source -> Left (UnclassifiedAccount source)
                    Nothing -> case failures of
                        failure : _ -> Left failure
                        [] -> Right (entries, emittedPortion)
  where
    -- Only selected input postings enter these exact, separate side totals.
    (_, wildcards, invalid, balances) =
        foldEntries collect (Map.empty, Set.empty, Map.empty, Map.empty) ledger

    collect :: (Map.Map TestBase Bool, Set.Set TestBase, Map.Map TestBase ValueError, Map.Map TestBase (Accum v, Accum v))
            -> v
            -> TestBase
            -> (Map.Map TestBase Bool, Set.Set TestBase, Map.Map TestBase ValueError, Map.Map TestBase (Accum v, Accum v))
    collect (selection, wildcardBases, invalidBases, totals) value posting
        | not isSelected = (nextSelection, wildcardBases, invalidBases, totals)
        | otherwise = (nextSelection, nextWildcards, nextInvalid, nextTotals)
      where
        source = merge Not (base posting)
        isSelected :: Bool
        isSelected = Map.findWithDefault (any selectsPosting rows) source selection
        nextSelection :: Map.Map TestBase Bool
        nextSelection = Map.insert source isSelected selection

        selectsPosting :: Row -> Bool
        selectsPosting (Row patternBase _ _) = selects patternBase (base posting)

        nextWildcards :: Set.Set TestBase
        nextWildcards
            | hat posting == HatNot && value /= zeroValue = Set.insert source wildcardBases
            | otherwise = wildcardBases

        nextInvalid :: Map.Map TestBase ValueError
        nextInvalid = case valueError value of
            Nothing -> invalidBases
            Just failure -> Map.insertWith preferNonFinite source failure invalidBases

        nextTotals :: Map.Map TestBase (Accum v, Accum v)
        nextTotals = case (hat posting, valueError value) of
            (Hat, Nothing) -> addTotal source (addAccum value emptyAccum, emptyAccum) totals
            (Not, Nothing) -> addTotal source (emptyAccum, addAccum value emptyAccum) totals
            (HatNot, Nothing) -> addTotal source (emptyAccum, emptyAccum) totals
            _ -> totals

    preferNonFinite :: ValueError -> ValueError -> ValueError
    preferNonFinite NonFiniteValue _ = NonFiniteValue
    preferNonFinite _ NonFiniteValue = NonFiniteValue
    preferNonFinite _ _ = NegativeValue

    addTotal :: TestBase
             -> (Accum v, Accum v)
             -> Map.Map TestBase (Accum v, Accum v)
             -> Map.Map TestBase (Accum v, Accum v)
    addTotal = Map.insertWith mergeTotals

    mergeTotals :: (Accum v, Accum v) -> (Accum v, Accum v) -> (Accum v, Accum v)
    mergeTotals (firstHat, firstNot) (secondHat, secondNot) =
        (mergeAccum firstHat secondHat, mergeAccum firstNot secondNot)

    -- Continue after a rounding failure so an unclassified account anywhere
    -- in the table still has priority. No partial entries escape this function.
    process :: [Row]
            -> Map.Map TestBase (Accum v, Accum v)
            -> (Set.Set TestBase, [TransferError TestBase], Alg v TestBase, Bool)
    process [] _ = (Set.empty, [], Zero, False)
    process (row@(Row patternBase targetPattern share) : remaining) totals =
        let selected :: [(TestBase, (Accum v, Accum v))]
            selected = [(source, amounts)
                       | (source, amounts) <- Map.toAscList totals
                       , selects patternBase (base source)]
            (unclassified, failures, entries, nextTotals) =
                foldl' move (Set.empty, [], Zero, totals) selected
            (laterUnclassified, laterFailures, laterEntries, laterPortion) = process remaining nextTotals
        in ( Set.union unclassified laterUnclassified
           , failures ++ laterFailures
           , entries .+ laterEntries
           , (share /= Relabel && not (isZero entries)) || laterPortion )
      where
        move :: (Set.Set TestBase, [TransferError TestBase], Alg v TestBase, Map.Map TestBase (Accum v, Accum v))
             -> (TestBase, (Accum v, Accum v))
             -> (Set.Set TestBase, [TransferError TestBase], Alg v TestBase, Map.Map TestBase (Accum v, Accum v))
        move (unclassified, failures, entries, current) (source, (hatTotal, notTotal))
            | not (null unknown) =
                (Set.union unclassified (Set.fromList unknown), failures, entries, current)
            | otherwise = case signAccum net of
                Just EQ -> (unclassified, failures, entries, current)
                Just LT -> emit (toHat source) (negateAccum net)
                Just GT -> emit source net
                Nothing -> (unclassified, failures ++ [UnroundableAmount (publicRow row) source], entries,
                            current)
          where
            target :: TestBase
            target = merge Not (ignoreWildcard (base source) targetPattern)
            unknown :: [TestBase]
            unknown = [postingBase | postingBase <- [source, target]
                                  , isNothing (vocabSpec (getAccountTitle postingBase))]
            net :: Accum v
            net = mergeAccum notTotal (negateAccum hatTotal)

            emit :: TestBase
                 -> Accum v
                 -> (Set.Set TestBase, [TransferError TestBase], Alg v TestBase, Map.Map TestBase (Accum v, Accum v))
            emit balanceBase amount = case movedValues of
                Nothing -> (unclassified, failures ++ [UnroundableAmount (publicRow row) source], entries,
                            current)
                Just values ->
                    let additions :: Alg v TestBase
                        additions = mconcat [ (value .@ revHat balanceBase)
                                          .+ (value .@ destination)
                                           | value <- values, value > zeroValue ]
                        next :: Map.Map TestBase (Accum v, Accum v)
                        next = foldl' feed current values
                    in (unclassified, failures, entries .+ additions, next)
              where
                destination :: TestBase
                destination
                    | whichSide source == whichSide target = merge (hat balanceBase) (base target)
                    | otherwise = merge (hat (revHat balanceBase)) (base target)

                movedValues :: Maybe [v]
                movedValues = case share of
                    Relabel -> splitAccum amount
                    Portion numerator denominator ->
                        fmap (: []) (roundScaled rounding (numerator % denominator) amount)

                feed :: Map.Map TestBase (Accum v, Accum v) -> v -> Map.Map TestBase (Accum v, Accum v)
                feed accumulated value
                    | value == zeroValue || not (any selectsDestination remaining) = accumulated
                    | hat destination == Hat =
                        addTotal target (addAccum value emptyAccum, emptyAccum) accumulated
                    | otherwise =
                        addTotal target (emptyAccum, addAccum value emptyAccum) accumulated

                selectsDestination :: Row -> Bool
                selectsDestination (Row nextPattern _ _) =
                    selects nextPattern (base destination)

-- | Observe raw terms as well as the structural Eq instance. Decimal scale
-- survives in the printed scalar even though numeric equality ignores it.
observe :: (HatVal v, HatBaseClass b) => Alg v b -> (Alg v b, [(v, b, String)])
observe algebra = (algebra, reverse (foldEntries append [] algebra))
  where
    append acc value posting = (value, posting, show value) : acc

-- | A concrete owner distinct from the wildcard.
ownerId :: Int -> Wild Owner
ownerId = Exactly . Owner

-- | Walk distinct titles in order so the generated rows pass validation.
genRows :: Gen [Row]
genRows = do
    count <- chooseInt (0, 4)
    titles <- shuffle [Cash, Deposits, Products, Sales, Purchases]
    traverse makeRow (take count (zip titles (drop 1 titles)))
  where
    makeRow (source, target) = do
        patternOwner <- elements [Wild, ownerId 1, ownerId 2]
        targetOwner <- elements [Wild, ownerId 1, ownerId 2]
        share <- elements [Relabel, Portion 1 2, Portion 2 3, Portion 1 1]
        pure (Row (source, patternOwner) (target, targetOwner) share)

-- | Include fractional values and a power of two at the binary64 precision limit.
genAmount :: HatVal v => Gen v
genAmount = fromRational <$> elements [1, 2, 1 % 10, 1 % 100, 9007199254740992]

-- | Public ledgers plus cancellation and many-base fixtures. Each owner hash
-- collides with every other concrete owner's hash on the same account.
genLedger :: HatVal v => Gen (Alg v TestBase)
genLedger = do
    value <- genAmount
    part <- (,) <$> elements [Cash, Deposits, Products, Sales, Purchases]
                <*> elements [Wild, ownerId 1, ownerId 2]
    side <- elements [Hat, Not]
    frequency
        [ (2, pure Zero)
        , (3, pure (value .@ side :< part))
        , (3, pure (fromList [v .@ h :< part | h <- [Hat, Not], v <- [value, 2]]))
        , (1, pure (fromList [value .@ side :< (Cash, ownerId i) | i <- [1..200]]))
        , (6, do
              count <- chooseInt (2, 30)
              fromList <$> vectorOf count (do
                  v <- genAmount
                  h <- elements [Not, Hat]
                  title <- elements [Cash, Deposits, Sales, Products, Purchases]
                  key <- elements [Wild, ownerId 1, ownerId 2, ownerId 3]
                  pure (v .@ h :< (title, key))))
        ]

-- | Mix independent tables and ledgers with two selected bases that emit
-- distinct amounts to one destination, so the order there is observable.
genLedgerCase :: HatVal v => Gen ([Row], Alg v TestBase, Rounding v)
genLedgerCase = frequency
    [ (3, (,,) <$> genRows <*> genLedger <*> elements [Nearest, ToMultipleOf 1, ToMultipleOf 0.01])
    , (2, do
          source <- elements [Products, Purchases, Deposits]
          target <- elements [Cash, Sales]
          side <- elements [Hat, Not]
          k <- chooseInteger (1, 1000)
          denominator <- elements [2, 2, 2, 3]
          let row = Row (source, Wild) (target, ownerId 3) (Portion 1 denominator)
              first = side :< (source, ownerId 1)
              second = side :< (source, ownerId 2)
              -- Both balances are even and neither is divisible by three.
              amount = fromInteger (6 * k + 2)
              ledger = (amount + 1) .@ first
                    .+            1 .@ revHat first
                    .+ (2 * amount) .@ second
          pure ([row], ledger, Nearest))
    ]

-- | Fix the note groups independently of transferEntriesByWith. Each target
-- receives one application of the frozen fold, after its source notes combine.
referenceJournal :: HatVal v => Rounding v -> [Row] -> Journal.Journal Int v TestBase
                 -> (Int -> Int) -> Either (TransferJournalError Int TestBase) (Journal.Journal Int v TestBase)
referenceJournal rounding rows journal target =
    case find (\n -> Set.member n targets && target n /= n) (Set.toAscList (Set.fromList notes)) of
        Just n -> Left (TransferNoteMoves n (target n))
        Nothing -> mconcat <$> traverse apply (Set.toAscList targets)
  where
    notes = HashMap.keys (Journal.toMap journal)
    targets = Set.fromList (map target notes)
    apply n =
        let group = Journal.filterWithNote (\m _ -> target m == n) journal
        in case referenceTransferEntriesWith rounding rows (Journal.toAlg group) of
            Left err -> Left (TransferFailed n err)
            Right (entries, _) -> Right (entries Journal..| n)

-- | Compare the error or the raw terms under each output note.
compareJournal :: HatVal v
               => Either (TransferJournalError Int TestBase) (Journal.Journal Int v TestBase)
               -> Either (TransferJournalError Int TestBase) (Journal.Journal Int v TestBase)
               -> Property
compareJournal actual expected =
    fmap (fmap observe . Journal.toMap) actual === fmap (fmap observe . Journal.toMap) expected

-- | Check coverage on the actual rows, distinct bases, side totals and journal
-- map. The same generators and thresholds run for each value type.
propLedger :: forall v. HatVal v => Proxy v -> Property
propLedger _ = checkCoverage $
    forAll (genLedgerCase :: Gen ([Row], Alg v TestBase, Rounding v)) $ \(rows, ledger, rounding) ->
    forAll (chooseInt (0, 3)) $ \grouping ->
    forAll genAmount $ \extra ->
    let sides = foldEntries group Map.empty ledger
        group acc v (h :< key) = Map.insertWith (++) key [(h, v)] acc
        keys = Map.keys sides
        isSource key = any (\(Row source _ _) -> selects source key) rows
        sourceWild (Row source _ _) = haveWildcard source
        targetWild (Row _ target _) = haveWildcard target
        shares = [share | Row _ _ share <- rows]
        chained = or [ selects later (ignoreWildcard key target)
                     | Row source target _ : rest <- tails rows
                     , key <- keys, selects source key
                     , Row later _ _ <- rest ]
        bothMany xs = all (\h -> length (filter ((== h) . fst) xs) >= 2) [Hat, Not]
        balanced xs = sumValues [v | (Hat, v) <- xs] == sumValues [v | (Not, v) <- xs]
        journal = (ledger Journal..| (1 :: Int))
               .+ (extra .@ Not :< (Cash, ownerId 1) Journal..| 2)
               .+ (extra .@ Hat :< (Sales, ownerId 1) Journal..| 3)
        noteCount = HashMap.size (Journal.toMap journal)
        target n = case grouping of
            0 -> n
            1 -> 4
            2 -> if n == 1 then 2 else n
            _ -> n + 1
        expected = referenceTransferEntriesWith rounding rows ledger
        expectedJournal = referenceJournal rounding rows journal target
        single = case ledger of
            _ :@ _ -> True
            _ -> False
    in cover 30 (either (const False) (not . isZero . fst) expected) "Right with terms"
     $ cover 10 (either (const False) snd expected) "Right with Portion terms"
     $ cover 5 (isLeft expected) "Left"
     $ cover 30 (either (const False) (any (not . isZero) . Journal.toMap) expectedJournal) "journal Right with terms"
     $ cover 5 (null rows) "0 rows"
     $ cover 5 (length rows == 1) "1 row"
     $ cover 10 (length rows >= 3) "3+ rows"
     $ cover 10 (any sourceWild rows) "from wildcard"
     $ cover 10 (any targetWild rows) "to wildcard"
     $ cover 5 (elem Relabel shares && any (/= Relabel) shares) "both shares"
     $ cover 2 chained "reachable chain"
     $ cover 5 (null keys) "empty ledger"
     $ cover 5 single "Single"
     $ cover 5 (any isSource keys && any (not . isSource) keys) "selected and missed"
     $ cover 5 (any bothMany (Map.elems sides)) "multiple terms on both sides"
     $ cover 5 (any balanced (Map.elems sides)) "zero balance"
     $ cover 5 (any haveWildcard keys) "ledger wildcard"
     $ cover 2 (length keys >= 200) "200+ bases"
     $ cover 8 (Set.size (Set.fromList (map hash keys)) < length keys) "hash collision"
     $ cover 5 (noteCount == 2) "2 notes"
     $ cover 25 (noteCount == 3) "3 notes"
     $ case mkTransferTable (map publicRow rows) of
        Left err -> counterexample (show err) False
        Right table -> conjoin
            [ fmap observe (transferEntriesWith rounding table ledger)
              === fmap (observe . fst) expected
            , compareJournal (transferEntriesByWith rounding target table journal) expectedJournal
            ]

-- | Select by owner so the wildcard account in the ledger is a selected,
-- unclassified source. The destination's concrete owner keeps the table valid.
errorRow :: Row
errorRow = Row (wildcard, ownerId 1) (Deposits, ownerId 2) (Portion 1 3)

-- | Include raw Single errors and pairs with competing errors.
genErrors :: Gen (Alg Double TestBase)
genErrors = do
    side <- elements [Hat, Not]
    let single value h title = Internal.Single value (h :< (title, ownerId 1))
    oneof
        [ do h <- elements [Hat, Not, HatNot]
             pure (single 0 h wildcard)
        , do v <- elements [1, -1, 0/0]
             pure (single v HatNot Cash)
        , do v <- elements [0/0, 1/0, -1]
             pure (single v side Cash)
        , fromList <$> shuffle [single (-1) side Cash, single (1/0) side Cash]
        , pure (1 .@ side :< (wildcard, ownerId 1))
        , pure (1 .@ side :< (Cash, ownerId 1))
        , pure (1 .@ side :< (wildcard, ownerId 1) .+ 1 .@ side :< (Cash, ownerId 1))
        , pure (Internal.Single (-1) (side :< (Cash, ownerId 2)))
        ]

-- | Compare the exact error constructor, base, and rounding row.
propErrors :: Property
propErrors = checkCoverage $ forAll genErrors $ \ledger ->
    let rows = [errorRow]
        rounding = ToMultipleOf 1
        postings = foldEntries (\acc v b -> (v,b):acc) [] ledger
        vs = map fst postings
        zeroSide h = case ledger of
            v :@ b -> v == 0 && hat b == h
            _ -> False
        sameBase = or [base b == base c | (v,b) <- postings, isInfinite v,
                                          (w,c) <- postings, w < 0]
        ref = fmap fst (referenceTransferEntriesWith rounding rows ledger)
        unclassified = case ref of
            Left (UnclassifiedAccount _) -> True
            _ -> False
        unroundable = case ref of
            Left (UnroundableAmount _ _) -> True
            _ -> False
        wildcardSide = any (\(v,b) -> hat b == HatNot && v /= 0) postings
        multiple = (wildcardSide && any isErrorValue vs) ||
                   (any ((== wildcard) . getAccountTitle . snd) postings &&
                    any ((== Cash) . getAccountTitle . snd) postings)
        journal = (ledger Journal..| (1 :: Int))
               .+ (1 .@ Not :< (Cash, ownerId 2) Journal..| 2)
               .+ (1 .@ Not :< (Sales, ownerId 2) Journal..| 3)
    in cover 1 (zeroSide Hat) "zero Single Hat"
     $ cover 1 (zeroSide Not) "zero Single Not"
     $ cover 1 (zeroSide HatNot) "zero Single HatNot"
     $ cover 5 wildcardSide "nonzero HatNot"
     $ cover 2 (any isNaN vs) "NaN"
     $ cover 5 (any isInfinite vs) "+infinity"
     $ cover 5 (any (< 0) vs) "negative"
     $ cover 4 sameBase "nonfinite and negative on one base"
     $ cover 4 unclassified "unclassified"
     $ cover 4 unroundable "unroundable"
     $ cover 4 multiple "competing error kinds"
     $ case mkTransferTable (map publicRow rows) of
        Left err -> counterexample (show err) False
        Right table -> conjoin
            [ fmap observe (transferEntriesWith rounding table ledger) === fmap observe ref
            -- Journal.toAlg checks the side while building a Pair, before
            -- either transfer fold can read this malformed nonzero Single.
            , if wildcardSide
              then ioProperty $ do
                  outcome <- try (evaluate (transferEntriesByWith rounding id table journal))
                  pure $ case outcome of
                      Left (err :: ErrorCall) ->
                          takeWhile (/= '\n') (displayException err) === "called HatNot"
                      Right _ -> counterexample "expected journal to reject raw HatNot" False
              else compareJournal (transferEntriesByWith rounding id table journal)
                                  (referenceJournal rounding rows journal id)
            ]

-- | Overlap can only be observed at table construction. Supply a concrete
-- common witness for the two patterns and check the exact rejected rows.
propOverlap :: Property
propOverlap = forAll (chooseInt (1, 100)) $ \i ->
    let key = (Cash, ownerId i)
        first = Row (Cash, Wild) (Products, Wild) Relabel
        second = Row key (Deposits, Wild) (Portion 1 2)
    in mkTransferTable (map publicRow [first, second])
        === Left (OverlappingRows (publicRow first) (publicRow second))

-- | Hand-written entries and errors independent of the copied fold.
testExamples :: IO ()
testExamples = do
    let cash = (Cash, ownerId 1)
        deposits = (Deposits, ownerId 1)
        products = (Products, ownerId 1)
        unknown = (wildcard, ownerId 1)
        chain = [Row cash deposits Relabel, Row deposits products Relabel]
        check name rows ledger wanted = case mkTransferTable (map publicRow rows) of
            Left err -> fail (show err)
            Right table -> unless (fmap observe (transferEntriesWith Nearest table ledger)
                                == fmap observe (wanted :: Either (TransferError TestBase) (Alg Double TestBase))) $
                fail ("entries oracle: " ++ name)
    check "chain" chain (7 .@ Not :< cash) (Right (fromList
        [7 .@ Hat :< cash, 7 .@ Not :< deposits, 7 .@ Hat :< deposits, 7 .@ Not :< products]))
    check "cancelled" chain (4 .@ Hat :< cash .+ 4 .@ Not :< cash) (Right Zero)
    check "classify cancelled" [errorRow] (4 .@ Hat :< unknown .+ 4 .@ Not :< unknown)
        (Left (UnclassifiedAccount (Not :< unknown)))
    mapM_ (\h -> check ("empty singleton " ++ show h) [errorRow]
        (Internal.Single 0 (h :< unknown)) (Right Zero)) [Hat, Not, HatNot]
    check "nonfinite before negative" chain
        (Internal.Single (-1) (Hat :< cash) .+ Internal.Single (1/0) (Not :< cash))
        (Left (InvalidPosting (Not :< cash) NonFiniteValue))
    check "least invalid base despite hash collision" [Row (Cash, Wild) (Products, Wild) Relabel]
        (Internal.Single (1/0) (Not :< (Cash, ownerId 2)) .+ Internal.Single (-1) (Hat :< cash))
        (Left (InvalidPosting (Not :< cash) NegativeValue))
    check "wildcard before invalid" chain (Internal.Single (-1) (HatNot :< cash))
        (Left (WildcardPosting (Not :< cash)))
    check "miss ignores invalid" chain
        (Internal.Single (-1) (Not :< products) .+ 3 .@ Hat :< cash)
        (Right (fromList [3 .@ Not :< cash, 3 .@ Hat :< deposits,
                          3 .@ Not :< deposits, 3 .@ Hat :< products]))

-- | Register the differential properties and enforce their coverage thresholds.
runTests :: IO ()
runTests = do
    testExamples
    run "Double" (propLedger (Proxy :: Proxy Double))
    run "MoneyDecimal" (propLedger (Proxy :: Proxy MoneyDecimal))
    run "invalid terms and error priority" propErrors
    run "overlapping sources" propOverlap
    putStrLn "[PASS] transfer entries oracle"
  where
    run name p = do
        putStrLn ("[LAW] transfer entries oracle: " ++ name)
        result <- quickCheckResult p
        unless (isSuccess result) exitFailure
