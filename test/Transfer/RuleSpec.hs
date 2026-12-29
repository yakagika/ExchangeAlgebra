{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Laws, independent oracles and multi-period acceptance for transfer entries.
module Transfer.RuleSpec (runTests) where

import qualified ExchangeAlgebra.Accounting.Exchange as Exchange
import ExchangeAlgebra.Accounting.Account
import ExchangeAlgebra.Accounting.Exchange
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import           Control.Applicative ((<|>))
import           Control.Monad (unless)
import qualified Data.Binary as Binary
import qualified Data.HashMap.Strict as HashMap
import           Data.List (nub, permutations)
import qualified Data.Map.Strict as Map
import           Data.Maybe (isJust, isNothing)
import           Data.Proxy (Proxy(..))
import qualified ExchangeAlgebra.Accounting.Audit as Audit
import           System.Exit (exitFailure)
import           Test.QuickCheck hiding (label, sample)
import           ExchangeAlgebra.Algebra hiding (map, filter)
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Transfer ( TransferScale(..)
                                             , TransferRule(..)
                                             , TransferRules
                                             , TransferRuleError(..)
                                             , TransferApplyError(..)
                                             , mkTransferRules
                                             , rulesToList
                                             , transferEntries
                                             , collapseEntries
                                             , collapseNetEntries
                                             )
import ExchangeAlgebra.Accounting.Closing (ClosingSide(..), ClosingError(..), closingSide, closingEntries)
import qualified ExchangeAlgebra.Journal as Journal
import           ExchangeAlgebra.Journal ((.|), Note(..))
import           ExchangeAlgebra.Algebra.Value (MoneyDecimal)

-- | Concrete account and unit coordinates for compatibility properties.
type TestBase = HatBase (AccountTitles, CountUnit)

-- The library's two-axis account instance uses the opposite coordinate order.
-- This test-only instance also keeps the historical miss fixture unchanged.
instance ExBaseClass TestBase

-- | Integer posting quantities bounded away from zero for the independent oracle.
type TestQuantity = Integer

-- | Generated flat postings for the transfer laws.
newtype CompatibilityCase = CompatibilityCase [(TestQuantity, TestBase)]
    deriving (Show)

-- | Generate inputs for rules with uniform wildcard positions.
genCompatibilityCase :: Gen CompatibilityCase
genCompatibilityCase = do
    count <- chooseInt (1, 35)
    entries <- vectorOf count $ do
        quantity <- chooseInteger (1, 1000000)
        postingHat <- elements [Hat, Not]
        title <- elements [Cash, Products, Sales, Depreciation]
        unit <- elements [Yen, Amount, Dollar]
        pure (quantity, postingHat :< (title, unit))
    pure (CompatibilityCase entries)

-- | Rules used by the independent rewrite oracle.
caseRules :: [TransferRule v TestBase]
caseRules =
    [ TransferRule (HatNot :< (Cash, wildcard)) (HatNot :< (Deposits, wildcard)) Relabel
    , TransferRule (HatNot :< (Products, wildcard)) (HatNot :< (RawMaterials, wildcard)) Relabel
    , TransferRule (HatNot :< (Sales, wildcard)) (HatNot :< (RetainedEarnings, wildcard)) Relabel
    ]

-- | Construct ordinary non-negative postings through the public smart constructor.
caseAlgebra :: HatVal v => CompatibilityCase -> Alg v TestBase
caseAlgebra (CompatibilityCase entries) =
    Algebra.fromList [fromInteger quantity .@ postingBase | (quantity, postingBase) <- entries]

-- | Independently rewrite the generated concrete account coordinates.
expectedConversion :: forall v. HatVal v => CompatibilityCase -> Alg v TestBase
expectedConversion (CompatibilityCase entries) = Algebra.fromList
    [ convert (fromInteger quantity) posting | (quantity, posting) <- entries ]
  where
    convert :: v -> TestBase -> Alg v TestBase
    convert value (side :< (title, unit)) = case title of
        Cash -> value .@ side :< (Deposits, unit)
        Products -> value .@ side :< (RawMaterials, unit)
        Sales -> value .@ side :< (RetainedEarnings, unit)
        _ -> value .@ side :< (title, unit)

-- | Law observation: complete base including Hat/Not to value, after bar.
obs :: (HatVal v, HatBaseClass b) => Alg v b -> Map.Map b v
obs = rawObservation . bar

-- | Observe raw postings without discarding any cancellation entries.
rawObservation :: (HatVal v, HatBaseClass b) => Alg v b -> Map.Map b v
rawObservation = foldEntries (\result value postingBase -> Map.insertWith (+) postingBase value result) Map.empty

-- | Relative 1e-9 comparison, with missing bases interpreted as zero.
nearObservations :: (HatVal v, Ord b) => Map.Map b v -> Map.Map b v -> Bool
nearObservations left right = all close (Map.keys (Map.union left right))
  where
    close postingBase =
        let first = Map.findWithDefault zeroValue postingBase left
            second = Map.findWithDefault zeroValue postingBase right
            difference = max first second - min first second
        in difference <= 1e-9 * max first second

-- | L1 compares every resulting base, not only the overall norm.
propCompatibility :: forall v. HatVal v => Proxy v -> Property
propCompatibility _ = forAll genCompatibilityCase $ \sample ->
    let rules = caseRules :: [TransferRule v TestBase]
        ledger = caseAlgebra sample :: Alg v TestBase
    in case applyChecked (mkTransferRules rules) ledger of
        Left failure -> counterexample failure False
        Right entries -> counterexample (show (obs (ledger .+ entries))) $
            nearObservations (obs (ledger .+ entries)) (obs (expectedConversion sample))
  where
    -- Keep construction and application failures visible without a partial pattern.
    applyChecked constructed ledger = case constructed of
        Left failure -> Left (show failure)
        Right rules -> case transferEntries rules ledger of
            Left failure -> Left (show failure)
            Right entries -> Right entries

-- | A base whose three components declare their wildcards in different ways.
type TermBase = HatBase (AccountTitles, Wild Int, CountUnit)

-- | A stored element of the reference model.
data Point
    = First
    | Second
    | Third
    deriving (Bounded, Enum, Eq, Ord, Show)

-- | A side and three places. 'Nothing' is the wildcard.
data PlainBase = PlainBase Hat (Maybe Point) (Maybe Point) (Maybe Point)
    deriving (Eq, Ord, Show)

-- | A source pattern and its target.
type PlainRule = (PlainBase, PlainBase)

-- | Pairwise-disjoint rules, and postings in their order. No two bases share an amount.
data TermCase = TermCase [PlainRule] [(Integer, PlainBase)]
    deriving (Show)

-- | Write a base of the reference model with the element types of the library.
termBase :: PlainBase -> TermBase
termBase (PlainBase side first second third) = side :< (title first, number second, unit third)
  where
    title :: Maybe Point -> AccountTitles
    title place = case place of
        Nothing     -> wildcard
        Just First  -> Cash
        Just Second -> Products
        Just Third  -> Sales

    number :: Maybe Point -> Wild Int
    number = maybe Wild (Exactly . fromEnum)

    unit :: Maybe Point -> CountUnit
    unit place = case place of
        Nothing     -> wildcard
        Just First  -> Yen
        Just Second -> Dollar
        Just Third  -> Amount

-- | Compare two bases one component at a time.
everyPlace :: (Maybe Point -> Maybe Point -> Bool) -> PlainBase -> PlainBase -> Bool
everyPlace agree (PlainBase _ a b c) (PlainBase _ a' b' c') = agree a a' && agree b b' && agree c c'

-- | Definition 1: only a wildcard of the pattern matches any element.
selects :: PlainBase -> PlainBase -> Bool
selects pattern@(PlainBase side _ _ _) entry@(PlainBase stored _ _ _) =
    side `elem` [HatNot, stored] && everyPlace (\p e -> p `elem` [Nothing, e]) pattern entry

-- | Whether some base matches both patterns.
meets :: PlainBase -> PlainBase -> Bool
meets left@(PlainBase side _ _ _) right@(PlainBase side' _ _ _) =
    (side == side' || HatNot `elem` [side, side'])
    && everyPlace (\p q -> p == q || isNothing p || isNothing q) left right

-- | Definition 9 for one posting: its cancellation, and its copy on the target.
-- A wildcard of the target keeps the element of the source.
moveTerm :: [PlainRule] -> PlainBase -> [PlainBase]
moveTerm rules source@(PlainBase side a b c) =
    [ entry
    | (from, PlainBase toSide a' b' c') <- rules
    , selects from source
    , let target = PlainBase (sideAfter toSide) (a' <|> a) (b' <|> b) (c' <|> c)
    , target /= source
    , entry <- [PlainBase (opposite side) a b c, target]
    ]
  where
    sideAfter :: Hat -> Hat
    sideAfter HatNot = side
    sideAfter toSide = toSide

    opposite :: Hat -> Hat
    opposite Hat = Not
    opposite _   = Hat

-- | Generate rules that no base can match twice, and postings that repeat a few bases.
-- Each base draws its amounts from its own three values, in any order and with repetition.
genTermCase :: Gen TermCase
genTermCase = do
    candidates <- vectorOf 40 ((,) <$> genBase [Hat, Not, HatNot] <*> genBase [Hat, Not, HatNot])
    count      <- chooseInt (1, 40)
    stored     <- nub <$> vectorOf 8 (genBase [Hat, Not])
    postings   <- vectorOf count (posting (zip [1 ..] stored))
    pure (TermCase (foldr keepDisjoint [] candidates) postings)
  where
    posting :: [(Integer, PlainBase)] -> Gen (Integer, PlainBase)
    posting stored = do
        (number, source) <- elements stored
        offset           <- chooseInteger (0, 2)
        pure (3 * number + offset, source)

    genBase :: [Hat] -> Gen PlainBase
    genBase sides = PlainBase <$> elements sides <*> place <*> place <*> place

    place :: Gen (Maybe Point)
    place = frequency [(1, pure Nothing), (3, Just <$> elements [minBound .. maxBound])]

    keepDisjoint :: PlainRule -> [PlainRule] -> [PlainRule]
    keepDisjoint rule kept
        | any (meets (fst rule) . fst) kept = kept
        | otherwise                         = rule : kept

-- | Apply rules from a function that does not know the base type.
-- 'transferEntries' is inlined, so each caller compiles its own matching.
transferAnyBase :: (HatVal v, HatBaseClass b)
                => TransferRules v b
                -> Alg v b
                -> Either (TransferApplyError v b) (Alg v b)
transferAnyBase = transferEntries
{-# OPAQUE transferAnyBase #-}

-- | Require inputs on which a wrong match or a wrong target changes the terms.
coverMoves :: TermCase -> Property -> Property
coverMoves (TermCase rules postings) =
      cover 50 (length (filter (not . null . selected) rules) >= 2)
        "two rules apply"
    . cover 30 (or [skips from source | (from, _) <- rules, source <- stored])
        "a concrete pattern skips a stored wildcard"
    . cover 30 (or [keepsElement to source | rule@(_, to) <- rules, source <- selected rule])
        "a wildcard of the target keeps an element"
    . cover 30 (any (repeats . amounts) (filter (not . null . moveTerm rules) stored))
        "equal amounts move from one base"
    . cover 30 (any (descends . amounts) (filter (not . null . moveTerm rules) stored))
        "a smaller amount follows a larger one on a moved base"
    . cover 10 (or [collide source other | source <- stored, other <- stored, source < other])
        "different bases move to one base"
    . cover 5 (any (any (null . moveTerm rules) . selected) rules)
        "a rule leaves its source unchanged"
    . cover 50 (any (\source -> not (any ((`selects` source) . fst) rules)) stored)
        "no rule selects a posting"
  where
    stored :: [PlainBase]
    stored = nub (map snd postings)

    amounts :: PlainBase -> [Integer]
    amounts source = [amount | (amount, owner) <- postings, owner == source]

    repeats :: [Integer] -> Bool
    repeats values = nub values /= values

    descends :: [Integer] -> Bool
    descends values = or (zipWith (>) values (drop 1 values))

    collide :: PlainBase -> PlainBase -> Bool
    collide source other = any (`elem` moveTerm rules other) (moveTerm rules source)

    selected :: PlainRule -> [PlainBase]
    selected (from, _) = filter (selects from) stored

    skips :: PlainBase -> PlainBase -> Bool
    skips from source = meets from source && not (selects from source)

    keepsElement :: PlainBase -> PlainBase -> Bool
    keepsElement to source = not (everyPlace (\t e -> isJust t || isNothing e) to source)

-- | Compare the generated terms, without netting, with Definition 9 for each posting.
-- An amount identifies the source base of its term. Terms from one source base keep the
-- order of the postings. The definition does not order the terms of different source
-- bases on one target, but equal ledgers must give equal results, including that order.
propTermwise :: forall v. HatVal v => Proxy v -> Property
propTermwise _ = checkCoverage $ forAll genTermCase $ \sample@(TermCase rules postings) ->
    let library :: PlainRule -> TransferRule v TermBase
        library (from, to) = TransferRule (termBase from) (termBase to) Relabel

        term :: (Integer, PlainBase) -> Alg v TermBase
        term (amount, source) = fromInteger amount .@ termBase source

        ledgers :: [(String, Alg v TermBase)]
        ledgers =
            [ ("fromList", Algebra.fromList (map term postings))
            , ("(.+)"    , foldr ((.+) . term) Zero postings)
            , ("sigma"   , Algebra.sigma postings term)
            ]

        sources :: Map.Map v PlainBase
        sources = Map.fromList [(fromInteger amount, source) | (amount, source) <- postings]

        -- The amounts of each pair of a generated base and a source base, in their order.
        columns :: [(TermBase, v)] -> Map.Map (TermBase, Maybe PlainBase) [v]
        columns terms = Map.fromListWith (flip (++))
            [((entry, Map.lookup value sources), [value]) | (entry, value) <- terms]

        expected :: Map.Map (TermBase, Maybe PlainBase) [v]
        expected = columns
            [ (termBase entry, fromInteger amount)
            | (amount, source) <- postings
            , entry            <- moveTerm rules source
            ]

        observed :: Alg v TermBase -> Map.Map (TermBase, Maybe PlainBase) [v]
        observed = columns . reverse . foldEntries (\terms value entry -> (entry, value) : terms) []

        results :: TransferRules v TermBase
                -> [(String, Either (TransferApplyError v TermBase) (Alg v TermBase))]
        results table = concat
            [ [ (form ++ ", known base", transferEntries table ledger)
              , (form ++ ", any base"  , transferAnyBase table ledger)
              ]
            | (form, ledger) <- ledgers
            ]

        agrees :: Either (TransferApplyError v TermBase) (Alg v TermBase) -> Property
        agrees result = case result of
            Left failure  -> counterexample (show failure) False
            Right entries -> observed entries === expected
    in coverMoves sample $
        case mkTransferRules (map library rules) of
            Left failure -> counterexample (show failure) False
            Right table  -> conjoin
                [ conjoin [counterexample label (agrees result) | (label, result) <- results table]
                , counterexample "equal ledgers give different results" $
                    length (nub [entries | (_, Right entries) <- results table]) == 1
                ]

-- | L2 checks fixed account directions and retains non-closing coordinates.
propClosing :: forall v. HatVal v => Proxy v -> Property
propClosing _ = forAll genCompatibilityCase $ \sample ->
    let ledger = caseAlgebra sample :: Alg v TestBase
    in case closingEntries ledger of
        Left failure -> counterexample (show failure) False
        Right entries -> property $
            nearObservations (obs (ledger .+ entries))
                             (obs (Algebra.mapPosting expected ledger))
  where
    expected :: v -> TestBase -> (v, TestBase)
    expected value (side :< (title, unit)) = case title of
        Sales -> (value, side :< (RetainedEarnings, unit))
        Depreciation -> (value, revHat (side :< (RetainedEarnings, unit)))
        _ -> (value, side :< (title, unit))

-- | L3 compares debit and credit totals for side-preserving Relabel rules
-- and for closing entries. Decimal totals are exact in this generator.
propBalance :: forall v. HatVal v => Proxy v -> Property
propBalance _ = forAll genCompatibilityCase $ \sample ->
    let ledger = caseAlgebra sample :: Alg v TestBase
        rules = [TransferRule (HatNot :< (Cash, wildcard)) (HatNot :< (Deposits, wildcard)) Relabel]
    in case mkTransferRules rules of
        Left failure -> counterexample (show failure) False
        Right validated -> case transferEntries validated ledger of
            Left failure -> counterexample (show failure) False
            Right entries -> case closingEntries ledger of
                Left failure -> counterexample (show failure) False
                Right closing -> balanced entries .&&. balanced closing
  where
    balanced entries = norm (decL entries) == norm (decR entries)

-- | L4 pins permutation invariance of successful construction and fingerprints.
propCanonical :: Property
propCanonical =
    let rules = caseRules :: [TransferRule Double TestBase]
    in forAll (shuffle rules) $ \permuted ->
        case (mkTransferRules rules, mkTransferRules permuted) of
            (Right first, Right second) -> property (first == second && hash first == hash second)
            failures                    -> counterexample (show failures) False

-- | L5 observes all output values before bar for transfers and closing.
propNonnegative :: forall v. HatVal v => Proxy v -> Property
propNonnegative _ = forAll genCompatibilityCase $ \sample ->
    let ledger = caseAlgebra sample :: Alg v TestBase
    in case mkTransferRules (caseRules) of
        Left failure -> counterexample (show failure) False
        Right rules -> case transferEntries rules ledger of
            Left failure -> counterexample (show failure) False
            Right entries -> case closingEntries ledger of
                Left failure -> counterexample (show failure) False
                Right closing -> property (all (>= zeroValue) (vals entries ++ vals closing))

-- | Run a named assertion with the same IO failure convention as Spec.hs.
assertTest :: String -> Bool -> IO ()
assertTest label success = unless success $ do
    putStrLn ("[FAIL] transfer rules: " ++ label)
    exitFailure

-- | Require a successful checked result without introducing a partial helper.
requireRight :: Show failure => String -> Either failure result -> IO result
requireRight label result = case result of
    Right value -> pure value
    Left failure -> do
        putStrLn ("[FAIL] " ++ label ++ ": " ++ show failure)
        exitFailure

-- | Run 200 QuickCheck cases, reporting failures through the existing harness.
quickProperty :: Testable property => String -> property -> IO ()
quickProperty label proposition = do
    result <- quickCheckWithResult stdArgs { maxSuccess = 200, chatty = False } proposition
    unless (isSuccess result) $ do
        putStrLn ("[FAIL] " ++ label ++ ": " ++ output result)
        exitFailure
    putStrLn ("[PASS] " ++ label)

-- | Reject overlaps and duplicates deterministically.
testValidation :: IO ()
testValidation = do
    let first = TransferRule (HatNot :< (Cash, wildcard)) (Not :< (Deposits, Yen)) Relabel
            :: TransferRule Double TestBase
        second = TransferRule (Not :< (Cash, Yen)) (Not :< (Products, Yen)) Relabel
        third = TransferRule (Not :< (Cash, Amount)) (Not :< (Sales, Amount)) Relabel
        overlap expectedFirst expectedSecond result = case result of
            Left (OverlappingRules actualFirst actualSecond) ->
                actualFirst == expectedFirst && actualSecond == expectedSecond
            _ -> False
    assertTest "overlap input order" (overlap first second (mkTransferRules [first, second, third]))
    assertTest "duplicate rejected" (overlap first first (mkTransferRules [first, first]))
    let nestedFirst = TransferRule (Hat :< ((Cash, wildcard), Yen))
                              (Hat :< ((Deposits, Amount), Yen)) Relabel
            :: TransferRule Double (HatBase ((AccountTitles, CountUnit), CountUnit))
        nestedSecond = TransferRule (Hat :< ((wildcard, Amount), wildcard))
                               (Hat :< ((Products, Amount), Yen)) Relabel
    assertTest "nested partial wildcard overlap" $
        overlap nestedFirst nestedSecond (mkTransferRules [nestedFirst, nestedSecond])
    canonical <- requireRight "valid rules" (mkTransferRules ([second, third] :: [TransferRule Double TestBase]))
    assertTest "Binary round trip" (Binary.decode (Binary.encode canonical) == canonical)
    let invalidBytes = Binary.encode [first, first]
    -- Decoder validation is tested separately without trusting a hidden constructor.
    case Binary.decodeOrFail invalidBytes of
        Left _ -> pure ()
        Right (_, _, value) -> assertTest "Binary refuses overlapping rules"
            (const False (value :: TransferRules Double TestBase))
-- | Mixed wildcard positions match every posting under every rule permutation.
testMixedWildcardPermutations :: IO ()
testMixedWildcardPermutations = do
    let rules =
            [ TransferRule (Hat :< (wildcard, Yen)) (Hat :< (wildcard, Amount)) Relabel
            , TransferRule (Not :< (Cash, wildcard)) (Not :< (Deposits, wildcard)) Relabel
            , TransferRule (Hat :< (Products, Amount)) (Hat :< (Purchases, Amount)) Relabel
            ] :: [TransferRule Double TestBase]
        ledger = 9 .@ Hat :< (Sales, Yen)
              .+ 8 .@ Hat :< (Deposits, Yen)
              .+ 7 .@ Hat :< (Cash, Yen)
        expected = 9 .@ Hat :< (Sales, Amount)
                .+ 8 .@ Hat :< (Deposits, Amount)
                .+ 7 .@ Hat :< (Cash, Amount)
    mapM_ (checkPermutation ledger expected) (permutations rules)
  where
    checkPermutation ledger expected rules = do
        validated <- requireRight "mixed wildcard rules" (mkTransferRules rules)
        entries <- requireRight "mixed wildcard application" (transferEntries validated ledger)
        assertTest "new API transforms all three entries" (obs (ledger .+ entries) == obs expected)

-- | One-way matching, identical bases, zero input, and HatNot.
testApplication :: IO ()
testApplication = do
    let source = Not :< (Cash, Yen)
        target = Not :< (Deposits, Yen)
        literalWildcard = 10 .@ Not :< (Cash, wildcard) :: Alg Double TestBase
    emptyRules <- requireRight "empty rule set"
        (mkTransferRules [] :: Either (TransferRuleError Double TestBase) (TransferRules Double TestBase))
    emptyEntries <- requireRight "empty rules emit nothing" (transferEntries emptyRules literalWildcard)
    assertTest "empty rule set" (Algebra.isZero emptyEntries)
    concrete <- requireRight "concrete rule" (mkTransferRules [TransferRule source target Relabel])
    zeroEntries <- requireRight "zero input" (transferEntries concrete Zero)
    assertTest "zero input emits nothing" (Algebra.isZero zeroEntries)
    unmatched <- requireRight "ledger wildcard is literal" (transferEntries concrete literalWildcard)
    assertTest "one-way matching" (Algebra.isZero unmatched)
    noOp <- requireRight "identity rule" (mkTransferRules [TransferRule source source Relabel])
    identityEntries <- requireRight "identity application" (transferEntries noOp (10 .@ source :: Alg Double TestBase))
    assertTest "identity emits nothing" (Algebra.isZero identityEntries)
    wildcardRule <- requireRight "HatNot rule" $
        mkTransferRules
            [TransferRule (HatNot :< (Cash, wildcard)) (HatNot :< (Deposits, wildcard)) Relabel]
    invalidHat <- requireRight "HatNot posting is ignored" $
        transferEntries wildcardRule
            (10 `Internal.Single` HatNot :< (Cash, Yen) :: Alg Double TestBase)
    assertTest "HatNot posting" (Algebra.isZero invalidHat)
    let largeSource = 1e308 .@ source .+ 1e308 .@ source :: Alg Double TestBase
    largeEntries <- requireRight "Relabel preserves finite individual values"
        (transferEntries concrete largeSource)
    assertTest "transfer does not aggregate large postings" $
        length (vals largeEntries) == 4 && all (not . isErrorValue) (vals largeEntries)
    let cancellationInput = 10 .@ source .+ 10 .@ revHat source :: Alg Double TestBase
    rawEntries <- requireRight "no implicit bar" (transferEntries wildcardRule cancellationInput)
    assertTest "opposing generated postings remain raw" (length (vals rawEntries) == 4)
    -- The transfer reads the terms of a base in the order of 'toList', Hat terms first.
    -- Terms that meet on one target keep that order, not the order of the postings.
    oneTarget <- requireRight "both sides to one target" $
        mkTransferRules
            [TransferRule source target Relabel, TransferRule (revHat source) target Relabel]
    let written = [(1, source), (2, revHat source)] :: [(Double, TestBase)]
        meet :: String -> Alg Double TestBase -> IO ()
        meet form ledger = do
            entries <- requireRight form (transferEntries oneTarget ledger)
            assertTest ("terms meet in the order of toList, " ++ form) $
                [value | value :@ entry <- Algebra.toList entries, entry == target] == [2, 1]
    meet "fromList" (Algebra.fromList [value .@ entry | (value, entry) <- written])
    meet "sigma" (Algebra.sigma written (uncurry (.@)))
    sideChanging <- requireRight "cross-side transfer" $
        mkTransferRules [TransferRule source (Not :< (Sales, Yen)) Relabel]
    unbalanced <- requireRight "cross-side application" (transferEntries sideChanging (10 .@ source :: Alg Double TestBase))
    assertTest "L3 needs equal debit-credit sides" (norm (decL unbalanced) /= norm (decR unbalanced))

-- | Exact netting retains current earnings after large historical cancellation.
testClosing :: IO ()
testClosing = do
    let source = Not :< (Sales, Yen)
        ledger = 1e12 .@ source .+ 1e12 .@ revHat source .+ 1 .@ source
            :: Alg Double TestBase
        expected = 1 .@ revHat source .+ 1 .@ Not :< (RetainedEarnings, Yen)
    assertTest "bar retains historical-small residual fixture" (obs ledger == Map.singleton source 1)
    entries <- requireRight "historical-small balance closing" (closingEntries ledger)
    assertTest "closing preserves current one" (rawObservation entries == rawObservation expected)
    assertTest "closing-side public classification" $
        closingSide Sales == Just ClosingKeep && closingSide Purchases == Just ClosingFlip
        && closingSide Cash == Nothing && closingSide NetIncome == Nothing && closingSide NetLoss == Nothing
    let offset = 10 .@ source .+ 10 .@ revHat source :: Alg Double TestBase
    offsetEntries <- requireRight "exactly balanced closing" (closingEntries offset)
    assertTest "exactly balanced source emits nothing" (Algebra.isZero offsetEntries)
    let accounts = 10 .@ source .+ 4 .@ Not :< (InterestEarned, Yen) :: Alg Double TestBase
    accountEntries <- requireRight "separate account closing" (closingEntries accounts)
    let targets = Exchange.projByAccountTitle RetainedEarnings accountEntries
    assertTest "separate closing targets preserve account audit trail" (length (vals targets) == 2)

-- | Closing rejects an unrepresentable net and accepts cancellation beyond the side range.
-- Error order follows ascending normalized bases, not posting insertion order.
testClosingOverflow :: IO ()
testClosingOverflow = do
    let sales = Not :< (Sales, Yen)
        purchases = Not :< (Purchases, Yen)
        overflowing postingBase = 1e308 .@ postingBase .+ 1e308 .@ postingBase
            :: Alg Double TestBase
        isBalanceError expected result = case result of
            Left (ClosingTransferError (NonFiniteBalance actual)) -> actual == expected
            _ -> False
    assertTest "closing Not sum overflow" $
        isBalanceError sales (closingEntries (overflowing sales))
    assertTest "closing Hat sum overflow" $
        isBalanceError sales (closingEntries (overflowing (revHat sales)))
    cancelled <- requireRight "out-of-range sides cancel exactly" $
        closingEntries (overflowing sales .+ overflowing (revHat sales))
    assertTest "equal exact sides close to zero" (Algebra.isZero cancelled)
    let expectedFirst = min sales purchases
    assertTest "first overflowing base in ascending order" $
        isBalanceError expectedFirst (closingEntries (overflowing sales .+ overflowing purchases))
        && isBalanceError expectedFirst (closingEntries (overflowing purchases .+ overflowing sales))
    let journal = (1e308 .@ sales .| "first") .+ (1e308 .@ sales .| "second")
            :: Journal.Journal String Double TestBase
    assertTest "Journal closing overflow across notes" $
        isBalanceError sales (closingEntries (Journal.toAlg journal))
    let cash = Not :< (Cash, Yen)
    ignored <- requireRight "non-closing accounts are not summed" (closingEntries (overflowing cash))
    assertTest "non-closing overflow ignored" (Algebra.isZero ignored)
    let largeDistinct = 1e308 .@ sales .+ 1e308 .@ Not :< (InterestEarned, Yen)
            :: Alg Double TestBase
    retained <- requireRight "distinct closing sources remain separate" (closingEntries largeDistinct)
    assertTest "closing target postings are not aggregated" $
        length (vals retained) == 4 && all (not . isErrorValue) (vals retained)

-- | Observe exact Not-minus-Hat amounts before any rounded algebra readout.
exactNets :: HatVal v => Alg v TestBase -> Map.Map TestBase Rational
exactNets = Map.mapMaybe exactAccum . foldEntries collect Map.empty
  where
    collect :: HatVal v => Map.Map TestBase (Accum v) -> v -> TestBase
            -> Map.Map TestBase (Accum v)
    collect totals value source = Map.insertWith mergeAccum (toNot source) amount totals
      where
        amount = case hat source of
            Hat -> negateAccum (addAccum value emptyAccum)
            _   -> addAccum value emptyAccum

-- | C1-C3 and C5: exact closure, positive descending pairs, balance, and idempotence.
-- Fractions and widely separated magnitudes exercise binary splitting as well as decimals.
propExactClosing :: forall v. HatVal v => Proxy v -> Property
propExactClosing _ = forAll generated $ \ledger -> case closingEntries ledger of
    Left failure -> counterexample (show failure) False
    Right additions -> case closingEntries (ledger .+ additions) of
        Left failure -> counterexample (show failure) False
        Right repeated ->
            let remaining = Map.intersection
                    (exactNets (ledger .+ additions)) (exactNets ledger)
            in conjoin
            [ property $ all (== 0) $ Map.elems remaining
            , property $ all valid $ vals additions
            , property $ all (shape additions) $ Map.toList $ exactNets ledger
            , total (decL additions) === total (decR additions)
            , property (Algebra.isZero repeated)
            ]
  where
    generated :: Gen (Alg v TestBase)
    generated = do
        count <- chooseInt (0, 24)
        postings <- vectorOf count $ do
            value <- elements [0.1, 0.2, 0.3, 1, 2 ^ (53 :: Int)]
            side  <- elements [Hat, Not]
            title <- elements [Sales, Purchases, InterestEarned]
            unit  <- elements [Yen, Dollar]
            pure (value .@ side :< (title, unit))
        pure (Algebra.fromList postings)

    valid :: v -> Bool
    valid value = value > zeroValue && not (isErrorValue value)

    total :: Alg v TestBase -> Maybe Rational
    total = exactAccum . foldEntries (\acc value _ -> addAccum value acc) emptyAccum

    shape :: Alg v TestBase -> (TestBase, Rational) -> Bool
    shape additions (source, amount) =
        let reversals = foldEntries collect [] additions
            collect :: [v] -> v -> TestBase -> [v]
            collect values value coordinates
                | toNot coordinates == source = values ++ [value]
                | otherwise = values
            descending = and (zipWith (>=) reversals (drop 1 reversals))
            represented :: Maybe Rational
            represented = exactAccum
                        $ addAccum (fromRational (abs amount) :: v) emptyAccum
            representable = represented == Just (abs amount)
        in case compare amount 0 of
            EQ -> null reversals
            _  -> not (null reversals) && descending
                && (not representable || length reversals == 1)

-- | C6: invalid eligible scalars fail before netting, for both value types.
testClosingInvalid :: forall v. HatVal v => Proxy v -> IO ()
testClosingInvalid _ = do
    let source = Not :< (Sales, Yen)
        ledger = (-1) `Internal.Single` source :: Alg v TestBase
    assertTest "negative closing value" $ case closingEntries ledger of
        Left (ClosingTransferError (NonFiniteBalance actual)) -> actual == source
        _ -> False

-- | C6: overflowing sides may still have a representable exact difference.
testClosingRange :: IO ()
testClosingRange = do
    let source = Not :< (Sales, Yen)
        maximumFinite = encodeFloat (2 ^ (53 :: Int) - 1) 971 :: Double
        ledger = maximumFinite .@ source
              .+ maximumFinite .@ source
              .+ maximumFinite .@ revHat source
    additions <- requireRight "finite difference of overflowing sides" (closingEntries ledger)
    assertTest "large closing exact cancellation" $
        Map.findWithDefault 1 source (exactNets (ledger .+ additions)) == 0
    mapM_ (\value -> assertTest "nonfinite closing scalar" $
        case closingEntries (value `Internal.Single` source :: Alg Double TestBase) of
            Left (ClosingTransferError (NonFiniteBalance actual)) -> actual == source
            _ -> False) [0 / 0, 1 / 0, -1 / 0]

-- | C7: paying expenses 0.1 and 0.2 leaves no nominal residual after closing.
testClosingValidation :: forall v. HatVal v => Proxy v -> IO ()
testClosingValidation _ = do
    let expense :: v -> Alg v (HatBase AccountTitles)
        expense value = value .@ Not :< DeliveryExpenses .+ value .@ Hat :< Cash
        ledger = expense 0.1 .+ expense 0.2
    additions <- requireRight "fractional expense closing" (closingEntries ledger)
    assertTest "C7 no closing residuals" $
        Audit.closingResiduals (ledger .+ additions) == Audit.NoProblem

-- | Two goods share an owner and differ only in the axis collapsed below.
data ValuationGood = GoodA | GoodB | AnyValuationGood
    deriving (Eq, Ord, Show, Generic)

instance Hashable ValuationGood

instance Element ValuationGood where
    wildcard = AnyValuationGood

type ValuationBase = HatBase (AccountTitles, ValuationGood, Owner, CountUnit)

-- | Convert units, then net the value across goods.
testValuationCollapse :: IO ()
testValuationCollapse = do
    let source good = Not :< (Products, good, Alice, Amount)
        target good = Not :< (Products, good, Alice, Yen)
        ledger = 5 .@ source GoodA .+ 3 .@ source GoodB
            :: Alg MoneyDecimal ValuationBase
        patternBase = Not :< (Products, wildcard, Alice, Yen)
        dropGood (title, _, owner, unit) = (title, wildcard, owner, unit)
        expected = Not :< (Products, wildcard, Alice, Yen)
    let valueGood value (_ :< (_, good, _, _)) = case good of
            GoodA -> (2 * value, target GoodA)
            GoodB -> (10 * value, target GoodB)
            AnyValuationGood -> (value, source AnyValuationGood)
        valued = Algebra.mapPosting valueGood ledger
        collapsed = bar (valued .+ collapseNetEntries [patternBase] dropGood valued)
    assertTest "valuation of two goods becomes one 40 posting" $
        rawObservation collapsed == Map.singleton expected 40
        && length (vals collapsed) == 1

-- | Opposite sides cancel only after their good coordinates coincide.
testRetainedCollapse :: IO ()
testRetainedCollapse = do
    let source good side = side :< (RetainedEarnings, good, Alice, Yen)
        ledger = 10 .@ source GoodA Not .+ 4 .@ source GoodB Hat
            :: Alg MoneyDecimal ValuationBase
        patternBase = HatNot :< (RetainedEarnings, wildcard, Alice, Yen)
        dropGood (title, _, owner, unit) = (title, wildcard, owner, unit)
        expected = source AnyValuationGood Not
        collapsed = bar (ledger .+ collapseNetEntries [patternBase] dropGood ledger)
    assertTest "retained earnings net to one Not 6 posting" $
        rawObservation collapsed == Map.singleton expected 6
        && length (vals collapsed) == 1

-- | Exact values expose count, norm, non-negativity and net equivalence.
propCollapse :: Property
propCollapse = forAll genLedger $ \ledger ->
    let patterns = [HatNot :< (Cash, wildcard)]
        dropUnit (title, _) = (title, wildcard)
        selected = proj patterns ledger
        raw = collapseEntries patterns dropUnit ledger
        net = collapseNetEntries patterns dropUnit ledger
    in counterexample (show (rawObservation raw, rawObservation net)) $
        property (bar (ledger .+ raw) == bar (ledger .+ net)
            && norm raw == 2 * norm selected
            && all (>= 0) (vals raw ++ vals net)
            && length (vals raw) == 2 * length (vals selected))
  where
    genLedger = do
        count <- chooseInt (0, 30)
        postings <- vectorOf count $ do
            value <- chooseInteger (1, 100)
            side <- elements [Hat, Not]
            title <- elements [Cash, Products]
            unit <- elements [Yen, Amount, wildcard]
            pure (fromInteger value .@ side :< (title, unit))
        pure (Algebra.fromList postings :: Alg MoneyDecimal TestBase)

-- | Ledger wildcards remain literal in transfer matching and closing output.
testWildcardLedger :: IO ()
testWildcardLedger = do
    let source = Not :< (Sales, wildcard)
        ledger = 7 .@ source :: Alg MoneyDecimal TestBase
        target = Not :< (Deposits, wildcard)
    concrete <- requireRight "concrete source rule" $
        mkTransferRules [TransferRule (Not :< (Sales, Yen)) target Relabel]
    concreteEntries <- requireRight "concrete source application" $
        transferEntries concrete ledger
    assertTest "concrete source does not match ledger wildcard" $
        Algebra.isZero concreteEntries
    wildcardRule <- requireRight "wildcard source rule" $
        mkTransferRules [TransferRule source target Relabel]
    wildcardEntries <- requireRight "wildcard source application" $
        transferEntries wildcardRule ledger
    assertTest "wildcard source matches ledger wildcard" $
        rawObservation wildcardEntries == rawObservation
            (7 .@ revHat source .+ 7 .@ target)
    closed <- requireRight "wildcard ledger closing" (closingEntries ledger)
    assertTest "closing retains wildcard axis on earnings" $
        rawObservation closed == rawObservation
            (7 .@ revHat source .+ 7 .@ Not :< (RetainedEarnings, wildcard))

-- | A good axis owned only by this acceptance fixture.
data Good
    = Widget
    | AnyGood
    deriving (Eq, Ord, Show, Generic)

instance Hashable Good

instance Element Good where
    wildcard = AnyGood

-- | Two owners and a query wildcard, local to this fixture.
data Owner
    = Alice
    | Bob
    | AnyOwner
    deriving (Eq, Ord, Show, Generic)

instance Hashable Owner

instance Element Owner where
    wildcard = AnyOwner

-- | The model-kit account, good, owner and unit axes.
type ModelBase = HatBase (AccountTitles, Good, Owner, CountUnit)

instance ExBaseClass ModelBase

-- | Events keep the original sales and later settlement separately readable.
data EventTag
    = SalesPurchase
    | Settlement
    | BlankEvent
    deriving (Eq, Ord, Show, Generic)

instance Hashable EventTag

instance Note EventTag where
    plank = BlankEvent

-- | Accounting period number; the Note Int instance supplies its blank value.
type Term = Int

-- | Exact decimal ledger for two owners and two periods.
type ModelJournal = Journal.Journal (EventTag, Term) MoneyDecimal ModelBase

-- | Build balanced sale and purchase transactions for one owner and period.
periodEntries :: Term -> Owner -> MoneyDecimal -> MoneyDecimal -> ModelJournal
periodEntries term owner revenue cost =
    ( revenue .@ Not :< (Cash, Widget, owner, Yen)
      .+ revenue .@ Not :< (Sales, Widget, owner, Yen)
      .+ cost .@ Not :< (Purchases, Widget, owner, Yen)
      .+ cost .@ Hat :< (Cash, Widget, owner, Yen)
    ) .| (SalesPurchase, term)

-- | Two-period acceptance: retained axes, historical notes and no double closing.
testAcceptance :: IO ()
testAcceptance = do
    let first = periodEntries 1 Alice 100 30 .+ periodEntries 1 Bob 150 40
    firstClosing <- requireRight "period-one closing" (closingEntries (Journal.toAlg first))
    let afterFirst = first .+ (firstClosing .| (Settlement, 1))
        second = afterFirst .+ periodEntries 2 Alice 60 20 .+ periodEntries 2 Bob 90 30
    secondClosing <- requireRight "period-two closing" (closingEntries (Journal.toAlg second))
    let afterSecond = second .+ (secondClosing .| (Settlement, 2))
        earnings owner algebra = Map.findWithDefault 0
            (Not :< (RetainedEarnings, Widget, owner, Yen)) (obs algebra)
        salesAt term journal = fmap (Exchange.projByAccountTitle Sales)
            (HashMap.lookup (SalesPurchase, term) (Journal.toMap journal))
    assertTest "period-one owner earnings" (earnings Alice firstClosing == 70 && earnings Bob firstClosing == 110)
    assertTest "period-two only current earnings" (earnings Alice secondClosing == 40 && earnings Bob secondClosing == 60)
    assertTest "accumulated owner earnings" $
        earnings Alice (Journal.toAlg afterSecond) == 110 && earnings Bob (Journal.toAlg afterSecond) == 170
    assertTest "historical sales remain under their original notes" $
        fmap rawObservation (salesAt 1 afterSecond) == fmap rawObservation (salesAt 1 first)
        && fmap rawObservation (salesAt 2 afterSecond) == fmap rawObservation (salesAt 2 second)
    assertTest "settlement note contains its entries" $
        fmap rawObservation (HashMap.lookup (Settlement, 2) (Journal.toMap afterSecond))
            == Just (rawObservation secondClosing)
    repeatedClosing <- requireRight "repeat closing" (closingEntries (Journal.toAlg afterSecond))
    assertTest "closing twice emits no further entries" (Algebra.isZero repeatedClosing)
    assertTest "acceptance ledger stays balanced" (norm (decL afterSecond) == norm (decR afterSecond))

-- | Register all properties and fixed examples in ExchangeAlgebra-test.
runTests :: IO ()
runTests = do
    quickProperty "L1 Double" (propCompatibility (Proxy :: Proxy Double))
    quickProperty "L1 MoneyDecimal" (propCompatibility (Proxy :: Proxy MoneyDecimal))
    quickProperty "Definition 9 for each posting, Double" (propTermwise (Proxy :: Proxy Double))
    quickProperty "Definition 9 for each posting, MoneyDecimal"
        (propTermwise (Proxy :: Proxy MoneyDecimal))
    quickProperty "L2 Double" (propClosing (Proxy :: Proxy Double))
    quickProperty "L2 MoneyDecimal" (propClosing (Proxy :: Proxy MoneyDecimal))
    quickProperty "L3 Double" (propBalance (Proxy :: Proxy Double))
    quickProperty "L3 MoneyDecimal" (propBalance (Proxy :: Proxy MoneyDecimal))
    quickProperty "L4 canonical rules" propCanonical
    quickProperty "L5 Double" (propNonnegative (Proxy :: Proxy Double))
    quickProperty "L5 MoneyDecimal" (propNonnegative (Proxy :: Proxy MoneyDecimal))
    quickProperty "L6 collapse" propCollapse
    testValidation
    testMixedWildcardPermutations
    testApplication
    testClosing
    testClosingOverflow
    quickProperty "C1-C3 C5 Double" (propExactClosing (Proxy :: Proxy Double))
    quickProperty "C1-C3 C5 MoneyDecimal" (propExactClosing (Proxy :: Proxy MoneyDecimal))
    testClosingInvalid (Proxy :: Proxy Double)
    testClosingInvalid (Proxy :: Proxy MoneyDecimal)
    testClosingRange
    testClosingValidation (Proxy :: Proxy Double)
    testClosingValidation (Proxy :: Proxy MoneyDecimal)
    testValuationCollapse
    testRetainedCollapse
    testWildcardLedger
    testAcceptance
    putStrLn "[PASS] transfer rule regressions and two-period acceptance"
