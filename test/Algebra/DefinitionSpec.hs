{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# OPTIONS_GHC -Wall #-}

-- | Compare public algebra, journal, transfer, and closing operations with
-- exact arithmetic on ordered lists of terms. Fixed cases and generated
-- batches cover the representation boundaries. 'runTests' reads each result
-- by note, base, and side, comparing Double amounts by their binary64 bits.
module Algebra.DefinitionSpec (runTests) where

import Control.Monad (forM, unless)
import qualified Data.HashMap.Strict as HashMap
import Data.List (find, inits, tails)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import Data.Maybe (isNothing)
import Data.Ratio ((%), denominator)
import qualified Data.Set as Set
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import System.Exit (exitFailure)
import Test.QuickCheck (Args(..)
                       , Gen
                       , Property
                       , chooseInt
                       , conjoin
                       , counterexample
                       , elements
                       , isSuccess
                       , once
                       , output
                       , property
                       , quickCheckWithResult
                       , stdArgs
                       , vectorOf
                       )
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Accounting.Closing as Closing
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(TitleOf), Exchange(..))
import qualified ExchangeAlgebra.Accounting.Transfer as Transfer
import ExchangeAlgebra.Algebra
    ( Alg((:@))
    , BaseClass
    , CountUnit(..)
    , Hat(..)
    , HatBase((:<))
    , Hashable(..)
    , HatVal
    , Redundant(..)
    , Wild(..)
    , (.@)
    , wildcard
    )
import qualified ExchangeAlgebra.Algebra as Alg
import qualified ExchangeAlgebra.Algebra.Internal as Internal
import ExchangeAlgebra.Algebra.Transfer (TransferApplyError(..))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal, MoneyDouble(..))
#ifdef EA_CHECK_COLUMNS
import ExchangeAlgebra.Journal.Core.Representation (columnarJournalCounts)
#endif
import qualified ExchangeAlgebra.Journal.Core as Journal
import ExchangeAlgebra.Journal.Core ((.|))

-- | Distinct owners have the same hash, including within one account.
newtype Owner = Owner Int
    deriving (Eq, Ord, Show)

instance Hashable Owner where
    hashWithSalt salt _ = salt

instance ExBaseClass (HatBase (Wild Owner, AccountTitles))

-- | An account and one other element, in the order used by the public constructors.
type Base k = (k, AccountTitles)
-- | A complete base with its Hat or Not side.
type Basis k = HatBase (Base k)
-- | One input term with its note, complete base, side, and value.
type Term k v = (Int, Base k, Hat, v)
-- | Values grouped by note, base, and side in addition order.
type Ledger k v = Map.Map (Int, Base k, Hat) [v]

-- | The reference description of how much a transfer row moves.
data Share
    = Whole
    | Fraction Integer Integer
    deriving (Eq, Show)

-- | The source pattern, destination pattern, and share of a transfer.
data Row k = Row (Base k) (Base k) Share

-- | The common input to the reference model and the public operations.
data Fixture k v = Fixture
    { terms :: [Term k v]
    , coefficient :: v
    , rows :: [Row k]
    }

-- | Exact rounding and comparisons for one public value type.
data Values v bits = Values
    { rounded :: Rational -> Rational
    , expectedObservation :: Rational -> bits
    , observe :: v -> bits
    , splitValue :: Rational -> [Rational]
    , finite :: Rational -> Bool
    , finiteInput :: v -> Bool
    , smallest :: Maybe v
    }

-- | Observe binary64 values by bits and round each exact result once.
doubleValues :: Values Double Word64
doubleValues = Values
    (toRational . (fromRational :: Rational -> Double))
    (castDoubleToWord64 . fromRational)
    castDoubleToWord64
    splitDouble
    finiteDouble
    (\v -> not (isNaN v || isInfinite v))
    (Just (encodeFloat 1 (-1074)))

-- | Compare decimal values as exact rationals.
decimalValues :: Values MoneyDecimal Rational
decimalValues = Values id id toRational (: []) (const True) (const True) Nothing

-- | Whether the nearest binary64 observation is finite.
finiteDouble :: Rational -> Bool
finiteDouble = not . isInfinite . (fromRational :: Rational -> Double)

-- | Split a finite positive residual into its largest representable pieces.
-- Nearest can overshoot the remainder by one representable value.
splitDouble :: Rational -> [Rational]
splitDouble remainder
    | remainder == 0 = []
    | otherwise = piece : splitDouble (remainder - piece)
  where
    nearest = fromRational remainder :: Double
    piece
        | toRational nearest <= remainder = toRational nearest
        | otherwise = toRational (castWord64ToDouble (castDoubleToWord64 nearest - 1))

-- | Build a reference ledger from its nonzero terms in input order.
ledger :: (Ord k, Eq v, Num v) => [Term k v] -> Ledger k v
ledger = indexTerms . filter (\(_, _, _, value) -> value /= 0)

-- | Group observations without discarding entries, including explicit zeros.
indexTerms :: Ord k => [Term k v] -> Ledger k v
indexTerms = foldr add Map.empty
  where
    add (note, key, side, value) = Map.insertWith (++) (note, key, side) [value]

-- | Convert the input values themselves to exact rationals.
exact :: (Ord k, Real v) => [Term k v] -> Ledger k Rational
exact = ledger . map (\(note, key, side, value) -> (note, key, side, toRational value))

-- | Give the terms one note for algebra operations and journal-wide reductions.
withoutNotes :: [Term k v] -> [Term k v]
withoutNotes = map (\(_, key, side, value) -> (Journal.plank, key, side, value))

-- | Exchange the two stored directions.
reverseSide :: Hat -> Hat
reverseSide Hat = Not
reverseSide Not = Hat
reverseSide HatNot = HatNot

-- | Read the fixture accounts from the independent home-side table.
-- Invariant: fixture generation uses only the listed account titles.
homeDebit :: AccountTitles -> Bool
homeDebit title
    | title `elem` [Cash, SalesCost, WageExpenditure, Purchases, SalesRebates] = True
    | title `elem` [LongTermLoansPayable, CapitalStock, RetainedEarnings, Sales, InterestEarned,
                   PurchaseRebates, AccumulatedDepreciation, AllowanceForDoubtfulAccounts] = False
    | otherwise = error ("DefinitionSpec fixture account has no home side: " ++ show title)

-- | Derive the debit side of a term from its account and direction.
debit :: AccountTitles -> Hat -> Bool
debit title side = homeDebit title /= (side == Hat)

-- | Which fixture accounts close to retained earnings.
isClosing :: AccountTitles -> Bool
isClosing title = title `elem`
    [Sales, InterestEarned, SalesRebates, SalesCost, WageExpenditure, Purchases, PurchaseRebates]

-- | Exchange the Hat and Not sequences while preserving their order.
hatLedger :: Ord k => Ledger k v -> Ledger k v
hatLedger = Map.mapKeys (\(note, key, side) -> (note, key, reverseSide side))

-- | Scale individual terms and remove terms whose rounded amount is zero.
scaleLedger :: Real v => Values v bits -> Rational -> Ledger k Rational -> Ledger k Rational
scaleLedger values factor = Map.mapMaybe scale
  where
    scale amounts = case filter (/= 0) (map (rounded values . (factor *)) amounts) of
        [] -> Nothing
        kept -> Just kept

-- | Keep complete sequences whose account and side satisfy the predicate.
select :: (AccountTitles -> Hat -> Bool) -> Ledger k v -> Ledger k v
select predicate = Map.filterWithKey (\(_, (_, title), side) _ -> predicate title side)

-- | Compute the exact Not-minus-Hat amount at each note and base.
balances :: Ord k => Ledger k Rational -> Map.Map (Int, Base k) Rational
balances entries = Map.fromListWith (+)
    [ ((note, key), if side == Hat then negate amount else amount)
    | ((note, key, side), amounts) <- Map.toList entries
    , let amount = sum amounts
    ]

-- | Keep the winning side and round its exact residual once.
barLedger :: (Ord k, Real v) => Values v bits -> Ledger k Rational -> Ledger k Rational
barLedger values entries = ledger
    [ (note, key, if net < 0 then Hat else Not, rounded values (abs net))
    | ((note, key), net) <- Map.toList (balances entries)
    ]

-- | Add every value across both sides and all notes.
gross :: Ledger k Rational -> Rational
gross = sum . map sum . Map.elems

-- | Cancel the source residual and preserve its debit or credit side at the destination.
moves :: Base k -> Base k -> Rational -> [v] -> [Term k v]
moves _ _ 0 _ = []
moves source@(_, fromTitle) target@(_, toTitle) net amounts = concat
    [ [(Journal.plank, source, reverseSide side, value),
       (Journal.plank, target, targetSide, value)]
    | value <- amounts
    ]
  where
    side = if net > 0 then Not else Hat
    targetSide
        | homeDebit fromTitle == homeDebit toTitle = side
        | otherwise = reverseSide side

-- | Match the source wildcard in the pattern position only.
matches :: Eq k => k -> Base k -> Base k -> Bool
matches missing (source, fromTitle) (key, title) =
    fromTitle == title && (source == missing || source == key)

-- | Copy the source element when the destination has a wildcard.
destination :: Eq k => k -> Base k -> Base k -> Base k
destination missing (target, toTitle) (key, _) =
    (if target == missing then key else target, toTitle)

-- | Read the current balances once per row and append the emitted terms in base order.
transferLedger :: (Ord k, Real v)
               => Values v bits -> k -> [Row k] -> Ledger k Rational -> Ledger k Rational
transferLedger values missing table input = snd (List.foldl' step (input, Map.empty) table)
  where
    step (current, outputEntries) (Row source target share) =
        (Map.unionWith (++) current entries, Map.unionWith (++) outputEntries entries)
      where
        entries = ledger
            [ term
            | ((_, key), net) <- Map.toAscList (balances current)
            , matches missing source key
            , term <- moves key (destination missing target key) net (amounts net)
            ]
        amounts 0 = []
        amounts net = case share of
            Whole -> splitValue values (abs net)
            Fraction n d -> [rounded values (abs net * (n % d))]

-- | Close eligible balances in base order while keeping their other elements.
closingLedger :: Ord k => Values v bits -> Ledger k Rational -> Ledger k Rational
closingLedger values input = ledger
    [ term
    | ((_, key@(element, title)), net) <- Map.toAscList (balances input)
    , isClosing title
    , net /= 0
    , term <- moves key (element, RetainedEarnings) net (splitValue values (abs net))
    ]

-- | Pass the reference endpoints and share through the public transfer builder.
publicRow :: BaseClass k => Row k -> Transfer.TransferRow (Basis k)
publicRow (Row source target share) = source Transfer..-> target Transfer.|% publicShare
  where
    publicShare = case share of
        Whole -> Transfer.Relabel
        Fraction n d -> Transfer.Portion n d

-- | Read public terms one at a time. The note is supplied by the caller.
-- Invariant: 'Alg.toList' returns only single terms.
readAlg :: (BaseClass k, HatVal v) => Int -> Alg v (Basis k) -> [Term k v]
readAlg note = map readTerm . Alg.toList
  where
    readTerm (value :@ side :< key) = (note, key, side, value)
    readTerm _ = error "toList returned a value other than a single term"

-- | Read each note independently from the public map.
readJournal :: (BaseClass k, HatVal v) => Journal.Journal Int v (Basis k) -> [Term k v]
readJournal = concatMap (uncurry readAlg) . HashMap.toList . Journal.toMap

-- | Locate the first differing sequence, ignoring the order of distinct keys.
ledgerDifference :: (Ord k, Eq bits)
                 => Values v bits -> Ledger k Rational -> [Term k v]
                 -> Maybe ((Int, Base k, Hat), Maybe [bits], Maybe [bits])
ledgerDifference values expected actual =
    find (\(_, wanted, found) -> wanted /= found)
        [(key, Map.lookup key wantedBits, Map.lookup key foundBits) | key <- Set.toAscList keys]
  where
    wantedBits = Map.map (map (expectedObservation values)) expected
    foundBits = Map.map (map (observe values)) (indexTerms actual)
    keys = Map.keysSet wantedBits `Set.union` Map.keysSet foundBits

-- | Report the lengths and initial terms at a differing key.
compareLedger :: (Ord k, Show k, Eq bits, Show bits)
              => Values v bits -> Ledger k Rational -> [Term k v] -> Property
compareLedger values expected actual = case ledgerDifference values expected actual of
    Nothing -> property True
    Just (key, wanted, found) -> counterexample
        (show key ++ " expected " ++ display wanted ++ ", observed " ++ display found)
        (property False)
  where
    display = maybe "no terms" (\xs -> show (length xs) ++ " terms " ++ show (take 8 xs))

-- | The five public ways of assembling one input sequence.
data Build
    = LeftAssociated
    | RightAssociated
    | Balanced
    | FromList
    | Sigma
    deriving (Bounded, Enum, Show)

-- | Apply the specified parenthesization or public list builder.
build :: Monoid a => Build -> (a -> a -> a) -> ([a] -> a) -> ([a] -> (a -> a) -> a)
      -> [a] -> a
build LeftAssociated append _ _ = List.foldl' append mempty
build RightAssociated append _ _ = foldr append mempty
build Balanced append _ _ = balanced
  where
    balanced [] = mempty
    balanced [one] = one
    balanced xs = let (left, right) = splitAt (length xs `div` 2) xs
                  in append (balanced left) (balanced right)
build FromList _ fromList _ = fromList
build Sigma _ _ sigma = \xs -> sigma xs id

-- | Build an algebra input independently of the reference ledger.
makeAlg :: (BaseClass k, HatVal v) => Build -> [Term k v] -> Alg v (Basis k)
makeAlg method = build method (.+) Alg.fromList Alg.sigma . map term
  where
    term (_, key, side, value) = value .@ side :< key

-- | Attach notes to input terms before assembling a journal.
makeJournal :: (BaseClass k, HatVal v)
            => Build -> [Term k v] -> Journal.Journal Int v (Basis k)
makeJournal method = build method (.+) Journal.fromList Journal.sigma . map term
  where
    term (note, key, side, value) = (value .@ side :< key) .| note

-- | Properties with names that appear in test results.
type Checks = [(String, Property)]

-- | Compare every assembly method with the same reference calculation.
checkFixture :: (BaseClass k, HatVal v, Real v, Eq bits, Show bits,
                 ExBaseClass (Basis k), Show (TitleOf (Basis k)))
             => Values v bits -> k -> Fixture k v -> Checks
checkFixture values missing fixture =
    ("finite arithmetic", property admissible) :
    [law | admissible, method <- [minBound .. maxBound], law <- checkBuild method]
  where
    admissible = finiteFixture values fixture
    input = terms fixture
    flat = withoutNotes input
    aExpected = exact flat
    jExpected = exact input
    factor = coefficient fixture
    scaled = scaleLedger values (toRational factor)
    note = Journal.plank
    table = Transfer.mkTransferTable (map publicRow (rows fixture))
    transferred = transferLedger values missing (rows fixture) aExpected
    closed = closingLedger values aExpected

    checkBuild method =
        [ check ("Alg construction " ++ show method) aExpected (readA a)
        , check "Alg Hat" (hatLedger aExpected) (readA ((.^) a))
        , check "Alg scale" (scaled aExpected) (readA (factor .* a))
        , check "Alg addition" aExpected (readA (addAlg left right))
        , check "Alg bar" (barLedger values aExpected) (readA (bar a))
        , check "Alg Hat then scale" (scaled (hatLedger aExpected)) (readA (factor .* (.^) a))
        , check ("Journal construction " ++ show method) jExpected (readJournal j)
        , check "Journal Hat" (hatLedger jExpected) (readJournal ((.^) j))
        , check "Journal scale" (scaled jExpected) (readJournal (factor .* j))
        , check "Journal addition" jExpected (readJournal (addJournal left right))
        , check "Journal bar" (barLedger values aExpected) (readJournal (bar j))
        , check "Journal Hat then scale" (scaled (hatLedger jExpected))
            (readJournal (factor .* (.^) j))
        , ("Alg norm", context (normCheck aExpected (norm a)))
        , ("Journal norm", context (normCheck jExpected (norm j)))
        , ("transferEntries", context (compareResult transferred (tableResult a)))
        , ("closingEntries", context (compareResult closed (closingResult a)))
        , ("closing balances and equal debits and credits", context (closingLaw a))
        ] ++ concatMap checkSide
            [ ("decL", debit, decL a, decL j)
            , ("decR", \title side -> not (debit title side), decR a, decR j)
            , ("decP", \_ side -> side == Hat, decP a, decP j)
            , ("decM", \_ side -> side == Not, decM a, decM j)
            ]
      where
        a = makeAlg method flat
        j = makeJournal method input
        (left, right) = splitAt (length input `div` 2) input
        addAlg l r = makeAlg method (withoutNotes l) .+ makeAlg method (withoutNotes r)
        addJournal l r = makeJournal method l .+ makeJournal method r
        context = counterexample (show (method, length input, length (rows fixture), factor))
        check name want actual = (name, context (compareLedger values want actual))
        checkSide (name, predicate, actualA, actualJ) =
            [ check ("Alg " ++ name) (select predicate aExpected) (readA actualA)
            , check ("Journal " ++ name) (select predicate jExpected) (readJournal actualJ)
            ]

    readA = readAlg note
    normCheck expected actual = counterexample
        ("expected " ++ show wanted ++ ", observed " ++ show found) (wanted == found)
      where
        wanted = expectedObservation values (gross expected)
        found = observe values actual

    compareResult want result = case result of
        Right resultLedger -> compareLedger values want (readA resultLedger)
        Left problem -> counterexample problem (property False)
    tableResult a = case table of
        Left problem -> Left (show problem)
        Right valid -> either (Left . show) Right (Transfer.transferEntries valid a)
    closingResult = either (Left . show) Right . Closing.closingEntries
    closingLaw a = case Closing.closingEntries a of
        Left problem -> counterexample (show problem) (property False)
        Right entries -> conjoin
            [ counterexample "a closing balance remains" (all (== 0) (Map.elems remaining))
            , counterexample "the exact debit and credit sums differ"
                (gross (select debit additional) == gross (select credit additional))
            ]
          where
            additional = exact (readA entries)
            remaining = Map.filterWithKey (\(_, (_, title)) _ -> isClosing title)
                (balances (exact (readA (a .+ entries))))
            credit title side = not (debit title side)

-- | Check both note layouts and the amounts fed into a subsequent
-- operation after scaling and the individual products before zero removal.
finiteFixture :: (Ord k, Real v) => Values v bits -> Fixture k v -> Bool
finiteFixture values fixture =
    all (finiteInput values) (coefficient fixture : [v | (_, _, _, v) <- input])
        && all finiteAmounts [exact input, exact (withoutNotes input)]
  where
    input = terms fixture
    factor = toRational (coefficient fixture)
    finiteAmounts entries = all (finite values) products &&
        all (finite values) (observations entries ++
            observations (scaleLedger values factor entries))
      where
        products = map (factor *) (concat (Map.elems entries))
    observations entries = gross entries : Map.elems (balances entries) ++
        Map.elems (Map.fromListWith (+)
            [((note, key), sum amounts) | ((note, key, _), amounts) <- Map.toList entries])

-- | Each fixed and generated batch includes the sizes around the representation
-- boundaries; generation varies values, posting sides and the filler keys.
sizes :: [(Int, Int)]
sizes = [(0, 0), (1, 1), (2, 2), (7, 2), (8, 2), (9, 2), (64, 2), (65, 2),
         (128, 127), (129, 128), (130, 129), (321, 320)]

-- | Provide the transfer cases, including a forward chain and both wildcard positions.
fixtureRows :: k -> k -> k -> [Row k]
fixtureRows missing first second =
    [ Row (first, Cash) (first, LongTermLoansPayable) (Fraction 1 3)
    , Row (missing, LongTermLoansPayable) (missing, CapitalStock) Whole
    , Row (missing, InterestEarned) (missing, Sales) (Fraction 1 2)
    , Row (first, WageExpenditure) (second, RetainedEarnings) (Fraction 1 1)
    , Row (missing, SalesCost) (first, Sales) Whole
    ]

-- | Provide accounts, exact cancellations, split balances, and order-sensitive amounts.
fixtureTerms :: Fractional v => k -> k -> k -> [(Base k, Hat, v)]
fixtureTerms missing first second =
    [ ((first, Cash), Not, 6)
    , ((first, LongTermLoansPayable), Not, 7)
    , ((missing, Cash), Not, 9)
    , ((first, Cash), Hat, 3)
    , ((first, SalesCost), Not, 1e16)
    , ((first, SalesCost), Not, 1)
    , ((second, SalesCost), Hat, 4)
    , ((missing, SalesCost), Not, 5)
    , ((first, WageExpenditure), Hat, 4)
    , ((first, InterestEarned), Not, 3)
    , ((missing, InterestEarned), Hat, 5)
    , ((first, Sales), Not, 0.1)
    , ((first, Sales), Not, 0.2)
    , ((first, Sales), Not, 1e-9)
    , ((second, Sales), Not, 1e16)
    , ((second, Sales), Not, 1)
    , ((second, Sales), Not, 1)
    , ((first, Purchases), Not, 2)
    , ((first, Purchases), Hat, 2)
    , ((first, PurchaseRebates), Not, 5)
    , ((first, SalesRebates), Not, 6)
    , ((missing, AccumulatedDepreciation), Not, 7)
    , ((first, AllowanceForDoubtfulAccounts), Hat, 8)
    , ((second, RetainedEarnings), Not, 12)
    ]

-- | Assign note counts before adding the explicit zero input.
makeFixture :: (Eq v, Fractional v) => k -> k -> k -> (Int, Int) -> v
            -> [(Base k, Hat, v)] -> Fixture k v
makeFixture missing first second (count, noteCount) factor filler =
    Fixture input factor (fixtureRows missing first second)
  where
    nonzero = take (if hasZero then count - 1 else count)
        (fixtureTerms missing first second ++ filler)
    hasZero = count == 65 || count > 100
    input = zipWith withNote (take (length nonzero) (cycle [1 .. noteCount])) nonzero
        ++ [(1, (first, Cash), Not, 0) | hasZero]
    withNote note (key, side, value) = (note, key, side, value)

-- | Provide deterministic examples at the algebra and journal boundaries.
fixedFixtures :: (Eq v, Fractional v) => k -> k -> k -> [Fixture k v]
fixedFixtures missing first second =
    [ makeFixture missing first second size factor filler
    | (size, factor) <- zip sizes (cycle [1, 0, 1 / 10, 3])
    ]
  where
    filler = cycle [((first, CapitalStock), Not, 1), ((second, CapitalStock), Hat, 2),
                    ((missing, CapitalStock), Not, 3)]

-- | Vary ledger values and filler terms while retaining the boundary shapes.
generatedFixtures :: (Eq v, Fractional v) => k -> k -> k -> Gen [Fixture k v]
generatedFixtures missing first second = forM sizes $ \size@(count, _) -> do
    cashMultiplier <- chooseInt (1, 8)
    filler <- vectorOf count $ do
        key <- elements [first, second, missing]
        -- Keep the fully cancelled Purchases base separate from random terms.
        title <- elements [Sales, PurchaseRebates, SalesRebates, CapitalStock]
        side <- elements [Hat, Not]
        amount <- chooseInt (1, 40)
        pure ((key, title), side, fromIntegral amount / 10)
    let fixture = makeFixture missing first second size (factor count) filler
        varyCash (note, key@(_, Cash), side, value) =
            (note, key, side, value * fromIntegral cashMultiplier)
        varyCash term = term
    pure fixture { terms = map varyCash (terms fixture) }
  where
    factor 2 = 0
    factor 7 = 1 / 10
    factor 8 = 3
    factor _ = 1

-- | Observe zero after rounding a positive product and a positive fractional transfer.
tinyFixtures :: Fractional v => Values v bits -> k -> k -> Int -> [Fixture k v]
tinyFixtures values first second note = case smallest values of
    Nothing -> []
    Just tiny -> [Fixture
        [(note, (first, Cash), Not, tiny), (note, (second, SalesCost), Not, 1 / 10)]
        tiny [Row (first, Cash) (second, Sales) (Fraction 1 3)]]

-- | Assert that the intended input features occur in each batch.
coverage :: (BaseClass k, Real v, Fractional v, Show v)
         => Values v bits -> Bool -> k -> [Fixture k v] -> Checks
coverage values collisions missing fixtures = map (\(name, present) -> (name, property present))
    ( [ ("term count " ++ show count, any (termCount (== count)) fixtures)
      | count <- [0, 1, 2, 7, 8, 9, 64]
      ] ++
      [ ("nonzero term count " ++ show count, any (nonzeroCount (== count)) fixtures)
      | count <- [0, 1, 2, 7, 8, 9, 64]
      ] ++
      [ ("note count " ++ show count, any (notes (== count)) fixtures)
      | count <- [1, 2, 127, 128, 129]
      ] ++
      [ ("at least 300 terms", any (termCount (>= 300)) fixtures)
      , ("at least 300 nonzero terms", any (nonzeroCount (>= 300)) fixtures)
      , ("at least 300 notes", any (notes (>= 300)) fixtures)
      , ("duplicate terms", any (any ((> 1) . length) . Map.elems . flat) fixtures)
      , ("Hat and Not on a base", any (bothSides . flat) fixtures)
      , ("fully cancelled base", any (elem 0 . Map.elems . balances . flat) fixtures)
      , ("wildcard in ledger", any (any (\(_, (k, _), _, v) -> k == missing && v /= 0)
                                     . terms) fixtures)
      , ("zero input term", any (any (\(_, _, _, v) -> v == 0) . terms) fixtures)
      , ("element hashes", any (hasHashPair . flat) fixtures)
      , ("concrete transfer endpoints", any (hasMove concrete) fixtures)
      , ("wildcard transfer source selects a stored wildcard", any (hasMove fromWildcard) fixtures)
      , ("wildcard transfer destination preserves an element", any (hasMove toWildcard) fixtures)
      , ("later transfer consumes an earlier destination", any hasChain fixtures)
      , ("transfer of accounts with the same home side", any (hasMove (sides (==))) fixtures)
      , ("transfer of accounts with different home sides", any (hasMove (sides (/=))) fixtures)
      , ("Relabel", any (hasMove (hasShare Whole)) fixtures)
      ] ++
      [ ("Portion " ++ show n ++ "/" ++ show d, any (hasMove (hasShare (Fraction n d))) fixtures)
      | (n, d) <- [(1, 3), (1, 2), (1, 1)]
      ] ++
      [ ("coefficient " ++ show factor, any ((== factor) . coefficient) fixtures)
      | factor <- [0, 1, 1 / 10, 3]
      ] ++ valueChecks
    )
  where
    termCount predicate = predicate . length . terms
    nonzeroCount predicate = predicate . length . nonzeroTerms
    notes predicate = predicate . Set.size . Set.fromList . map (\(n, _, _, _) -> n) . nonzeroTerms
    nonzeroTerms = filter (\(_, _, _, v) -> v /= 0) . terms
    flat = exact . withoutNotes . terms
    bothSides entries = or
        [ Map.member (note, key, Not) entries | (note, key, Hat) <- Map.keys entries ]
    hasHashPair entries = or
        [ k /= l && (hash (k, title) == hash (l, otherTitle)) == collisions
        | (k, title) : rest <- tails (Set.toList (Set.fromList
                [key | (_, key, _) <- Map.keys entries]))
        , (l, otherTitle) <- rest
        , title == otherTitle
        ]

    hasMove predicate f = or
        [ predicate row key
        | row@(Row from _ _) <- rows f
        , ((_, key), net) <- Map.toList (balances (flat f))
        , net /= 0
        , matches missing from key
        ]
    concrete (Row (from, _) (to, _) _) _ = from /= missing && to /= missing
    fromWildcard (Row (from, _) _ _) (key, _) = from == missing && key == missing
    toWildcard (Row _ (to, _) _) (key, _) = to == missing && key /= missing
    sides compareSides (Row (_, source) (_, target) _) _ =
        compareSides (homeDebit source) (homeDebit target)
    hasShare wanted (Row _ _ share) _ = wanted == share
    hasChain f = any consumes (zip (rows f) (drop 1 (rows f)))
      where
        consumes (earlier, later) =
            transferLedger values missing [earlier, later] (flat f) /=
                Map.unionWith (++) (transferLedger values missing [earlier] (flat f))
                    (transferLedger values missing [later] (flat f))

    valueChecks = case smallest values of
        Nothing -> [("each decimal third starts with a multiple of three",
                     all exactThirds fixtures)]
        Just _ ->
            [ ("addition order can change floating point rounding", any changesRounding fixtures)
            , ("closing splits an exact balance", any
                (any splitReversal . Map.toList . closingLedger values . flat) fixtures)
            , ("Relabel splits an exact balance", any hasSplitTransfer fixtures)
            , ("positive product rounds to zero", any productUnderflows fixtures)
            , ("positive transfer share rounds to zero", any portionUnderflows fixtures)
            ]
    exactThirds fixture = and
        [ denominator (net / 3) == 1
        | (before, Row source _ (Fraction 1 3)) <- zip (inits table) table
        , let input = flat fixture
              current = Map.unionWith (++) input (transferLedger values missing before input)
        , ((_, key), net) <- Map.toList (balances current)
        , matches missing source key
        ]
      where
        table = rows fixture
    splitReversal ((_, (_, title), _), xs) = isClosing title && length xs > 1
    changesRounding = any (\xs -> sum xs /= sum (reverse xs))
        . Map.elems . ledger . withoutNotes . terms
    hasSplitTransfer f = any (splitFrom f) (rows f)
    splitFrom f row@(Row source _ Whole) =
        any (\((_, key, _), xs) -> matches missing source key && length xs > 1)
            (Map.toList (transferLedger values missing [row] (flat f)))
    splitFrom _ _ = False
    productUnderflows f = or
        [ v > 0 && coefficient f > 0 && rounded values (toRational v * factor) == 0
        | (_, _, _, v) <- terms f
        , let factor = toRational (coefficient f)
        ]
    portionUnderflows f = or
        [ net /= 0 && rounded values (abs net * (n % d)) == 0
        | Row source _ (Fraction n d) <- rows f
        , ((_, key), net) <- Map.toList (balances (flat f))
        , matches missing source key
        ]

-- | Verify that the comparison reports differences in side, order, notes, and count.
comparatorChecks :: Checks
comparatorChecks =
    [ ("comparator fixture is finite", property (finiteFixture doubleValues (Fixture sample 1 [])))
    , rejects "Hat left unchanged" (hatLedger reference) sample
    , rejects "duplicates summed" reference
        [(1, (Yen, Cash), Not, 3), (2, (Yen, Cash), Hat, 4)]
    , rejects "sequence reversed" reference (reverse sample)
    , rejects "note dropped" reference (take 2 sample)
    , rejects "debit and credit swapped" (select debit reference)
        (filter (\(_, (_, title), side, _) -> not (debit title side)) sample)
    ]
  where
    sample = [(1, (Yen, Cash), Not, 1), (1, (Yen, Cash), Not, 2), (2, (Yen, Cash), Hat, 4)]
    reference = exact sample
    rejects name expected actual = ("comparator detects " ++ name,
        property (not (isNothing (ledgerDifference doubleValues expected actual))))

-- | Check the independently documented errors at the upper binary64 boundary.
overflowChecks :: Checks
overflowChecks =
    [ ("overflow fixture is outside the finite arithmetic domain",
        property (not (finiteFixture doubleValues fixture)))
    , ("Relabel overflow reports source", case Transfer.mkTransferTable [publicRow row] of
        Left problem -> counterexample (show problem) (property False)
        Right table -> case Transfer.transferEntries table input of
            Left (Transfer.UnroundableAmount failed source) ->
                property (failed == publicRow row && source == Not :< (Yen, Sales))
            other -> counterexample (show other) (property False))
    , ("closing overflow reports source", case Closing.closingEntries input of
        Left (Closing.ClosingTransferError (NonFiniteBalance source)) ->
            property (source == Not :< (Yen, Sales))
        other -> counterexample (show other) (property False))
    ]
  where
    sale = (1, (Yen, Sales), Not, 1e308)
    row = Row (Yen, Sales) (Yen, RetainedEarnings) Whole
    fixture = Fixture [sale, sale] 1 [row]
    input = makeAlg FromList (terms fixture)

-- | Run fixed and reproducibly generated cases for one value and element type.
runValueChecks :: (BaseClass k, HatVal v, Real v, Eq bits, Show bits,
                   ExBaseClass (Basis k), Show (TitleOf (Basis k)))
               => String -> Values v bits -> Bool -> k -> k -> IO [Bool]
runValueChecks name values collisions first second = sequence
    [ runCoverage "fixed" fixed
    , runCoverage "generated" generated
    , runChecks name (concatMap (checkFixture values missing) (fixed ++ generated))
    ]
  where
    missing = wildcard
    fixed = fixedFixtures missing first second ++ tinyFixtures values first second 1
    generated = concat
        [ unGen (generatedFixtures missing first second) (mkQCGen seed) 40
            ++ tinyFixtures values first second seed
        | seed <- [17, 83, 197]
        ]
    runCoverage kind fixtures = runChecks name
        [(kind ++ " input coverage", conjoin
            [counterexample requirement reached
            | (requirement, reached) <- coverage values collisions missing fixtures])]

-- | Report every named check before returning the combined exit status.
runChecks :: String -> Checks -> IO Bool
runChecks scope checks = fmap and $ forM grouped $ \(name, checksForName) -> do
    result <- quickCheckWithResult stdArgs { chatty = False } (once (conjoin checksForName))
    let passed = isSuccess result
    putStrLn ((if passed then "[PASS] " else "[FAIL] ") ++ "DefinitionSpec " ++ scope
              ++ " / " ++ name)
    unless passed (putStr (output result))
    pure passed
  where
    grouped = Map.toAscList (Map.fromListWith (flip (++))
        [(name, [law]) | (name, law) <- checks])

-- The extra coordinate only indexes the reference ledger. The public input
-- is a single account, so it exercises whole-base encoding.
wholeBaseChecks :: Checks
wholeBaseChecks =
    [ ("sigma whole base " ++ show (width, size, arrival), conjoin
        [ counterexample "nonzero Not terms" (length nonzero == size && all isNot input)
        , counterexample "distinct bases" (Map.size expected == width)
        , counterexample "last new base" (lookup (last titles) (zip keys [1..]) == Just arrival)
        , counterexample "half boundary" (compare (2 * Map.size expected) (length nonzero)
                                         == compare (2 * width) size)
        , counterexample "ordered repeats" (any varied (Map.elems expected))
        , compareLedger doubleValues expected (readTerms result)
        , compareLedger doubleValues (barLedger doubleValues expected) (readTerms (bar result))
        , counterexample "norm" (observe doubleValues (norm result) ==
                                  expectedObservation doubleValues (gross expected))
        ])
    | (width, size, arrival) <- cases
    , let titles = take width [Cash ..]
          keys = take (arrival - 1) (cycle (init titles)) ++ [last titles]
              ++ take (size - arrival) (cycle titles)
          input = zipWith (\k v -> (0, (Yen, k), Not, v)) keys amounts
          nonzero = filter (\(_, _, _, v) -> v /= 0) input
          expected = exact input
          result = Alg.sigma input (\(_, (_, k), side, v) -> v .@ (side :< k))
    ]
  where
    cases = [(w, 128, w) | w <- [3, 8, 9, 11, 12, 13, 23, 24, 25]]
         ++ [(9, 128, 128)] ++ [(8, n, 8) | n <- [15, 16, 17]]
    amounts = 2 ^ (53 :: Int) : [fromIntegral i / 10 | i <- [1 :: Int ..]]
    isNot (_, _, side, _) = side == Not
    varied (v:vs) = any (/= v) vs
    varied [] = False
    readTerms = map readOne . Alg.toList
    readOne (v :@ side :< k) = (0, (Yen, k), side, v)
    readOne _ = error "expected one account per term"

-- | Check sums of short rows against the sequences of the original nonzero terms.
shapedChecks :: Checks
shapedChecks =
    [ ("multi-term sigma " ++ show method, conjoin
        [ check expected a
        , check (hatLedger expected) ((.^) a)
        , check (scaled expected) (2 .* a)
        , check residual (bar a)
        , check (select debit expected) (decL a)
        , check (select (\title side -> not (debit title side)) expected) (decR a)
        , check (select (\_ side -> side == Hat) expected) (decP a)
        , check (select (\_ side -> side == Not) expected) (decM a)
        , check (project first) (Alg.proj [HatNot :< (first, Cash)] a)
        , check (project missing) (Alg.proj [HatNot :< (missing, Cash)] a)
        , property (observe doubleValues (norm a) ==
                    expectedObservation doubleValues (gross expected))
        , case Transfer.mkTransferTable (map publicRow rules) of
            Left err -> counterexample (show err) False
            Right table -> case Transfer.transferEntries table a of
                Left err -> counterexample (show err) False
                Right moved -> check (transferLedger doubleValues missing rules expected) moved
        , journal noted j
        , journal (hatLedger noted) ((.^) j)
        , journal (scaled noted) (2 .* j)
        , journal (barLedger doubleValues (exact (withoutNotes both))) (bar j)
        , counterexample "missing wildcard, collision, or repeated terms" $
            first /= second && hash first == hash second &&
            all (\k -> Map.member (Journal.plank, (k, Cash), Hat) expected &&
                       Map.member (Journal.plank, (k, Cash), Not) expected) [first, second, missing]
        ])
    | method <- [LeftAssociated, RightAssociated, Balanced]
    , let a = Alg.sigma input (makeAlg method)
          j = Journal.sigmaOn 7 input (makeAlg method) .+ Journal.sigmaOn 8 input (makeAlg method)
    ]
  where
    first   = Exactly (Owner 1)
    second  = Exactly (Owner 2)
    missing = wildcard
    rules   = [Row (missing, Cash) (missing, Sales) Whole]
    input   = zipWith makeRow [1 :: Int .. 20] (cycle [first, second, missing])
    makeRow i k =
        [ (7, (k, Cash), Not, v)
        , (7, (k, Cash), Hat, v)
        , (7, (other, Cash), Not, amount)
        , (7, (k, Sales), Hat, 0)
        , (7, (k, Sales), Hat, v)
        ]
      where
        v = fromIntegral i / 10
        other | i == 9    = first
              | otherwise = k
        amount | i == 17   = 7
               | otherwise = v
    expected = exact (withoutNotes (concat input))
    both     = [(n, k, h, v) | n <- [7, 8], (_, k, h, v) <- concat input]
    noted    = exact both
    residual = barLedger doubleValues expected
    scaled   = scaleLedger doubleValues 2
    project k = Map.filterWithKey (\(_, key, _) _ -> matches missing (k, Cash) key) expected
    check want   = compareLedger doubleValues want . readAlg Journal.plank
    journal want = compareLedger doubleValues want . readJournal

-- | List the newest note first. Check the size of each map and the number
-- of distinct bases across notes before comparing both public readouts.
bookChecks :: Checks
bookChecks = large ++ small doubleValues "Double" ++ small decimalValues "MoneyDecimal"
          ++ small money "MoneyDouble"
  where
    money = Values (rounded doubleValues) castAmount (\(MoneyDouble v) -> castDoubleToWord64 v)
                   splitDouble finiteDouble (\(MoneyDouble v) -> finiteInput doubleValues v) Nothing
    castAmount = expectedObservation doubleValues
    regular offset n = (FromList, [(i, Not, 1) | i <- [offset + 1 .. offset + n]])
    large =
        [ bookCheck doubleValues Exactly "capacity" [16384, n] (8000 + n)
            [regular 0 16384, regular 8000 n]
        | n <- [16384, 16385] ] ++
        [ bookCheck doubleValues Exactly "recount" (replicate 40 1000) 1000
            (replicate 40 (regular 0 1000))
        , bookCheck doubleValues Exactly "disjoint" (replicate 4 12000) 48000
            [regular i 12000 | i <- [0,12000,24000,36000]]
        ]
    small :: (HatVal v, Real v, Fractional v, Eq bits, Show bits)
          => Values v bits -> String -> Checks
    small values name =
        [ bookCheck values Exactly (name ++ " ratio") [a,b] 320 [regular 0 a, regular 0 b]
        | (a,b) <- [(320,10), (320,9), (10,320)] ] ++
        [ bookCheck values Exactly (name ++ " partial") (replicate 6 40) 90 partial
        , bookCheck values Exactly (name ++ " rounding") (replicate 4 12) 12 rounding
        , bookCheck values (Exactly . Owner) (name ++ " collision") [12,12,12] 12
            (replicate 3 (regular (-1) 12))
        ] ++
        [ bookCheck values Exactly (name ++ " mixed") (map (length . snd) xs) 20 xs
        | xs <- [mixed, reverse mixed] ]
    partial = [(FromList, [(k, side i k, amount i k) | k <- [10*i+1 .. 10*i+40]])
              | i <- [0..5]]
    side i k | i == 1 && k <= 20 = Hat
             | otherwise = Not
    amount i k | i == 0 && k == 12 = 2
               | otherwise = 1
    rounding =
        [ (FromList, (1,h,x) : [(k, Not, toRational k / 10) | k <- [2..12]])
        | (h,x) <- [(Not,big), (Not,1), (Not,1), (Hat,big)] ]
    big = 2 ^ (53 :: Int)
    mixed = [(method, [(k, Not, toRational k / 10) | k <- [1..n]])
            | (method,n) <- [(FromList,20), (Sigma,15), (LeftAssociated,4),
                             (FromList,15), (FromList,12), (Sigma,20)]]

bookCheck :: (HatVal v, Real v, Fractional v, Eq bits, Show bits, Typeable k,
              Ord k, Show k, Hashable k)
          => Values v bits -> (Int -> Wild k) -> String -> [Int] -> Int
          -> [(Build, [(Int, Hat, Rational)])] -> (String, Property)
bookCheck values key name sizesByNote distinct chunks =
    ("bar notes " ++ name ++ show (take 2 sizesByNote), conjoin
        [ counterexample "note order or sizes" $
            length (List.nub (map hash ids)) == length ids &&
            reverse (HashMap.keys (Journal.toMap book)) == order &&
            map (Set.size . Set.fromList) keys == sizesByNote &&
            Set.size (Set.fromList (concat keys)) == distinct &&
            and (zipWith valid chunks built)
        , counterexample "wildcard and hash collision" $
            all (> 0) [i | (_,xs) <- chunks, (i,_,_) <- xs] ||
            (any (elem (Wild,Cash)) keys && key 1 /= key 2 &&
             hash (key 1,Cash) == hash (key 2,Cash))
        , counterexample "Journal" $ compareLedger values expected (readJournal (bar book))
        , counterexample "Alg" $ compareLedger values expected
            (readAlg Journal.plank (bar (Journal.toAlg book)))
        ])
  where
    ids = [1..length chunks]
    order = reverse (HashMap.keys (HashMap.fromList [(i,()) | i <- ids]))
    input = [[(note, (owner i,Cash), h, fromRational v) | (i,h,v) <- xs]
            | (note,(_,xs)) <- zip order chunks]
    owner 0 = Wild
    owner i = key i
    keys = map (map (\(_,k,_,_) -> k)) input
    built = zipWith (makeAlg . fst) chunks input
    valid (FromList,xs) (Internal.Liner m _) = length xs >= 9 && HashMap.size m == length xs
    valid (FromList,_) _ = False
    valid (Sigma,xs) _ = length xs >= 9
    valid (_,xs) _ = length xs <= 8
    book = Journal.fromMap (HashMap.fromList (zip order built))
    expected = barLedger values (exact (withoutNotes (concat input)))

-- The two notes cancel differently when grouped before the transfer.
journalTransferChecks :: Checks
journalTransferChecks =
    [ ("journal transfer input", conjoin
        [ counterexample "collision" (first /= second && hash (first, Sales) == hash (second, Sales))
        , counterexample "missing owner" (Map.member (7, (wildcard, Sales), Not) input)
        , counterexample "repeated amounts and opposing sides" $
            amounts input 7 Sales Not == [toRational big, 1] &&
            amounts input 7 Purchases Not == [5] && amounts input 7 Purchases Hat == [2]
        , counterexample "split and cancellation" $
            amounts separate 7 Sales Hat == [toRational big, 1] && amounts separate 8 Sales Not == [toRational big] &&
            amounts combined 10 Sales Hat == [1]
        , counterexample "both rows must reach the same destination" $
            length (atTarget Not) == 2 * length keys && length (atTarget Hat) == length keys
        , counterexample "note with no selected accounts" $
            HashMap.member 9 (Journal.toMap source) && all (\(n, _, _) -> n /= 9) (Map.keys separate)
        , compareLedger doubleValues input (readJournal source)
#ifdef EA_CHECK_COLUMNS
        -- The representation module is available only when building from source.
        , counterexample "packed and total terms" $
            columnarJournalCounts source == (6 * length keys, length postings)
#endif
        ])
    , ("journal transfer separate", check id separate)
    , ("journal transfer combined", check (const 10) combined)
    ]
  where
    first = Exactly (Owner 1)
    second = Exactly (Owner 2)
    keys = wildcard : map (Exactly . Owner) [1 .. 384]
    big = 9007199254740992
    target = (first, RetainedEarnings)
    rules = [Row (wildcard, title) target Whole | title <- [Sales, Purchases]]
    batches =
        [ (7, Sales, Not, const big), (7, Sales, Not, const 1)
        , (7, Purchases, Not, (4 +)), (7, Purchases, Hat, const 2)
        , (8, Sales, Hat, const big), (8, Purchases, Not, const 2) ]
    indexed = zip keys [0 :: Double ..]
    extra = (9, (first, Cash), Not, 1)
    postings = extra : [(n, (k, title), h, f i) | (n, title, h, f) <- batches, (k, i) <- indexed]
    source = book id
    book :: HatVal v => (Double -> v) -> Journal.Journal Int v (Basis (Wild Owner))
    book wrap = makeJournal LeftAssociated [(9, (first, Cash), Not, wrap 1)] .+ mconcat
        [ Journal.sigmaOn n indexed (\(k, i) -> wrap (f i) .@ h :< (k, title))
        | (n, title, h, f) <- batches ]
    input = exact postings
    amounts entries n title h = Map.findWithDefault [] (n, (first, title), h) entries
    atTarget h = Map.findWithDefault [] (7, target, h) separate
    separate = expected id
    combined = expected (const 10)
    expected group = Map.unions
        [ Map.mapKeys (\(_, k, h) -> (n, k, h)) $
            transferLedger doubleValues wildcard rules (exact (withoutNotes ts))
        | (n, ts) <- Map.toList (Map.fromListWith (flip (++))
            [(group n, [t]) | t@(n, _, _, _) <- postings]) ]
    check group wanted = case Transfer.mkTransferTable (map publicRow rules) of
        Left err -> counterexample (show err) False
        Right table -> conjoin
            [ case Transfer.transferEntriesBy group table source of
                Left err -> counterexample (show err) False
                Right result -> conjoin
                    [ compareLedger doubleValues wanted (readJournal result)
                    , counterexample "empty note survived" (not (HashMap.member 9 (Journal.toMap result))) ]
            , case Transfer.transferEntriesBy group table (book MoneyDouble) of
                Left err -> counterexample (show err) False
                Right result -> compareLedger doubleValues wanted
                    [(n, k, h, v) | (n, k, h, MoneyDouble v) <- readJournal result]
            ]

-- A later classification failure takes precedence over an earlier rounding failure.
transferFailureChecks :: Checks
transferFailureChecks =
    [ ("journal transfer successful prefix", case run [good] of
        Left err -> counterexample (show err) False
        Right result -> compareLedger decimalValues
            (ledger [(7, sale, Hat, 1), (7, target, Not, 1)]) (readJournal result))
    , ("journal transfer rounding", fails [good, third] unroundable)
    , ("journal transfer classification", fails [good, unknownRow] unclassified)
    , ("journal transfer error priority", fails [good, third, unknownRow] unclassified)
    ]
  where
    key = Exactly . Owner
    sale = (key 1, Sales)
    cash = (key 2, Cash)
    unknown = (key 3, wildcard)
    target = (key 4, RetainedEarnings)
    good = Row sale target Whole
    third = Row cash target (Fraction 1 3)
    unknownRow = Row unknown target Whole
    unroundable = Transfer.UnroundableAmount (publicRow third) (Not :< cash)
    unclassified = Transfer.UnclassifiedAccount (Not :< unknown)
    source = makeJournal LeftAssociated [(7, k, Not, 1 :: MoneyDecimal) | k <- [sale, cash, unknown]]
    run rowsToApply = case Transfer.mkTransferTable (map publicRow rowsToApply) of
        Left err -> error (show err)
        Right table -> Transfer.transferEntriesBy id table source
    fails rules err = case run rules of
        Right _ -> counterexample "partial transfer escaped" False
        Left actual -> counterexample (show actual) (actual == Transfer.TransferFailed 7 err)

-- | Check both value types with distinct hashes and with deliberate collisions.
runTests :: IO ()
runTests = do
    let owner1 = Exactly (Owner 1)
        owner2 = Exactly (Owner 2)
    algebra <- sequence
        [ runValueChecks "Double, distinct hashes" doubleValues False Yen Dollar
        , runValueChecks "Double, hash collisions" doubleValues True owner1 owner2
        , runValueChecks "MoneyDecimal, distinct hashes" decimalValues False Yen Dollar
        , runValueChecks "MoneyDecimal, hash collisions" decimalValues True owner1 owner2
        ]
    special <- runChecks "fixed boundary cases"
        (journalTransferChecks ++ transferFailureChecks ++ shapedChecks ++
         bookChecks ++ wholeBaseChecks ++ comparatorChecks ++ overflowChecks)
    unless (special && and (concat algebra)) exitFailure
