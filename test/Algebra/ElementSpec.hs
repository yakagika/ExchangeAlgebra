{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DerivingVia #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE TupleSections #-}
{-# OPTIONS_GHC -Wall #-}

-- | Check Definition 1 by enumerating the query and entry at each position.
-- The reference compares lists of elements independently of base construction.
module Algebra.ElementSpec (runTests) where

import Data.List (nub, sort)
import qualified Data.Text as Text
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Transfer ( TransferRow
                                           , TransferTableError(OverlappingRows)
                                           , mkTransferTable
                                           , (.->)
                                           , (|%)
                                           )
import qualified ExchangeAlgebra.Accounting.Transfer as Accounting
import ExchangeAlgebra.Algebra ( BaseClass
                               , CountUnit(..)
                               , Element(..)
                               , Hashable(hashWithSalt)
                               , Hat(..)
                               , HatBase((:<))
                               , Wild(..)
                               )
import ExchangeAlgebra.Algebra.Element (matchesQuery)
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Transfer ( TransferRule(..)
                                        , TransferRuleError(OverlappingRules)
                                        , TransferScale(Relabel)
                                        , mkTransferRules
                                        , transferEntries
                                        )
import Support (assertEqual)

-- | Each position has two distinct concrete values and a wildcard.
type Axis = Wild Int

-- | An independent query and entry, in component order.
type Row = [(Axis, Axis)]

-- | Enumerate all nine pairs at one position, with matching pairs elsewhere.
rows :: Int -> [Row]
rows width = concatMap vary positions
  where
    positions = [1 .. width]

    vary :: Int -> [Row]
    vary focus = sequence [choices focus i | i <- positions]

    choices :: Int -> Int -> [(Axis, Axis)]
    choices focus i
        | focus == i = [(p, e) | p <- values, e <- values]
        | otherwise  = [(x, x), (Wild, x), (Wild, Wild)]
      where
        x      = Exactly (2 * i)
        values = [Wild, x, Exactly (2 * i + 1)]

-- | Definition 1 uses the wildcard only on the query side.
accepts :: Row -> Bool
accepts = all (\(p, e) -> p == Wild || p == e)

-- | Verify both outcomes and both ways to query a stored wildcard.
coverage :: String -> [Row] -> IO ()
coverage name samples = do
    let hits = length (filter accepts samples)
        concrete = length [() | row <- samples, (Exactly _, Wild) <- row]
        both = length [() | row <- samples, (Wild, Wild) <- row]
    assertEqual (name ++ " coverage") True
        (hits > 0 && hits < length samples && concrete > 0 && both > 0)

-- | Compare matching with the oracle.
check :: Element a => String -> [(a, a, Bool)] -> IO ()
check name samples =
    assertEqual (name ++ " Definition 1")
        [result | (_, _, result) <- samples]
        [matchesQuery q e | (q, e, _) <- samples]

-- | Exercise every position and all nine combinations of sides for one shape.
shape :: BaseClass a => String -> Int -> ((Int -> Axis) -> a) -> IO ()
shape name width build = do
    coverage name input
    check name pairs
    check (name ++ " HatBase")
        [ (p :< q, h :< e, (p == HatNot || p == h) && result)
        | (q, e, result) <- pairs
        , p <- sides
        , h <- sides
        ]
  where
    input = rows width
    sides = [Hat, Not, HatNot]
    pairs = [(build (component fst row), build (component snd row), accepts row)
            | row <- input]

    component :: ((Axis, Axis) -> Axis) -> Row -> Int -> Axis
    component select row i = maybe Wild select (lookup i (zip [1 ..] row))

-- | An integer component with a reserved wildcard.
newtype Owner = Owner Int
    deriving (Eq, Ord, Show, Generic)

instance Hashable Owner

instance Element Owner where
    wildcard = Owner (-1)

-- | A record that fills its fields independently, including partial patterns.
data Fields = Fields
    { firstField  :: Axis
    , secondField :: Axis
    } deriving (Eq, Ord, Show, Generic)

instance Hashable Fields

instance Element Fields where
    wildcard = Fields Wild Wild
    ignoreWildcard (Fields a b) (Fields c d) =
        Fields (ignoreWildcard a c) (ignoreWildcard b d)

-- | The label survives substitution but does not participate in equality.
data Label = Label Axis Int deriving Show

instance Eq Label where
    Label x _ == Label y _ = x == y

instance Ord Label where
    compare (Label x _) (Label y _) = compare x y

instance Hashable Label where
    hashWithSalt salt (Label x _) = hashWithSalt salt x

instance Element Label where
    wildcard = Label Wild 0
    ignoreWildcard (Label x _) (Label y tag) = Label (ignoreWildcard x y) tag

-- | Check a user-defined element alone, inside tuples, and with a side.
custom :: Element a => String -> [(a, a, Bool)] -> IO ()
custom name samples = do
    check name samples
    check (name ++ " in tuple") [((q, Wild), (e, concrete), ok) | (q, e, ok) <- samples]
    check (name ++ " on right") [((Wild, q), (concrete, e), ok) | (q, e, ok) <- samples]
    check (name ++ " nested") [((Yen, (q, Wild)), (Yen, (e, concrete)), ok)
                             | (q, e, ok) <- samples]
    check (name ++ " HatBase") [(HatNot :< (q, Yen), Not :< (e, Yen), ok)
                              | (q, e, ok) <- samples]
  where
    concrete :: Axis
    concrete = Exactly 1

-- | Test independent substitution, ignored labels, and the default methods.
userTypes :: IO ()
userTypes = do
    custom "fields" [(Fields a b, Fields c d, accepts [(a, c), (b, d)])
                    | [(a, c), (b, d)] <- rows 2]
    custom "label" [(Label q 9, Label e 7, accepts [(q, e)]) | [ (q, e) ] <- rows 1]
    custom "defaults" [(owner q, owner e, accepts [(q, e)]) | [(q, e)] <- rows 1]
    let Label _ tag = ignoreWildcard (Label (Exactly 1) 7) (Label Wild 9)
    assertEqual "substitution changes label" 9 tag
  where
    owner :: Axis -> Owner
    owner Wild        = Owner (-1)
    owner (Exactly i) = Owner i

-- | The first number identifies the key. The second is a diagnostic label.
newtype K = K (Wild (Int, Int))
    deriving stock Show
    deriving newtype Element

-- | Keep the wildcard distinct from all concrete identifiers.
identifier :: Wild (Int, a) -> Axis
identifier Wild             = Wild
identifier (Exactly (i, _)) = Exactly i

instance Eq K where
    K a == K b = identifier a == identifier b

instance Ord K where
    compare (K a) (K b) = compare (identifier a) (identifier b)

instance Hashable K where
    hashWithSalt salt (K a) = hashWithSalt salt (identifier a)

-- | The label has its own wildcard in the underlying tuple.
newtype P = P (Axis, Axis)
    deriving stock Show
    deriving newtype Element

instance Eq P where
    P (a, _) == P (b, _) = a == b

instance Ord P where
    compare (P (a, _)) (P (b, _)) = compare a b

instance Hashable P where
    hashWithSalt salt (P (a, _)) = hashWithSalt salt a

-- | Derive the element operations via the wrapped type, with the same key as K.
newtype Via = Via (Wild (Int, Int))
    deriving stock Show
    deriving Element via (Wild (Int, Int))

instance Eq Via where
    Via a == Via b = K a == K b

instance Ord Via where
    compare (Via a) (Via b) = compare (K a) (K b)

instance Hashable Via where
    hashWithSalt salt (Via a) = hashWithSalt salt (K a)

-- | The label type is a parameter and does not participate in equality.
newtype Coarse a = Coarse (Wild (Int, a))
    deriving stock Show
    deriving newtype Element

instance Eq (Coarse a) where
    Coarse a == Coarse b = identifier a == identifier b

instance Ord (Coarse a) where
    compare (Coarse a) (Coarse b) = compare (identifier a) (identifier b)

instance Hashable (Coarse a) where
    hashWithSalt salt (Coarse a) = hashWithSalt salt (identifier a)

-- | Compare the query identifier with the stored identifier, ignoring labels.
derived :: (Element a, Eq raw)
        => String
        -> (raw -> a)
        -> (raw -> Axis)
        -> [raw]
        -> IO ()
derived name wrap key values = do
    let pairs = [(q, e) | q <- values, e <- values]
        sameKey = [(q, e) | (q, e) <- pairs, q /= e, wrap q == wrap e]
        different = [(q, e) | (q, e) <- pairs, q /= e, wrap q /= wrap e]
    assertEqual (name ++ " equality coverage") True (not (null sameKey) && not (null different))
    custom name [(wrap q, wrap e, key q == Wild || key q == key e) | (q, e) <- pairs]

-- | Check a balance of one with a single term, a netted result, and two terms.
-- 'fromList' keeps the two terms in a hash map, and addition keeps them in a short vector.
ledgerCases :: Element a => String -> a -> a -> IO ()
ledgerCases name query stored = do
    let entry = Not :< (stored, Yen)
        quarter = 0.25 Algebra..@ entry
        rest = 0.75 Algebra..@ entry
        listed = Algebra.fromList [quarter, rest]
        books = [ (1 Algebra..@ entry, [1])
                , (Algebra.bar listed, [1])
                , (listed, [0.25, 0.75])
                , (quarter Algebra..+ rest, [0.25, 0.75])
                ]
        patterns = [Not :< (query, Yen), Not :< (query, CountUnit), HatNot :< wildcard]
        target = HatNot :< (wildcard, Dollar)
        rules = [TransferRule p target Relabel | p <- patterns]
        original  = TransferRule (Not :< (query, Yen)) target Relabel
        duplicate = TransferRule entry target Relabel
        entries values =
            [ (show (Hat :< (stored, Yen)), values)
            , (show (Not :< (stored, Dollar)), values)
            ]
    assertEqual (name ++ " projected amounts") (replicate 12 (1, 1))
        [(Algebra.norm (Algebra.proj [p] book), Algebra.projNetNorm [p] book)
        | p <- patterns, (book, _) <- books]
    assertEqual (name ++ " transfer entries")
        [Right (entries values) | _ <- rules, (_, values) <- books]
        [moved rule book | rule <- rules, (book, _) <- books]
    assertEqual (name ++ " duplicate source") True (overlaps original duplicate)
  where
    -- The amounts of each base in their order, without netting. The printed bases include
    -- the labels that equality ignores.
    moved :: Element b => TransferRule Double (HatBase (b, CountUnit))
          -> Algebra.Alg Double (HatBase (b, CountUnit))
          -> Either String [(String, [Double])]
    moved rule book = case mkTransferRules [rule] of
        Left problem -> Left (show problem)
        Right table  -> case transferEntries table book of
            Left problem -> Left (show problem)
            Right result -> Right (columns (reverse (Algebra.foldEntries printed [] result)))

    columns :: [(String, Double)] -> [(String, [Double])]
    columns terms = [ (base, [value | (other, value) <- terms, other == base])
                    | base <- nub (sort (map fst terms))
                    ]

    printed :: Show b => [(String, Double)] -> Double -> b -> [(String, Double)]
    printed terms value entry = (show entry, value) : terms

    overlaps :: Element b => TransferRule Double (HatBase (b, CountUnit))
             -> TransferRule Double (HatBase (b, CountUnit))
             -> Bool
    overlaps a b = case mkTransferRules [a, b] of
        Left (OverlappingRules _ _) -> True
        Right _                     -> False

-- | Use equal identifiers with different labels and include unequal identifiers.
derivedTypes :: IO ()
derivedTypes = do
    let values = [Wild, Exactly (1, 9), Exactly (1, 7), Exactly (2, 7)]
        tupleValues = [ (a, b)
                      | a <- [Wild, Exactly 1, Exactly 2]
                      , b <- [Wild, Exactly 7, Exactly 9]
                      ]
    assertEqual "literal selections" (replicate 4 [True, False, False])
        [literal K, literal Via, literal Coarse, [matchesQuery (P q) (P e) | (q, e) <- labelled]]
    derived "K" K identifier values
    derived "P" P fst tupleValues
    derived "Via" Via identifier values
    derived "Coarse" Coarse identifier values
    ledgerCases "K" (K (Exactly (1, 9))) (K (Exactly (1, 7)))
    ledgerCases "P" (P (Exactly 1, Exactly 9)) (P (Exactly 1, Exactly 7))
    ledgerCases "Via" (Via (Exactly (1, 9))) (Via (Exactly (1, 7)))
    ledgerCases "Coarse" (Coarse (Exactly (1, True))) (Coarse (Exactly (1, False)))
  where
    -- The same identifier with another label, another identifier, and a stored wildcard.
    literal :: Element a => (Wild (Int, Int) -> a) -> [Bool]
    literal wrap = [ matchesQuery (wrap (Exactly (1, 9))) (wrap e)
                   | e <- [Exactly (1, 7), Exactly (2, 9), Wild]
                   ]

    labelled :: [((Axis, Axis), (Axis, Axis))]
    labelled = [ ((Exactly 1, Exactly 9), e)
               | e <- [(Exactly 1, Exactly 7), (Exactly 2, Exactly 9), (Wild, Exactly 9)]
               ]

-- | Exercise all five element types with their own wildcards and two concrete values.
mixed :: IO ()
mixed = shape "mixed" 5 build
  where
    build :: (Int -> Axis) -> (AccountTitles, Text.Text, CountUnit, Wild Int, Owner)
    build x =
        ( choose AccountTitle Sales Cash (x 1)
        , choose Text.empty (Text.pack "A") (Text.pack "B") (x 2)
        , choose CountUnit Yen Dollar (x 3)
        , choose Wild (Exactly 1) (Exactly 2) (x 4)
        , choose (Owner (-1)) (Owner 3) (Owner 4) (x 5)
        )

    -- Each position supplies consecutive values starting at an even integer.
    choose :: a -> a -> a -> Axis -> a
    choose anyValue _ _ Wild = anyValue
    choose _ first second (Exactly i)
        | even i    = first
        | otherwise = second

-- | Neither the substitution nor the equality of this type reads an argument.
data Single = Single
    deriving (Show, Generic)

instance Eq Single where
    _ == _ = True

instance Ord Single where
    compare _ _ = EQ

instance Hashable Single

instance BaseClass Single

instance Element Single where
    wildcard = Single
    ignoreWildcard _ after = after

-- | A match must leave each part unevaluated that the result does not depend on.
shortCircuit :: IO ()
shortCircuit = do
    assertEqual "short circuit" False
        (matchesQuery (one, missing) (two, one))
    assertEqual "short circuit inside a nested pair" False
        (matchesQuery ((Wild, one), missing) ((one, two), one))
    assertEqual "short circuit after the side" False
        (matchesQuery (Not :< (missing, one)) (Hat :< (one, one)))
    assertEqual "short circuit of seven" False
        (matchesQuery (seven one missing) (seven two one))
    assertEqual "unread last of seven" True
        (matchesQuery (seven one missing) (seven one Single))
    assertEqual "unread query" True (matchesQuery (missing, Yen) (Single, Yen))
    assertEqual "unread entry" True (matchesQuery (Single, Yen) (missing, Yen))
    assertEqual "unread source of a transfer row" [True, True]
        [overlapping missing Single, overlapping Single missing]
  where
    one, two :: Axis
    one = Exactly 1
    two = Exactly 2

    seven :: Axis -> a -> (Axis, Axis, Axis, Axis, Axis, Axis, a)
    seven first = (first, one, one, one, one, one, )

    -- Invariant: an earlier mismatch or the component's own rule settles each match above.
    missing :: a
    missing = error "short circuit invariant: evaluated an unneeded part"

    -- Any two sources of this type overlap.
    overlapping :: Single -> Single -> Bool
    overlapping first second =
        case mkTransferTable [row first, row second] of
            Left (OverlappingRows _ _) -> True
            _                          -> False

    row :: Single -> TransferRow (HatBase Single)
    row source = source .-> Single |% Accounting.Relabel

-- | Cover all supported tuple sizes, both nesting directions, and custom elements.
runTests :: IO ()
runTests = do
    shape "single" 1 (\x -> x 1)
    shape "pair" 2 (\x -> (x 1, x 2))
    shape "triple" 3 (\x -> (x 1, x 2, x 3))
    shape "four" 4 (\x -> (x 1, x 2, x 3, x 4))
    shape "five" 5 (\x -> (x 1, x 2, x 3, x 4, x 5))
    shape "six" 6 (\x -> (x 1, x 2, x 3, x 4, x 5, x 6))
    shape "seven" 7 (\x -> (x 1, x 2, x 3, x 4, x 5, x 6, x 7))
    shape "nested left" 3 (\x -> ((x 1, x 2), x 3))
    shape "nested right" 3 (\x -> (x 1, (x 2, x 3)))
    mixed
    userTypes
    derivedTypes
    shortCircuit
