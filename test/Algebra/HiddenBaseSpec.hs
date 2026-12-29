{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wall -fno-specialise #-}

-- | Queries on a ledger from two places in a program, if only one of them knows the base type.
--
-- The instances of 'HasElementKeys' for tuples and for user types overlap the general one.
-- GHC 9.8 and 9.10 select the general one, and give no warning, for a type that an existential
-- constructor hides, and for a type variable of a class or instance declaration. A ledger and a
-- query from two places can then divide a base in two ways, and the instance at the query must
-- decide the result.
--
-- A specialization assumes that a type has one instance, and would merge the two places if GHC
-- saw both types. This module turns it off.
module Algebra.HiddenBaseSpec (runTests) where

import Data.List (nub)

import ExchangeAlgebra.Algebra hiding (filter, map)
import ExchangeAlgebra.Journal ((.|))
import qualified ExchangeAlgebra.Journal as Journal
import Support (assertEqual)

-- * Base types

type Point = (Wild Int, Wild Int, Wild Int)

-- | A base of two parts. The type of the first part can be hidden.
newtype Beside a = Beside (a, Wild Int)
    deriving (Eq, Ord, Show, Hashable, Element, BaseClass)

instance HasElementKeys a => HasElementKeys (Beside a) where
    toElementKeys (Beside (part, other)) = toElementKeys part ++ [ElementKey other]

-- | A part that gives one component, but of another type than its own.
newtype Packed = Packed (Wild Int, Wild Int)
    deriving (Eq, Ord, Show, Hashable, Element, BaseClass)

instance HasElementKeys Packed where
    toElementKeys (Packed part) = [ElementKey part]

-- | A value with a label. Equality ignores the label, but a query with a wildcard can select
-- it through the instance of 'HasElementKeys'.
data Labelled a = Labelled a (Wild Int) deriving Show

instance Eq a => Eq (Labelled a) where
    Labelled x _ == Labelled y _ = x == y

instance Ord a => Ord (Labelled a) where
    compare (Labelled x _) (Labelled y _) = compare x y

instance Hashable a => Hashable (Labelled a) where
    hashWithSalt salt (Labelled x _) = hashWithSalt salt x

instance Element a => Element (Labelled a) where
    wildcard = Labelled wildcard Wild
    haveWildcard (Labelled x label) = haveWildcard (x, label)
    equal (Labelled x _) (Labelled y _) = equal x y
    ignoreWildcard (Labelled x _) (Labelled y label) = Labelled (ignoreWildcard x y) label

instance Element a => BaseClass (Labelled a)

instance HasElementKeys a => HasElementKeys (Labelled a) where
    toElementKeys (Labelled x label) = toElementKeys x ++ [ElementKey label]

-- * Postings and queries

-- | A posting. The amounts are distinct powers of two, so a sum identifies its postings.
data Row = Row Double Hat Point

-- | The side and the components of a query.
data Query = Query Hat Point
    deriving (Eq, Show)

-- | Postings that repeat their bases, use both sides, and store wildcards. Any two components
-- determine the other one, which can therefore serve as a label.
rows :: [Row]
rows = take 24 (zipWith3 Row (iterate (* 2) 1) (cycle [Not, Not, Hat, Not, Hat]) (cycle points))
  where
    points =
        [ (Exactly 0, Exactly 0, Wild)
        , (Exactly 0, Exactly 1, Exactly 0)
        , (Exactly 0, Exactly 2, Exactly 1)
        , (Exactly 1, Exactly 0, Exactly 1)
        , (Exactly 1, Exactly 1, Wild)
        , (Exactly 1, Exactly 2, Exactly 0)
        , (Wild, Exactly 0, Exactly 0)
        , (Wild, Exactly 1, Exactly 1)
        , (Wild, Exactly 2, Wild)
        ]

-- | Every query on the elements of the postings, alone and with the next one.
questions :: [[Query]]
questions = map (: []) single ++ zipWith (\query next -> [query, next]) single (drop 1 single)
  where
    single = [Query side (x, y, z) | side <- [Hat, Not, HatNot], x <- part, y <- part, z <- part]
    part = [Wild, Exactly 0, Exactly 1, Exactly 2]

-- | Definition 1: a wildcard of the query selects any element. A stored wildcard is one value
-- of its component.
selects :: Query -> Row -> Bool
selects (Query side (x, y, z)) (Row _ stored (a, b, c)) =
    (side == HatNot || side == stored) && x `meets` a && y `meets` b && z `meets` c
  where
    meets :: Wild Int -> Wild Int -> Bool
    meets Wild _         = True
    meets wanted element = wanted == element

-- | The sum of the selected postings.
gross :: [Row] -> [Query] -> Double
gross held queries = sum [value | row@(Row value _ _) <- held, any (`selects` row) queries]

-- | The selected postings, netted within each base.
net :: [Row] -> [Query] -> Double
net held queries = sum [abs (total Not point - total Hat point) | point <- nub (map place held)]
  where
    place :: Row -> Point
    place (Row _ _ point) = point

    total :: Hat -> Point -> Double
    total side point =
        gross [row | row@(Row _ stored _) <- held, stored == side, place row == point] queries

-- * Two places that divide a base

-- | What one place in a program makes for a base type. The instance of 'HasElementKeys' that
-- GHC selects at that place divides the bases. "Outside" is a place that knows the type.
data Site b = Site
    { divide   :: Point -> [ElementKey]
    , ledgers  :: [Ledger b]
    , readings :: [Reading b]
    }

-- | The form of a ledger, its postings, and the ledger.
data Ledger b = Ledger String [Row] (Alg Double (HatBase b))

-- | The name of a function, its definition on postings, and the function.
data Reading b =
    Reading String ([Row] -> [Query] -> Double) ([Query] -> Alg Double (HatBase b) -> Double)

site :: forall b. (BaseClass b, HasElementKeys b) => (Point -> b) -> Site b
site hide = Site
    { divide = toElementKeys . hide
    , ledgers =
        [ Ledger "fromList" rows listed
        , Ledger "sigma" rows packed
        , Ledger "sigma of sums" rows (sigma (chunks [1 ..] rows) total)
        , Ledger "(.+)" few (total few)
        , Ledger "sigma and fromList" (rows ++ rows) (packed .+ listed)
        ]
    , readings =
        [ Reading "proj" gross $ \query -> norm . proj (map ask query)
        , Reading "projNetNorm" net $ \query -> projNetNorm (map ask query)
        , Reading "balanceBy" net $ \query -> balanceBy (map ask query) []
        , Reading "projWithBase" gross $ \query ledger ->
            Journal.norm (Journal.projWithBase (map ask query) (ledger .| "note"))
        ]
    }
  where
    listed, packed :: Alg Double (HatBase b)
    listed = fromList (map term rows)
    packed = sigma rows term

    few :: [Row]
    few = take 5 rows

    term :: Row -> Alg Double (HatBase b)
    term (Row value side point) = value .@ (side :< hide point)

    total :: [Row] -> Alg Double (HatBase b)
    total = foldr ((.+) . term) Zero

    ask :: Query -> HatBase b
    ask (Query side point) = side :< hide point

    -- The widths of the sums differ, so some of them share a table without fixed columns.
    chunks :: [Int] -> [Row] -> [[Row]]
    chunks (size : sizes) xs@(_ : _) = take size xs : chunks sizes (drop size xs)
    chunks _ _                       = []

-- | The constructor does not hold the instance of 'HasElementKeys'. The site was made where
-- the type is known.
data Hidden = forall a. BaseClass a => Hidden (Point -> a) (Site a)

-- | Only the type of the first part is hidden.
data HiddenPart = forall a. BaseClass a =>
    HiddenPart ((Wild Int, Wild Int) -> a) (Site (Beside a))

hidden :: (BaseClass a, HasElementKeys a) => (Point -> a) -> Hidden
hidden hide = Hidden hide (site hide)

hiddenPart :: (BaseClass a, HasElementKeys a) => ((Wild Int, Wild Int) -> a) -> HiddenPart
hiddenPart hide = HiddenPart hide (site (beside hide))

beside :: ((Wild Int, Wild Int) -> a) -> Point -> Beside a
beside hide (x, y, z) = Beside (hide (x, y), z)

-- | Base types with a method that makes a site. The default method makes it for a type
-- variable of this declaration.
class BaseClass b => Declared b where
    declared :: (Point -> b) -> Site b
    declared = site

instance Declared Point

-- | Here only the type of the first part is a type variable.
instance BaseClass a => Declared (Beside a) where
    declared = site

-- | Read the ledgers of each site at the other one. The two functions give the part of a query
-- that the base type compares outside and inside.
checkSites :: forall b.
              String -> (Query -> Query) -> (Query -> Query) -> Site b -> Site b -> IO ()
checkSites title outsideSees insideSees outside inside = do
    assertEqual (title ++ ", the sites divide each base in two ways") []
        [point | Row _ _ point <- rows, divide outside point == divide inside point]
    agree "ledger inside" outsideSees (ledgers inside) (readings outside)
    agree "query inside" insideSees (ledgers outside) (readings inside)
  where
    agree :: String -> (Query -> Query) -> [Ledger b] -> [Reading b] -> IO ()
    agree place sees made functions = sequence_
        [ assertEqual (title ++ ", " ++ place ++ ", " ++ form ++ ", " ++ name) []
            [q | q <- questions, actual q ledger /= expected held (map sees q)]
        | Ledger form held ledger <- made
        , Reading name expected actual <- functions
        ]

runTests :: IO ()
runTests = do
    checkHidden "hidden tuple" id id (hidden (id :: Point -> Point))
    checkHidden "hidden label" (exactly withoutThird) withoutThird
        (hidden (\(x, y, z) -> Labelled (x, y) z))
    checkPart "tuple in a part" id id
        (hiddenPart (id :: (Wild Int, Wild Int) -> (Wild Int, Wild Int)))
    checkPart "one component in a part" id id (hiddenPart Packed)
    checkPart "label in a part" (exactly withoutSecond) withoutSecond
        (hiddenPart (uncurry Labelled))
    checkDeclared "tuple in a class declaration" (id :: Point -> Point)
    checkDeclared "part in an instance declaration"
        (beside (id :: (Wild Int, Wild Int) -> (Wild Int, Wild Int)))
  where
    checkHidden :: String -> (Query -> Query) -> (Query -> Query) -> Hidden -> IO ()
    checkHidden title outsideSees insideSees (Hidden hide outside) =
        checkSites title outsideSees insideSees outside (site hide)

    checkPart :: String -> (Query -> Query) -> (Query -> Query) -> HiddenPart -> IO ()
    checkPart title outsideSees insideSees (HiddenPart hide outside) =
        checkSites title outsideSees insideSees outside (site (beside hide))

    checkDeclared :: (Declared b, HasElementKeys b) => String -> (Point -> b) -> IO ()
    checkDeclared title hide = checkSites title id id (site hide) (declared hide)

    withoutSecond, withoutThird :: Query -> Query
    withoutSecond (Query side (x, _, z)) = Query side (x, Wild, z)
    withoutThird (Query side (x, y, _)) = Query side (x, y, Wild)

    -- A query without a wildcard uses the equality of the whole base, which ignores a label.
    exactly :: (Query -> Query) -> Query -> Query
    exactly without query@(Query _ (x, y, z))
        | any isWildcard [x, y, z] = query
        | otherwise                = without query
