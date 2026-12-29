{-# LANGUAGE DeriveGeneric #-}

-- | Costs of the public operations of "ExchangeAlgebra.Algebra.Element" and
-- "ExchangeAlgebra.Algebra.Base", one pass over distinct ledger bases per iteration.
--
-- Library code for any base type calls these operations through class dictionaries. The measured
-- functions are therefore polymorphic and opaque. The @special@ cases measure loops compiled for
-- one known base type, which is how 'projNetNorm' matches when its caller fixes the type.
-- @special-fill@ and @special-keys@ also start from bases without sides.
module ElementBench (elementBenchmarks) where

import Control.DeepSeq (NFData, force)
import Control.Exception (evaluate)
import Criterion.Main ( Benchmark
                      , bench
                      , bgroup
                      , env
                      , whnf )
import qualified Data.Foldable as Foldable

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra ( Alg
                               , fromList
                               , projNetNorm
                               , (.@) )
import ExchangeAlgebra.Algebra.Base ( CountUnit(Amount, Yen)
                                    , Element(..)
                                    , ElementKey
                                    , Generic
                                    , HasElementKeys(toElementKeys)
                                    , Hashable(hash)
                                    , Hat(..)
                                    , HatBase((:<))
                                    , HatBaseClass(..)
                                    , elementKeyIsWildcard )
import ExchangeAlgebra.Algebra.Element (matchesQuery)

------------------------------------------------------------------
-- * Bases
------------------------------------------------------------------

-- | A traded good, with minus one as the wildcard.
newtype Good = Good Int
    deriving (Eq, Ord, Show, Generic)

-- | The holder of an account, with minus one as the wildcard.
newtype Owner = Owner Int
    deriving (Eq, Ord, Show, Generic)

instance Hashable Good

instance Hashable Owner

instance NFData Good

instance NFData Owner

instance Element Good where
    wildcard = Good (-1)

instance Element Owner where
    wildcard = Owner (-1)

-- | The base part of one ledger entry: title, good, owner, and unit.
type Key = (AccountTitles, Good, Owner, CountUnit)

-- | The numbers of titles, goods, and owners. Every combination occurs with two units.
type LedgerShape = (Int, Int, Int)

-- | The shape with 1024 bases.
middleShape :: LedgerShape
middleShape = (4, 16, 8)

-- | Distinct bases of the given shape. The first good is the wildcard: ledgers store it where a
-- component does not apply.
ledgerBases :: LedgerShape -> [HatBase Key]
ledgerBases (titles, goods, owners) =
    [ postedSide good owner :< (title, Good good, Owner owner, unit)
    | title <- take titles [ Cash
                           , Deposits
                           , Products
                           , Sales
                           , RawMaterials
                           , Purchases
                           , SalesCost
                           , AccountsReceivable
                           ]
    , good <- [-1 .. goods - 2]
    , owner <- [0 .. owners - 1]
    , unit <- [Yen, Amount]
    ]

-- | Alternate the side over goods and owners.
postedSide :: Int -> Int -> Hat
postedSide good owner
    | even (good + owner) = Not
    | otherwise           = Hat

-- | A query that names only the title and the unit.
partial :: HatBase Key
partial = HatNot :< (Sales, wildcard, wildcard, Yen)

-- | A query that names only the owner.
ownerQuery :: HatBase Key
ownerQuery = HatNot :< (wildcard, wildcard, Owner 3, wildcard)

-- | A query that names everything but the good.
accountQuery :: HatBase Key
accountQuery = HatNot :< (Sales, wildcard, Owner 3, Yen)

-- | A transfer target that names only the title.
target :: HatBase Key
target = HatNot :< (Cash, wildcard, wildcard, wildcard)

------------------------------------------------------------------
-- * Loops over any base type
------------------------------------------------------------------

-- | Count the entries that a query selects.
{-# OPAQUE countMatches #-}
countMatches :: HatBaseClass b => b -> [b] -> Int
countMatches query = length . filter (matchesQuery query)

-- | Count the entries that match a query built from the entry itself.
{-# OPAQUE countFreshMatches #-}
countFreshMatches :: HatBaseClass b => (b -> b) -> [b] -> Int
countFreshMatches query = length . filter (\entry -> matchesQuery (query entry) entry)

-- | Count the base parts that a query selects.
{-# OPAQUE countPartMatches #-}
countPartMatches :: Element a => a -> [a] -> Int
countPartMatches query = length . filter (matchesQuery query)

-- | Fill the wildcards of a target from each entry, and hash the resulting base part.
{-# OPAQUE hashFilled #-}
hashFilled :: HatBaseClass b => b -> [b] -> Int
hashFilled pattern' =
    Foldable.foldl' (\total source -> total + hash (base (ignoreWildcard source pattern'))) 0

-- | Decompose each base part, and count the components that are wildcards.
{-# OPAQUE countWildcardKeys #-}
countWildcardKeys :: HatBaseClass b => [b] -> Int
countWildcardKeys =
    Foldable.foldl' (\total b -> total + wildcardCount (toElementKeys (base b))) 0

-- | The number of components that are wildcards.
wildcardCount :: [ElementKey] -> Int
wildcardCount = length . filter elementKeyIsWildcard

-- | Count the bases that contain a wildcard.
{-# OPAQUE countPartial #-}
countPartial :: HatBaseClass b => [b] -> Int
countPartial = length . filter haveWildcard

-- | Hash each base part.
{-# OPAQUE sumHashes #-}
sumHashes :: HatBaseClass b => [b] -> Int
sumHashes = Foldable.foldl' (\total b -> total + hash (base b)) 0

-- | Compare neighbors for equality.
{-# OPAQUE countEqualNeighbors #-}
countEqualNeighbors :: HatBaseClass b => [b] -> Int
countEqualNeighbors bases = length (filter id (zipWith (==) bases (drop 1 bases)))

-- | Compare neighbors in the order of bases.
{-# OPAQUE countAscending #-}
countAscending :: HatBaseClass b => [b] -> Int
countAscending bases = length (filter (== LT) (zipWith compare bases (drop 1 bases)))

-- | Reverse the side of each base, and read the side of a rebuilt base.
{-# OPAQUE countSides #-}
countSides :: HatBaseClass b => [b] -> Int
countSides = length . filter (\b -> isHat (revHat b) == isNot (merge Not (base b) `asTypeOf` b))

-- | One pass of each loop above, except the queries built for each entry and on base parts.
{-# OPAQUE allOperations #-}
allOperations :: HatBaseClass b => b -> b -> [b] -> Int
allOperations query pattern' bases =
    countMatches query bases
        + hashFilled pattern' bases
        + countWildcardKeys bases
        + countPartial bases
        + sumHashes bases
        + countEqualNeighbors bases
        + countAscending bases
        + countSides bases

------------------------------------------------------------------
-- * Loops compiled for the known base type
------------------------------------------------------------------

-- | 'countMatches' for the known base type.
{-# OPAQUE countKnownMatches #-}
countKnownMatches :: HatBase Key -> [HatBase Key] -> Int
countKnownMatches query = length . filter (matchesQuery query)

-- | 'countPartMatches' for the known base type.
{-# OPAQUE countKnownParts #-}
countKnownParts :: Key -> [Key] -> Int
countKnownParts query = length . filter (matchesQuery query)

-- | 'hashFilled' for the known base type.
{-# OPAQUE hashKnownFilled #-}
hashKnownFilled :: Key -> [Key] -> Int
hashKnownFilled pattern' =
    Foldable.foldl' (\total source -> total + hash (ignoreWildcard source pattern')) 0

-- | 'countWildcardKeys' for the known base type.
{-# OPAQUE countKnownKeys #-}
countKnownKeys :: [Key] -> Int
countKnownKeys =
    Foldable.foldl' (\total b -> total + wildcardCount (toElementKeys b)) 0

------------------------------------------------------------------
-- * Benchmarks
------------------------------------------------------------------

-- | One pass of each operation, and one pass of all of them.
operations :: LedgerShape -> Benchmark
operations shape@(titles, goods, owners) = env (evaluate (force (ledgerBases shape))) $ \bases ->
    bgroup ("N=" ++ show (2 * titles * goods * owners))
        [ bench "all" $ whnf (allOperations partial target) bases
        , bench "match" $ whnf (countMatches partial) bases
        , bench "fill" $ whnf (hashFilled target) bases
        , bench "keys" $ whnf countWildcardKeys bases
        , bench "wild" $ whnf countPartial bases
        , bench "hash" $ whnf sumHashes bases
        , bench "eq" $ whnf countEqualNeighbors bases
        , bench "ord" $ whnf countAscending bases
        , bench "side" $ whnf countSides bases
        ]

-- | Matching with other queries, on base parts, with a query built for each entry, and in loops
-- compiled for the known base type.
queryShapes :: Benchmark
queryShapes = env (evaluate (force (bases, map base bases))) $ \fixture ->
    let (entries, parts) = fixture in
    bgroup "query"
        [ bench "owner" $ whnf (countMatches ownerQuery) entries
        , bench "any" $ whnf (countMatches (wildcard :: HatBase Key)) entries
        , bench "concrete" $ whnf (countMatches (Not :< (Sales, Good 3, Owner 3, Yen))) entries
        , bench "fresh" $ whnf (countFreshMatches sameOwner) entries
        , bench "part" $ whnf (countPartMatches (base partial)) parts
        , bench "part-any" $ whnf (countPartMatches (wildcard :: Key)) parts
        , bench "special-match" $ whnf (countKnownMatches partial) entries
        , bench "special-part" $ whnf (countKnownParts (base partial)) parts
        , bench "special-fill" $ whnf (hashKnownFilled (base target)) parts
        , bench "special-keys" $ whnf countKnownKeys parts
        ]
  where
    bases :: [HatBase Key]
    bases = ledgerBases middleShape

    sameOwner :: HatBase Key -> HatBase Key
    sameOwner (_ :< (_, _, owner, _)) = HatNot :< (Sales, wildcard, owner, Yen)

-- | Queries on an indexed ledger. The index supplies the entries that share one named component.
-- The query keeps all of them, half of them, and one eighth of them.
ledgerQueries :: Benchmark
ledgerQueries = env (evaluate (force ledger)) $ \entries ->
    bgroup "ledger"
        [ bench "owner" $ whnf (projNetNorm [ownerQuery]) entries
        , bench "title-unit" $ whnf (projNetNorm [partial]) entries
        , bench "title-owner-unit" $ whnf (projNetNorm [accountQuery]) entries
        ]
  where
    ledger :: Alg Double (HatBase Key)
    ledger = fromList (map (1 .@) (ledgerBases middleShape))

-- | Every operation at three ledger sizes, further query shapes, and queries on a ledger.
elementBenchmarks :: [Benchmark]
elementBenchmarks =
    [ bgroup "Element" $
        map operations [(4, 4, 2), middleShape, (8, 16, 64)] ++ [queryShapes, ledgerQueries]
    ]
