{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}

module WholeLookup (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Hashable (Hashable(..))
import qualified Data.Vector.Strict as V
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)
import System.Mem (performMajorGC)
import Text.Printf (printf)

import ExchangeAlgebra.Algebra.Base.Representation (Hat(..))
import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import ExchangeAlgebra.Algebra.Element.Representation
    (Element(..), ElementKey(..), HasElementKeys(..), Wild(..))
#ifdef EA_COUNT_OWNERS
import OwnerHeap (Root(..), census)
#endif

-- Expose two concrete coordinates without admitting the tuple-column layout.
data Basis = Basis !(Wild Int) !(Wild Int) | ThirdCoordinate !Int
    deriving (Eq, Ord, Show)

instance Hashable Basis where
    hashWithSalt salt (Basis group identifier) = salt `hashWithSalt` group `hashWithSalt` identifier
    hashWithSalt salt (ThirdCoordinate coordinate) = hashWithSalt salt coordinate

instance Element Basis where
    wildcard = Basis Wild Wild
    haveWildcard (Basis group identifier) = haveWildcard group || haveWildcard identifier
    haveWildcard ThirdCoordinate{} = True
    ignoreWildcard old (Basis Wild Wild) = old
    ignoreWildcard (Basis oldGroup oldId) (Basis newGroup newId) =
        Basis (ignoreWildcard oldGroup newGroup) (ignoreWildcard oldId newId)
    ignoreWildcard _ query = query

instance HasElementKeys Basis where
    toElementKeys (Basis group identifier) = [ElementKey group, ElementKey identifier]
    toElementKeys (ThirdCoordinate coordinate) =
        [ElementKey (Wild :: Wild Int), ElementKey (Wild :: Wild Int), ElementKey (Exactly coordinate)]

rowCount, groupCount :: Int
rowCount = 100000
groupCount = 1000

type Batch = C.Batch Double Basis

makeBatch :: Int -> Batch
makeBatch n = fst (C.buildBatch Nothing (row 0) (rest 1))
  where
    row i = V.singleton (Not, Basis (Exactly (i `rem` groupCount)) (Exactly i), fromIntegral (i + 1))
    rest i
        | i == n = C.End ()
        | otherwise = C.Row Nothing (row i) (rest (i + 1))

{-# NOINLINE select #-}
select :: Basis -> Batch -> Double
select q = C.foldSelected [(Not, q)] (+) 0 (\acc _ _ subtotal -> acc + subtotal) 0

partial :: Int -> Basis
partial group = Basis (Exactly group) Wild

allRowsAmount :: Double
allRowsAmount = fromIntegral rowCount * fromIntegral (rowCount + 1) / 2

firstGroupAmount :: Double
firstGroupAmount = rows * (2 + (rows - 1) * fromIntegral groupCount) / 2
  where
    rows = fromIntegral (rowCount `quot` groupCount)

check :: String -> Double -> Double -> IO ()
check stage expected actual = unless (expected == actual) $
    die (stage ++ " returned " ++ show actual ++ " instead of " ++ show expected)

{-# NOINLINE selectAll #-}
selectAll :: Int -> Batch -> Double
selectAll start batch = go start groupCount 0
  where
    go !_ 0 !total = total
    go !group !remaining !total = go next (remaining - 1) (total + select (partial group) batch)
      where
        next = if group + 1 == groupCount then 0 else group + 1

timing :: Batch -> IO ()
timing batch = do
    performMajorGC
    coldStart <- getMonotonicTimeNSec
    first <- evaluate (select (partial 0) batch)
    coldEnd <- getMonotonicTimeNSec
    check "cold partial query" firstGroupAmount first
    performMajorGC
    firstSweepStart <- getMonotonicTimeNSec
    allGroups <- evaluate (selectAll 0 batch)
    firstSweepEnd <- getMonotonicTimeNSec
    check "first sweep of partial queries" allRowsAmount allGroups
    performMajorGC
    warmStart <- getMonotonicTimeNSec
    repeated <- evaluate (selectAll 1 batch)
    warmEnd <- getMonotonicTimeNSec
    check "repeat sweep of partial queries" allRowsAmount repeated
    printf "timing rows %d cold_ns %d sweep_queries %d first_sweep_ns %d repeat_sweep_ns %d\n"
        rowCount (coldEnd - coldStart) groupCount (firstSweepEnd - firstSweepStart) (warmEnd - warmStart)

#ifdef EA_COUNT_OWNERS
owners :: Batch -> IO ()
owners batch = do
    -- Exact selection demands the row index. The all-wildcard query demands
    -- the group codes by scanning rows without using the component directory.
    check "exact primer" 1 (C.foldExact (Basis (Exactly 0) (Exactly 0)) (\acc _ amount -> acc + amount) 0 batch)
    check "all-wildcard primer" allRowsAmount (select wildcard batch)
    before <- snapshot "before"
    -- The query's third coordinate is absent from every stored basis. This
    -- evaluates the distinct-basis map (if used) and an empty directory.
    check "absent coordinate" 0 (select (ThirdCoordinate 0) batch)
    empty <- snapshot "empty_directory"
    check "first partial query" firstGroupAmount (select (partial 0) batch)
    first <- snapshot "first"
    -- The directory's (++) lists can shrink as each group's spine is forced.
    check "all partial queries" allRowsAmount (selectAll 0 batch)
    allGroups <- snapshot "all"
    check "repeat partial queries" allRowsAmount (selectAll 1 batch)
    repeated <- snapshot "repeated"
    unless (allGroups == repeated) (die "The retained heap changed after repeating all partial queries")
    printf "owners rows %d groups %d before_bytes %d empty_directory_bytes %d first_bytes %d all_bytes %d repeated_bytes %d\n"
        rowCount groupCount before empty first allGroups repeated
    printf "deltas distinct_and_empty_bytes %d directory_first_bytes %d directory_all_bytes %d\n"
        (empty - before) (first - empty) (allGroups - empty)
  where
    snapshot stage = do
        performMajorGC
        census 1 stage (Root "bar" batch : C.ownerFields False Root batch)
#endif

main :: IO ()
main = do
    mode <- getArgs
    let batch = makeBatch rowCount
    unless (C.batchSize batch == rowCount) (die "Wrong batch size")
    case mode of
        ["timing"] -> timing batch
#ifdef EA_COUNT_OWNERS
        ["owners"] -> owners batch
#endif
        _ -> die "Usage: WholeLookup timing|owners +RTS -N1 -T"
