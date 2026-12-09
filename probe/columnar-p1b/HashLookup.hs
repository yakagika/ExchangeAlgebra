{-# LANGUAGE BangPatterns #-}
module HashLookup (main) where

import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_, unless)
import Data.Bits ((.&.), countLeadingZeros, finiteBitSize, shiftL, shiftR, xor)
import Data.Hashable (Hashable(..))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sort)
import Data.Time (Day(..), TimeOfDay(..))
import qualified Data.Vector.Unboxed as U
import qualified Data.Vector.Unboxed.Mutable as UM
import Data.Word (Word64)
import ExchangeAlgebra.Accounting.Account (AccountTitles)
import ExchangeAlgebra.Algebra (CountUnit(..), Element(..), Hat(..), HatBase(..), (.@))
import qualified ExchangeAlgebra.Algebra as EA
import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import qualified ExchangeAlgebra.Algebra.Core.Representation as Core
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Mem (performMajorGC)
import Text.Printf (printf)
import Text.Read (readMaybe)

-- Distinct full hashes keep the reference HashMap's exact lookup meaningful.
newtype Key = Key Int deriving (Eq, Ord, Show)
instance Element Key where wildcard = Key (-1)
instance Hashable Key where
    hash (Key x) = x
    hashWithSalt s (Key x) = hashWithSalt s x

-- The Gray-coded input changes one upper bit at a time, with zero low bits.
data Keys = Progression !Int | High16 | OneBin deriving Eq

keyAt :: Keys -> Int -> Key
keyAt (Progression step) i = Key (i * step)
keyAt High16 i = Key ((i `xor` (i `shiftR` 1)) `shiftL` 16)
-- Fixed collision input for the historical 8192-bucket multiplier directory.
keyAt OneBin i = Key (fromIntegral ((fromIntegral i `shiftL` 13) * 0xdc56e6f5090b32d9 :: Word64))

inputs :: [(String, Keys)]
inputs = [("uniform", Progression 1), ("stride", Progression 8192),
          ("high16", High16), ("one-bin", OneBin)]
      ++ [("stride-" ++ show k, Progression k) | k <- [64, 4096, 65536, 3, 1000003]]

-- Recover the row ordinal from every full hash. This checks both distinctness
-- and the declared step (including the zero low bits of Gray-coded keys).
verifyKeys :: Keys -> Int -> IO ()
verifyKeys keys n = unless (all valid [0 .. n-1]) (fail "invalid full hash or repeated key")
  where
    valid i = case keys of
        Progression step -> toInteger h == toInteger i * toInteger step
        High16 -> h .&. 65535 == 0 && decode (h `shiftR` 16) == i
        OneBin -> (fromIntegral h * 0x9ddfea08eb382d69 :: Word64) == fromIntegral i `shiftL` 13
      where h = hash (keyAt keys i)
    decode g = foldl' (\x k -> x `xor` (x `shiftR` k)) g [1,2,4,8,16,32]

queryRow :: Int -> Int -> Int
queryRow n j = (j * 65537 + 1) `rem` n

-- Count candidates in the same buckets and the same hit sequence as foldExact.
bucketStats :: Keys -> Int -> Int -> (Int, Double, Int)
bucketStats keys n repetitions = (used, fromIntegral visited / fromIntegral repetitions, U.maximum counts)
  where
    logWidth = finiteBitSize n - 1 - countLeadingZeros n
    bucket i = C.hashBucket (64 - logWidth) (hash (keyAt keys i))
    counts = U.create $ do
        bins <- UM.replicate (1 `shiftL` logWidth) (0 :: Int)
        let count i | i == n = pure bins
                    | otherwise = UM.modify bins (+1) (bucket i) >> count (i+1)
        count 0
    used = U.foldl' (\acc x -> if x > 0 then acc+1 else acc) 0 counts
    visited = sum [counts U.! bucket (queryRow n j) | j <- [0 .. repetitions-1]]

bucketCounts :: (Int -> Int) -> [Int] -> (Int, Int)
bucketCounts bucket hashes = (IM.size counts, maximum counts)
  where counts = foldl' (\acc h -> IM.insertWith (+) (bucket h) 1 acc) IM.empty hashes

low, mixed :: Int -> Int
low h = h .&. 8191
mixed = C.hashBucket 51

distribution :: Hashable a => String -> [a] -> IO ()
distribution label values = putStrLn (unwords [label, show (length values),
    show (bucketCounts low hashes), show (bucketCounts mixed hashes)])
  where hashes = map hash values

-- Use different hits, each with a distinct known amount, in every sweep.
{-# NOINLINE lookupAmount #-}
lookupAmount :: C.Batch Double (Key, CountUnit) -> Key -> Double
lookupAmount batch k = C.foldExact (k, Yen) (\s _ v -> s + v) 0 batch

timing :: String -> Keys -> Int -> IO ()
timing name keys n = do
    let key = keyAt keys
        input = EA.sigma [0..n-1] (\i -> fromIntegral (i+1) .@ Not :< (key i,Yen))
        repetitions = if name == "one-bin" then 48 else 4096
    verifyKeys keys n
    case Core.columnarBatches input of
        [batch] | C.batchSize batch == n -> do
            firstKey <- evaluate (key 0)
            -- The batch is built, and the first query forces its lazy index.
            performMajorGC
            startFirst <- getMonotonicTimeNSec
            first <- evaluate (lookupAmount batch firstKey)
            endFirst <- getMonotonicTimeNSec
            unless (first == 1) (fail "failed first hit")
            performMajorGC
            let sweep !j
                    | j == repetitions = pure ()
                    | otherwise = do
                        let i = queryRow n j
                        amount <- evaluate (lookupAmount batch (key i))
                        unless (amount == fromIntegral (i+1)) (fail "wrong hit")
                        sweep (j+1)
                measure rounds = do
                    start <- getMonotonicTimeNSec
                    replicateM_ rounds (sweep 0)
                    end <- getMonotonicTimeNSec
                    pure (end - start)
                -- Keep even a hot HashMap lookup well above timer resolution.
                calibrate rounds = do
                    elapsed <- measure rounds
                    if elapsed >= 10000000 then pure rounds else calibrate (2 * rounds)
            rounds <- calibrate 1
            let queries = rounds * repetitions
            elapsed <- replicateM 5 (measure rounds)
            let firstMs = fromIntegral (endFirst - startFirst) / 1e6 :: Double
                samples = [fromIntegral ns / fromIntegral queries :: Double | ns <- elapsed]
            let (used, comparisons, longest) = bucketStats keys n repetitions
            printf "%s %d used=%d mean=%.3f max=%d first=%.3f ms warm=%.1f ns/query queries=%d samples=%s\n"
                name n used comparisons longest firstMs (sort samples !! 2) queries (show samples)
        _ -> fail "expected one batch"

main :: IO ()
main = do
    args <- getArgs
    case args of
        ["distribution"] -> do
            distribution "AccountTitles" ([minBound..maxBound] :: [AccountTitles])
            distribution "CountUnit" [Yen .. CountUnit]
            distribution "Company(Int)" [0..99999 :: Int]
            distribution "Company(Int)-stride" [i * 8192 | i <- [0..99999 :: Int]]
            distribution "Wild-Int-stride" [EA.Exactly (i * 8192) | i <- [0..99999 :: Int]]
            distribution "Wild-Day" [EA.Exactly (ModifiedJulianDay i) | i <- [0..99999]]
            distribution "Wild-TimeOfDay" [EA.Exactly (TimeOfDay h m (fromIntegral s)) |
                h <- [0..23], m <- [0..59], s <- [0..59 :: Int]]
        [name,rows] | Just n <- readMaybe rows, Just keys <- lookup name inputs
                    , n `elem` [100000, 1000000, 10000000]
                    , keys /= OneBin || n <= 1000000 -> timing name keys n
        _ -> fail ("use distribution or <input> <rows>, inputs: " ++ unwords (map fst inputs))
