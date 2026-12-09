{-# LANGUAGE BangPatterns #-}
module HashLookup (main) where

import Control.Exception (evaluate)
import Control.Monad (replicateM, replicateM_, unless)
import Data.Bits ((.&.), shiftL, shiftR)
import Data.Hashable (Hashable(..))
import qualified Data.IntMap.Strict as IM
import Data.List (foldl', sort)
import Data.Time (Day(..), TimeOfDay(..))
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

-- Distinct full hashes keep the reference HashMap's exact lookup meaningful.
newtype Key = Key Int deriving (Eq, Ord, Show)
instance Element Key where wildcard = Key (-1)
instance Hashable Key where
    hash (Key x) = x
    hashWithSalt s (Key x) = hashWithSalt s x

-- On this 64-bit target, the inverse odd multiplier makes the product i*8192.
-- Its high 13 bits and the input's low 13 bits are both zero for these sizes.
keyAt :: String -> Int -> Key
keyAt "one-bin" i = Key (fromIntegral ((fromIntegral i `shiftL` 13) * 0xf1de83e19937733d :: Word64))
keyAt "stride" i = Key (i `shiftL` 13)
keyAt "uniform" i = Key i
keyAt name _ = error ("unknown distribution " ++ name)

bucketCounts :: (Int -> Int) -> [Int] -> (Int, Int)
bucketCounts bucket hashes = (IM.size counts, maximum counts)
  where counts = foldl' (\acc h -> IM.insertWith (+) (bucket h) 1 acc) IM.empty hashes

low, mixed :: Int -> Int
low h = h .&. 8191
mixed h = fromIntegral ((fromIntegral h * 0x9e3779b97f4a7c15 :: Word64) `shiftR` 51)

distribution :: Hashable a => String -> [a] -> IO ()
distribution label values = putStrLn (unwords [label, show (length values),
    show (bucketCounts low hashes), show (bucketCounts mixed hashes)])
  where hashes = map hash values

-- Use different hits, each with a distinct known amount, in every sweep.
{-# NOINLINE lookupAmount #-}
lookupAmount :: C.Batch Double (Key, CountUnit) -> Key -> Double
lookupAmount batch k = C.foldExact (k, Yen) (\s _ v -> s + v) 0 batch

timing :: String -> Int -> IO ()
timing name n = do
    let key = keyAt name
        input = EA.sigma [0..n-1] (\i -> fromIntegral (i+1) .@ Not :< (key i,Yen))
        hashes = [hash (key i) | i <- [0..n-1]]
        repetitions = if name == "one-bin" then 48 else 4096
    distribution name (map key [0..n-1])
    unless (name /= "one-bin" || all (\h -> low h == 0 && mixed h == 0) hashes)
        (fail "single-bucket fixture")
    case Core.columnarBatches input of
        [batch] | C.batchSize batch == n -> do
            warm <- evaluate (lookupAmount batch (key 0))
            unless (warm == 1) (fail "failed first hit")
            performMajorGC
            let sweep !j
                    | j == repetitions = pure ()
                    | otherwise = do
                        let i = (j * 65537 + 1) `rem` n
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
            let samples = [fromIntegral ns / fromIntegral queries :: Double | ns <- elapsed]
            printf "%s %d %d %.1f ns/query %s\n" name n queries (sort samples !! 2) (show samples)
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
        [name,rows] | read rows `elem` [100000,1000000] -> timing name (read rows)
        _ -> fail "use distribution or uniform|stride|one-bin 100000|1000000"
