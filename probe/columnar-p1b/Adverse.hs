{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE MagicHash #-}

-- | Fresh-process construction and persistence probes. "Counts" is a separate run.
module Main (main) where

import Control.DeepSeq (NFData, rnf)
import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Bits (shiftR, testBit, xor)
import Data.Hashable (Hashable)
import Data.List (foldl')
import Data.Word (Word64)
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra
    (BaseClass, CountUnit(..), Element(..), Hat(..), HatBase(..), (.@), (.+))
import qualified ExchangeAlgebra.Algebra as EA
#ifdef COLUMNAR
import ExchangeAlgebra.Algebra.Core.Representation (columnarCounts)
#endif
import ExchangeAlgebra.Algebra.Value (MoneyDouble(..))
import GHC.Clock (getMonotonicTimeNSec)
import GHC.Conc (getAllocationCounter)
import GHC.Exts (keepAlive#)
import GHC.IO (IO(..))
import GHC.Stats (GCDetails(gcdetails_live_bytes), RTSStats(gc), getRTSStats, getRTSStatsEnabled)
import System.Environment (getArgs)
import System.Exit (die)
import System.Mem (performMajorGC)
import Text.Printf (printf)
import Text.Read (readMaybe)

newtype Company = Company Int
    deriving newtype (Eq, Ord, Show, Hashable, NFData)

instance Element Company where
    wildcard = Company (-1)

instance BaseClass Company

type Ledger = EA.Alg MoneyDouble (HatBase (AccountTitles, Company, Company, CountUnit))

type Row = Int -> Ledger

-- | Six purchase postings share the quantity and cash value for each row.
-- The last-split input varies the yen amounts and the recording company of
-- the buyer's yen postings only in its final row.
purchaseRow :: Bool -> Bool -> Bool -> Bool -> Row
purchaseRow self zero separate split row =
       quantity     .@ Not :< (Products,  seller,   buyer,    Amount)
    .+ cashValue 2  .@ Hat :< (Cash,      wildcard, cashBuyer, Yen)
    .+ tradeValue 3 .@ Not :< (Purchases, wildcard, cashBuyer, Yen)
    .+ cashValue 4  .@ Not :< (Cash,      wildcard, seller,   Yen)
    .+ tradeValue 5 .@ Not :< (Sales,     wildcard, seller,   Yen)
    .+ value 6      .@ Hat :< (Products,  seller,   seller,   Amount)
  where
    buyer = Company (row `quot` 10)
    cashBuyer
        | split = Company (row `quot` 10 + 1)
        | otherwise = buyer
    seller
        | self = buyer
        | otherwise = Company (row `quot` 10 + row `rem` 10 + 1)
    amount = MoneyDouble (fromIntegral (1 + (31 * row) `rem` 2048))
    quantity = value 1
    value position
        | separate = separateValue row position
        | otherwise = amount
    cashValue position
        | split = MoneyDouble (2 + 2 * fromIntegral ((31 * row) `rem` 2048))
        | otherwise = value position
    tradeValue position
        | zero && row `rem` 10 == 0 = 0
        | otherwise = cashValue position

-- Each posting calls this with its own position. The result is numerically the
-- same for every position, but no shared value is passed into the call.
{-# NOINLINE separateValue #-}
separateValue :: Int -> Int -> MoneyDouble
separateValue row position =
    MoneyDouble (fromIntegral (1 + (31 * row + 2048 * position) `rem` 2048))

-- | Up to eight postings, with varying sides, quantities, accounts and bases.
irregular :: Row
irregular row = foldl' (\acc position -> acc .+ posting position) EA.Zero [0 .. width - 1]
  where
    shape = scramble (fromIntegral row)
    width = 1 + fromIntegral (shape `rem` 8)
    posting :: Int -> Ledger
    posting position = value .@ side :< (account, owner, company, unit)
      where
        seed = scramble (fromIntegral (8 * row + position + 1))
        choose shift bound = fromIntegral ((seed `shiftR` shift) `rem` bound)
        value = MoneyDouble (fromIntegral (1 + choose 0 2048 :: Int))
        side
            | testBit shape (position + 3) = Hat
            | otherwise = Not
        account = case choose 12 4 :: Int of
            0 -> Cash
            1 -> Products
            2 -> Purchases
            _ -> Sales
        owner = Company (choose 16 16384)
        company = Company (choose 32 16384)
        unit
            | testBit seed 48 = Yen
            | otherwise = Amount

scramble :: Word64 -> Word64
scramble i =
    let a = (i + 0x9e3779b97f4a7c15)
        b = (a `xor` (a `shiftR` 30)) * 0xbf58476d1ce4e5b9
        c = (b `xor` (b `shiftR` 27)) * 0x94d049bb133111eb
    in c `xor` (c `shiftR` 31)

cashPair :: Row
cashPair row =
       value .@ Hat :< (Cash, wildcard, Company row, Yen)
    .+ value .@ Not :< (Cash, wildcard, Company (row + 1), Yen)
  where
    value = separateValue row 1

cashTrade :: Row
cashTrade row =
       amount .@ Hat :< (Cash,      wildcard, buyer,  Yen)
    .+ amount .@ Not :< (Purchases, wildcard, buyer,  Yen)
    .+ amount .@ Not :< (Cash,      wildcard, seller, Yen)
    .+ amount .@ Not :< (Sales,     wildcard, seller, Yen)
  where
    buyer  = Company row
    seller = Company (row + 1)
    amount = separateValue row 1

regular :: Row
regular = purchaseRow False False False False

shapeRow :: String -> Int -> Maybe Row
shapeRow name count = case name of
    "irregular"       -> Just irregular
    "mixed"           -> Just mixed
    "first-exception" -> Just (\row -> if row == 0 then irregular row else regular row)
    "last-split"      -> Just (\row -> purchaseRow False False False (row == count - 1) row)
    "alternating"     -> Just (\row -> if even row then cashPair row else regular row)
    "self-trade"      -> Just (purchaseRow True False False False)
    "zero-terms"      -> Just (purchaseRow False True False False)
    "unshared"        -> Just (purchaseRow False False True False)
    _                 -> Nothing
  where
    mixed row = case row `rem` 3 of
        0 -> cashPair row
        1 -> regular row
        _ -> cashTrade row

withAlive :: a -> IO b -> IO b
withAlive owned (IO action) = IO (\state -> keepAlive# owned state action)

liveBytes :: IO Integer
liveBytes = do
    performMajorGC
    toInteger . gcdetails_live_bytes . gc <$> getRTSStats

measure :: IO a -> IO (a, Word64, Integer)
measure action = do
    start <- getMonotonicTimeNSec
    before <- getAllocationCounter
    result <- action
    after <- getAllocationCounter
    end <- getMonotonicTimeNSec
    pure (result, end - start, toInteger before - toInteger after)

forcePostings :: Ledger -> ()
forcePostings = EA.foldEntries touch ()
  where
    touch () (MoneyDouble value) (side :< (account, owner, company, unit)) =
        value `seq` side `seq` account `seq` owner `seq` company `seq` unit `seq` ()

shapeProbe :: Int -> Row -> IO ()
shapeProbe size row = do
    before <- liveBytes
    (result, ns, allocated) <- measure $ do
        let built = EA.sigma [0 .. size - 1] row
        evaluate (forcePostings built)
        pure built
    after <- withAlive result liveBytes
    printSample ns allocated (after - before)

shapeCounts :: Int -> Row -> IO ()
shapeCounts size row = do
    let result = EA.sigma [0 .. size - 1] row
#ifdef COLUMNAR
        (columnar, total) = columnarCounts result
#else
        columnar = 0 :: Int
        total = EA.foldEntries (\ !count _ _ -> count + 1) (0 :: Int) result
#endif
    printf "counts %d %d\n" columnar total

largeLedger :: Int -> Ledger
largeLedger size = EA.sigma [0 .. size - 1] regular

-- | The adjustment shares cash bases with the parent and varies by ordinal.
adjustment :: Hat -> Row
adjustment side row =
    separateValue row 1 .@ side :< (Cash, wildcard, Company (row `quot` 10), Yen)

addEach :: (Ledger -> Ledger -> Ledger) -> Hat -> Int -> Ledger -> Ledger
addEach combine side size parent = foldl' add parent [0 .. size - 1]
  where
    add ledger row = combine ledger (adjustment side row)

updateResult :: String -> Int -> Ledger -> Ledger -> Ledger
updateResult kind count parent small = case kind of
    "prepend"     -> addEach (flip (.+)) Not count parent
    "append"      -> addEach (.+) Not count parent
    "large-small" -> parent .+ small
    "small-large" -> small .+ parent
    _             -> parent

isJoin :: String -> Bool
isJoin kind = kind == "large-small" || kind == "small-large"

simpleUpdate :: String -> Int -> IO ()
simpleUpdate kind count = do
    let parent = largeLedger count
        small
            | isJoin kind = EA.sigma [0 .. smallRows - 1] regular
            | otherwise = EA.Zero
        postings = 6 * count + if isJoin kind then 6 * smallRows else count
    evaluate (rnf (parent, small))
    before <- withAlive (parent, small) liveBytes
    (result, ns, allocated) <- measure $ evaluate (updateResult kind count parent small)
    after <- withAlive result liveBytes
    printSample ns allocated after
    printf "before_live_bytes %d\n" before
    printf "postings %d\n" postings
  where
    smallRows = 10 :: Int

-- The caller holds only the two children after this frame returns.
{-# NOINLINE forkFromParent #-}
forkFromParent :: Int -> IO ((Ledger, Ledger), Word64, Integer, Integer, Integer)
forkFromParent count = do
    let parent = largeLedger count
    evaluate (rnf parent)
    before <- withAlive parent liveBytes
    ((left, right), ns, allocated) <- measure $ do
        left  <- evaluate (addEach (flip (.+)) Not count parent)
        right <- evaluate (addEach (.+) Hat count parent)
        pure (left, right)
    together <- withAlive (parent, left, right) liveBytes
    pure ((left, right), ns, allocated, before, together)

forkProbe :: Int -> IO ()
forkProbe count = do
    (children, ns, allocated, before, together) <- forkFromParent count
    after <- withAlive children liveBytes
    printSample ns allocated after
    printf "before_live_bytes %d\n" before
    printf "with_parent_live_bytes %d\n" together
    printf "postings %d\n" (2 * (6 * count + count))

printSample :: Word64 -> Integer -> Integer -> IO ()
printSample ns allocated live = do
    printf "elapsed_ns %d\n" ns
    printf "allocated_bytes %d\n" allocated
    printf "live_bytes %d\n" live

main :: IO ()
main = do
    args <- getArgs
    enabled <- getRTSStatsEnabled
    unless enabled (die "Enable RTS statistics with +RTS -T")
    case args of
        [kind, size, "--counts"]
            | Just count <- readMaybe size, count > 0
            , Just row <- shapeRow kind count -> shapeCounts count row
        [kind, size]
            | Just count <- readMaybe size, count > 0
            , Just row <- shapeRow kind count -> shapeProbe count row
            | Just count <- readMaybe size, count > 0, kind == "fork" -> forkProbe count
            | Just count <- readMaybe size, count > 0
            , kind `elem` ["prepend", "append", "large-small", "small-large"] ->
                simpleUpdate kind count
        _ -> die "Usage: Adverse CASE COUNT [--counts] +RTS -N1 -T"
