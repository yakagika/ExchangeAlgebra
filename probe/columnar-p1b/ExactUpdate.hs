{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Measure cumulative singleton additions followed by an exact signed balance query.
module ExactUpdate (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Hashable (Hashable)
import Data.List (foldl')
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra
    ( BaseClass
    , CountUnit(..)
    , Element(..)
    , Hat(..)
    , HatBase(..)
    , (.+)
    , (.@)
    )
import qualified ExchangeAlgebra.Algebra as EA
#ifdef COLUMNAR
import ExchangeAlgebra.Algebra.Core.Representation (columnarCounts)
#endif
import ExchangeAlgebra.Algebra.Value (MoneyDouble(..))
import GHC.Clock (getMonotonicTimeNSec)
import System.Environment (getArgs)
import System.Exit (die)
import Text.Printf (printf)
import Text.Read (readMaybe)

newtype Company = Company Int
    deriving newtype (Eq, Ord, Show, Hashable)

type Basis = (AccountTitles, Company, Company, CountUnit)
type Ledger = EA.Alg MoneyDouble (HatBase Basis)

instance Element Company where
    wildcard = Company (-1)

instance BaseClass Company

basis :: Int -> Basis
basis company = (Products, identifier, identifier, Amount)
  where
    identifier = Company company

posting :: Int -> Ledger
posting company = 1 .@ Not :< basis company

ledgerAmount :: Int -> MoneyDouble
ledgerAmount company = fromIntegral (1 + company `rem` 127)

-- | Divide the rows among separate calls to sigma, covering each basis once.
buildLedger :: Int -> Int -> Ledger
buildLedger batches rows = foldl' (.+) EA.Zero
    [ EA.sigma [first .. lastRow] initialPosting
    | batch <- [0 .. batches - 1]
    , let first   = batch * rows `quot` batches
    , let lastRow = (batch + 1) * rows `quot` batches - 1
    ]
  where
    initialPosting :: Int -> Ledger
    initialPosting company = ledgerAmount company .@ Not :< basis company

forceLedger :: Ledger -> ()
forceLedger = EA.foldEntries touch ()
  where
    touch :: () -> MoneyDouble -> HatBase Basis -> ()
    touch () (MoneyDouble amount) (side :< (account, owner, company, unit)) =
        amount `seq` side `seq` account `seq` owner `seq` company `seq` unit `seq` ()

updateAndRead :: (Ledger -> Ledger -> Ledger) -> Int -> Ledger -> (Ledger, MoneyDouble)
updateAndRead join company ledger =
    let !updated = join ledger (posting company)
        key = basis company
        !balance = EA.balanceBy [Not :< key] [Hat :< key] updated
    in (updated, balance)

run :: Int -> Int -> Int -> (Ledger -> Ledger -> Ledger) -> Bool -> IO ()
run rows batches repetitions join existing = do
    let ledger = buildLedger batches rows
    evaluate (forceLedger ledger)
#ifdef COLUMNAR
    unless (columnarCounts ledger == (rows, rows)) $
        die "Initial ledger postings did not all enter columnar storage"
#endif

    start <- getMonotonicTimeNSec
    (afterFirst, firstBalance) <- evaluate (updateAndRead join (company 0) ledger)
    firstEnd <- getMonotonicTimeNSec
    checksum <- evaluate (warmLoop 1 afterFirst firstBalance)
    warmEnd <- getMonotonicTimeNSec

    unless (checksum == expected) $
        die ("Unexpected exact balance checksum: " ++ show checksum)
    printf "first_ns %d\n" (firstEnd - start)
    printf "warm_ns %d\n" (warmEnd - firstEnd)
    printf "warm_operations %d\n" (repetitions - 1)
  where
    company :: Int -> Int
    company step
        | existing = step * rows `quot` repetitions
        | otherwise = rows + step

    expected :: MoneyDouble
    expected
        | existing = fromIntegral repetitions + sum (map (ledgerAmount . company) steps)
        | otherwise = fromIntegral repetitions
      where
        steps = [0 .. repetitions - 1]

    warmLoop :: Int -> Ledger -> MoneyDouble -> MoneyDouble
    warmLoop !step !ledger !checksum
        | step == repetitions = checksum
        | otherwise =
            let (updated, balance) = updateAndRead join (company step) ledger
            in warmLoop (step + 1) updated (checksum + balance)

main :: IO ()
main = do
    arguments <- getArgs
    case arguments of
        [size, chunks, updates, direction, key]
            | Just rows <- readMaybe size
            , Just batches <- readMaybe chunks
            , Just repetitions <- readMaybe updates
            , Just join <- lookup direction [("prepend", flip (.+)), ("append", (.+))]
            , Just existing <- lookup key [("existing", True), ("new", False)]
            , batches > 0
            , rows `quot` batches >= 2
            , repetitions >= 2
            , repetitions <= rows -> run rows batches repetitions join existing
        _ -> die "Usage: ExactUpdate <rows> <chunks> <updates> prepend|append existing|new"
