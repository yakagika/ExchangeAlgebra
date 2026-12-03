{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE CPP #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Measure cumulative singleton additions followed by an exact signed balance query.
module ExactUpdate (main) where

import Control.Exception (evaluate)
import Control.Monad (unless)
import Data.Hashable (Hashable)
import Data.Int (Int64)
import Data.List (foldl')
import Data.Word (Word64)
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
import GHC.Conc (getAllocationCounter)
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

-- | Whether to prepare the exact query path before the first addition.
data IndexPreparation = Cold | Prepared

-- | Monotonic nanoseconds and bytes allocated by the measurement thread.
data Operation = Operation !Word64 !Int64

-- | Measurements for the addition and the following query, in that order.
data UpdateSample = UpdateSample !Operation !Operation

-- | Measure an action that forces its result before returning.
measure :: IO a -> IO (a, Operation)
measure action = do
    start  <- getMonotonicTimeNSec
    before <- getAllocationCounter
    result <- action
    after  <- getAllocationCounter
    end    <- getMonotonicTimeNSec
    pure (result, Operation (end - start) (before - after))

-- | Combine the measurements from successive calls.
plusOperation :: Operation -> Operation -> Operation
plusOperation (Operation ns bytes) (Operation ns' bytes') = Operation (ns + ns') (bytes + bytes')

-- | Read the signed balance of the concrete company basis.
readBalance :: Int -> Ledger -> MoneyDouble
readBalance company ledger =
    EA.balanceBy [Not :< key] [Hat :< key] ledger
  where
    key = basis company

-- | Force the updated ledger root before starting the query.
updateAndRead :: (Ledger -> Ledger -> Ledger) -> Int -> Ledger
              -> IO (Ledger, MoneyDouble, UpdateSample)
updateAndRead join company ledger = do
    (updated, addition) <- measure $ evaluate (join ledger (posting company))
    (balance, query) <- measure $ evaluate (readBalance company updated)
    pure (updated, balance, UpdateSample addition query)

-- | Print the sum of the operation times and the separate allocation counts.
printSample :: String -> UpdateSample -> IO ()
printSample phase (UpdateSample (Operation addNs addBytes) (Operation queryNs queryBytes)) = do
    printf "%s_ns %d\n" phase (addNs + queryNs)
    printf "%s_add_bytes %d\n" phase addBytes
    printf "%s_query_bytes %d\n" phase queryBytes

-- | Measure the first update, then total the remaining updates and validate the balances.
run :: Int -> Int -> Int -> (Ledger -> Ledger -> Ledger) -> Bool -> IndexPreparation -> IO ()
run rows batches repetitions join existing preparation = do
    let ledger = buildLedger batches rows
    evaluate (forceLedger ledger)
#ifdef COLUMNAR
    unless (columnarCounts ledger == (rows, rows)) $
        die "Initial ledger postings did not all enter columnar storage"
#endif

    case preparation of
        Cold -> pure ()
        Prepared -> do
            -- Even for a missing key, every compatible batch must look up the
            -- concrete company. The result checks the unmodified ledger.
            (balance, Operation ns bytes) <- measure $ evaluate (readBalance (company 0) ledger)
            unless (balance == if existing then ledgerAmount (company 0) else 0) $
                die ("Unexpected preparation balance: " ++ show balance)
            printf "prepare_ns %d\n" ns
            printf "prepare_query_bytes %d\n" bytes

    (afterFirst, firstBalance, first) <- updateAndRead join (company 0) ledger
    let zero = Operation 0 0
    (checksum, warm) <- warmLoop 1 afterFirst firstBalance zero zero

    unless (checksum == expected) $
        die ("Unexpected exact balance checksum: " ++ show checksum)
    printSample "first" first
    printSample "warm" warm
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

    warmLoop :: Int -> Ledger -> MoneyDouble -> Operation -> Operation
             -> IO (MoneyDouble, UpdateSample)
    warmLoop !step !ledger !checksum !added !queried
        | step == repetitions = pure (checksum, UpdateSample added queried)
        | otherwise = do
            (updated, balance, UpdateSample addition query) <- updateAndRead join (company step) ledger
            warmLoop (step + 1) updated (checksum + balance)
                (plusOperation added addition) (plusOperation queried query)

main :: IO ()
main = do
    arguments <- getArgs
    case withPreparation arguments of
        [size, chunks, updates, direction, key, preparation]
            | Just rows <- readMaybe size
            , Just batches <- readMaybe chunks
            , Just repetitions <- readMaybe updates
            , Just join <- lookup direction [("prepend", flip (.+)), ("append", (.+))]
            , Just existing <- lookup key [("existing", True), ("new", False)]
            , Just index <- lookup preparation [("cold", Cold), ("prepared", Prepared)]
            , batches > 0
            , rows `quot` batches >= 2
            , repetitions >= 2
            , repetitions <= rows -> run rows batches repetitions join existing index
        _ -> die "Usage: ExactUpdate <rows> <chunks> <updates> prepend|append existing|new [cold|prepared]"
  where
    withPreparation args@[_, _, _, _, _] = args ++ ["cold"]
    withPreparation args = args
