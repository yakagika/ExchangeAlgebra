{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Write exact ledger and simulation results for comparison across RTS settings.
module Main (main) where

import Control.Monad (forM, unless)
import Data.Binary (Binary, encode)
import qualified Data.ByteString.Builder as Builder
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.HashMap.Strict as HashMap
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Hashable (Hashable(hashWithSalt))
import Data.IORef (modifyIORef', newIORef, readIORef)
import Data.List (sortOn)
import qualified Data.Map.Strict as Map
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)
import System.Environment (getArgs)
import System.Exit (die)
import System.IO (IOMode(WriteMode), withBinaryFile)

import ContractEconomy ( ContractEconomy
                       , Input
                       , closedInput
                       , firmSeries
                       , openInput )
import ExecutionBits (boundaryBits, observationBits)
import TreeCommitModel ( Amounts(Rounded)
                       , Schedule(AllStages)
                       , TreeModel
                       , fixture )
import ExchangeAlgebra.Accounting.Account
    (AccountTitles(Cash, PrepaidExpenses, RentExpense, RetainedEarnings, Sales))
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass, Exchange(decL, decR))
import ExchangeAlgebra.Accounting.Transfer
    (TransferShare(Relabel, Portion), (.->), (|%), mkTransferTable, transferEntries, transferEntriesBy)
import ExchangeAlgebra.Algebra.Base
    (BaseClass, CountUnit(Dollar, Yen), Element(wildcard), Hat(Hat, Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core ( Alg((:@))
                                    , Redundant((.+), (.*), (.^), bar, norm)
                                    , (.@)
                                    , balanceMapBy
                                    , foldEntries
                                    , postFromNetBy
                                    , unionsMerge
                                    , fromList
                                    , mapBasePart
                                    , sigma
                                    , toList
                                    )
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , Posting
                                       , entry
                                       , posted )
import ExchangeAlgebra.Algebra.Value (HatVal, MoneyDecimal)
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Journal.Transfer.Rule as Carry
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(KeepAll, CarryoverEvery))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import qualified ExchangeAlgebra.Simulation.Model as Model
import ExchangeAlgebra.Simulation.Record (Val)
import ExchangeAlgebra.Simulation.Template.Trade.Contract (ContractBase)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountBase)
import ExchangeAlgebra.Simulation.Types ( Term
                                        , mkWindowLength
                                        , singleTermWindow
                                        , toTerm )

data Owner = Owner !Int
    deriving stock (Eq, Ord, Show, Generic)
    deriving anyclass (Binary, Hashable)

instance Element Owner where
    wildcard = Owner 0

instance BaseClass Owner

type Key = (AccountTitles, Owner, CountUnit)
type Ledger v = Alg v (HatBase Key)
type Result = (String, Bytes.ByteString)

instance ExBaseClass (HatBase Key)

-- Supply a distinct argument for every posting, even when the owner is equal.
{-# NOINLINE freshOwner #-}
freshOwner :: Int -> Owner
freshOwner index = Owner (index `mod` 4)

sharedOwner :: Int -> Owner
sharedOwner index = owners !! (index `mod` 4)

owners :: [Owner]
owners = map Owner [0 .. 3]

posting :: HatVal v => (Int -> Owner) -> (Integer -> v) -> Int -> Ledger v
posting owner value index = value units .@ (side :< (title, owner index, unit))
  where
    -- These first terms have a common base and exercise rounding and cancellation.
    (units, side, title, unit) = case index of
        0 -> (2 ^ (53 :: Int), Not, Sales, Yen)
        4 -> (1, Not, Sales, Yen)
        8 -> (1, Not, Sales, Yen)
        1 -> (7, Not, Cash, Yen)
        5 -> (7, Hat, Cash, Yen)
        _ -> (fromIntegral (1 + index `mod` 11),
              if even (index `div` 4) then Not else Hat,
              if index `mod` 3 == 0 then Sales else RentExpense,
              if index `mod` 5 == 0 then Dollar else Yen)

chunksOf :: Int -> [a] -> [[a]]
chunksOf _ [] = []
chunksOf size items = first : chunksOf size rest
  where
    (first, rest) = splitAt size items

constructions :: HatVal v => Int -> [(String, [Ledger v] -> Ledger v)]
constructions size =
    [ ("sigma", pack)
    , ("from-list", fromList)
    ] <> [construction | size <= 500, construction <- joined]
  where
    pack items = sigma items id
    blocks = map pack . chunksOf (size `div` 3)
    joined = [ ("left", foldl' (.+) mempty . blocks)
             , ("right", foldr (.+) mempty . blocks) ]

-- Keep the encounter order and multiplicity within each base and side.
ledgerBits :: (HatVal v, Binary bits) => (v -> bits) -> Ledger v -> Bytes.ByteString
ledgerBits bits ledger = encode (Map.toAscList (fmap reverse reversed))
  where
    reversed = foldl' add Map.empty (toList ledger)
    add groups (value :@ (side :< key)) =
        Map.insertWith (++) (key, fromEnum side) [bits value] groups
    add _ _ = error "toList returned a non-singleton"

journalResults :: (HatVal v, Binary bits)
               => (v -> bits) -> String -> Journal.Journal Int v (HatBase Key) -> [Result]
journalResults bits name journal =
    [ (name, journalBits journal)
    , (name <> "-norm", encode (bits (norm journal)))
    , (name <> "-bar", journalBits (bar journal))
    ]
  where
    journalBits book = encode
        [ (note, ledgerBits bits ledger)
        | (note, ledger) <- sortOn fst (HashMap.toList (Journal.toMap book))
        ]

checked :: Show err => String -> Either err value -> value
checked label = either (error . ((label <> ": ") <>) . show) id

ledgerResults :: (HatVal v, Binary bits)
              => (v -> bits) -> Int -> ([Ledger v] -> Ledger v) -> [Ledger v] -> [Result]
ledgerResults bits size build entries =
    [ ("entries", observe ledger)
    , ("norm", encode (bits (norm ledger)))
    , ("bar", observe (bar ledger))
    , ("hat", observe ((.^) ledger))
    , ("scale", observe (3 .* ledger))
    , ("debit", observe (decL ledger))
    , ("credit", observe (decR ledger))
    , ("relabel", transfer Relabel Sales RetainedEarnings)
    , ("portion", transfer (Portion 1 2) RentExpense PrepaidExpenses)
    , ("closing", observe (checked "closing" (closingEntries ledger)))
    ] <> [result | size == 500, result <- columnarResults]
      <> journalResults bits "journal-1" (ledger Journal..| (1 :: Int))
      <> journalResults bits "journal-300" manyNotes
  where
    ledger = build entries
    observe = ledgerBits bits
    changeUnit (title, owner, unit) = (title, owner, if unit == Yen then Dollar else Yen)
    byOwner = balanceMapBy (\(_, owner, _) -> Just owner) ledger
    columnarResults =
        [ ("balance-map", encode (Map.toAscList (fmap bits byOwner)))
        , ("map-base", observe (mapBasePart changeUnit ledger))
        ]
    transfer share source target =
        let key title = (title, wildcard, wildcard)
            table = checked "transfer table" (mkTransferTable [key source .-> key target |% share])
        in observe (checked "transfer" (transferEntries table ledger))
    -- Cycle short inputs so all 300 notes have entries, then distribute rows in order.
    noteRows = take (max 300 (length entries)) (cycle entries)
    noteCount = length noteRows
    (rowsPerNote, extra) = noteCount `quotRem` 300
    offsets = [note * rowsPerNote + min note extra | note <- [0 .. 300]]
    lengths = zipWith (-) (drop 1 offsets) offsets
    manyNotes = Journal.fromList
        [build rows Journal..| note | (note, rows) <- zip [1 ..] (splitNotes lengths noteRows)]
    splitNotes [] _ = []
    splitNotes (count:rest) rows = first : splitNotes rest remaining
      where
        (first, remaining) = splitAt count rows

compareResults :: String -> [Result] -> [Result] -> IO ()
compareResults context expected actual =
    unless (expected == actual) $ do
        let same = takeWhile (uncurry (==)) (zip expected actual)
            firstDifference = case drop (length same) expected of
                (name, _):_ -> name
                [] -> "case count"
        die (context <> " differs at " <> firstDifference)

-- Sharing may change the representation. It must preserve the public order
-- and every byte, including the results of cancellation.
wholeBaseCases :: IO [Result]
wholeBaseCases = do
    let results owner =
            let items = [fromIntegral (i + 1) .@ (side i :< owner i) | i <- [0 .. 999 :: Int]]
                total = sigma items id :: Alg Double (HatBase Owner)
            in [ ("whole-list", encode (toList total))
               , ("whole-binary", encode total)
               , ("whole-norm", encode (castDoubleToWord64 (norm total)))
               , ("whole-bar", encode (toList (bar total))) ]
        side i = if even (i `div` 4) then Not else Hat
        shared = results sharedOwner
        fresh = results freshOwner
    compareResults "whole base" shared fresh
    pure (shared <> [("fresh-" <> name, payload) | (name, payload) <- fresh])

ledgerCases :: (HatVal v, Binary bits)
            => String -> (Integer -> v) -> (v -> bits) -> IO [Result]
ledgerCases valueName value bits = fmap concat $ sequence
    [ do
        let label = valueName <> "-" <> show size <> "-" <> construction
            results owner =
                ledgerResults bits size build (map (posting owner value) [0 .. size - 1])
            shared = results sharedOwner
            fresh = results freshOwner
            named sharing = map (\(name, bytes) -> (label <> "-" <> sharing <> "-" <> name, bytes))
        compareResults label shared fresh
        pure (named "shared" shared <> named "fresh" fresh)
    | size <- [20000, 500, 9, 8]
    , (construction, build) <- constructions size
    ]

-- | Ignore the tag for identity but include it in the wire format.
data Mark = Mark Int Int
    deriving stock (Show, Generic)
    deriving anyclass Binary

instance Eq Mark where
    Mark a _ == Mark b _ = a == b

instance Ord Mark where
    compare (Mark a _) (Mark b _) = compare a b

instance Hashable Mark where
    hashWithSalt salt (Mark a _) = hashWithSalt salt (a == 0)

instance Element Mark where
    wildcard = Mark 0 0

-- | Both elements retain tags that distinguish equal keys in the encoded output.
type MarkedBase = HatBase (Mark, Mark)

instance Partition MarkedBase where
    type PartKey MarkedBase = Mark
    partKey _ = fst
    type Group MarkedBase = Mark
    groupOf _ = id

-- | Observe equal keys through their tags, including operations that read bucket order.
-- In traversal order, a base's last posting supplies its carried key, and a projected
-- key's first posting supplies the key of its side totals. The carry note acts like the
-- sum of its postings in ascending base order. These checks pin the current behavior;
-- the choice among equal keys and the bucket order are not public guarantees.
carryCases :: [Result]
carryCases = concatMap observe inputs
  where
    key :: Int -> (Mark, Mark)
    key number = (Mark 1 number, Mark number 0)

    term :: Double -> (Mark, Mark) -> Alg Double MarkedBase
    term value coordinates = value .@ (Not :< coordinates)

    tagged :: Int -> Alg Double MarkedBase
    tagged number = term 1 (Mark 1 number, Mark 1 number)

    table :: [Int] -> Alg Double MarkedBase
    table numbers = unionsMerge [term (fromIntegral n) (key n) | n <- numbers]

    canceling :: (Mark, Mark) -> Alg Double MarkedBase
    canceling coordinates = unionsMerge [tagged 86, term 2 coordinates, 2 .@ (Hat :< coordinates)]

    twoNotes :: Alg Double MarkedBase
             -> Alg Double MarkedBase
             -> Journal.Journal Int Double MarkedBase
    twoNotes one two = (one Journal..| 1) <> (two Journal..| 2)

    inputs :: [(String, Journal.Journal Int Double MarkedBase)]
    inputs =
        [ ("two", table [1, 4] Journal..| 1)
        , ("three", table [7, 4, 1] Journal..| 1)
        , ("one", term 1 (key 4) Journal..| 1)
        , ("single", twoNotes (tagged 10) (tagged 20))
        ] ++ concat
        [ [ (name <> "-last", twoNotes (tagged 88) other)
          , (name <> "-first", twoNotes other (tagged 88))
          ]
        | (name, other) <-
            [ ("mixed", unionsMerge [tagged 86, term 2 (key 4), term 3 (key 7)])
            -- The canceled base shares the other base's hash, then has its own.
            , ("canceled", canceling (key 4))
            , ("canceled-apart", canceling wildcard)
            , ("separate", tagged 86 .+ term 2 wildcard)
            ]
        ]

    readOrder :: Alg Double MarkedBase -> [(MarkedBase, Double)]
    readOrder = reverse . foldEntries (\xs v k -> (k, v) : xs) []

    repost :: Alg Double MarkedBase -> Alg Double MarkedBase
    repost = postFromNetBy (\(_ :< (k, _)) -> Just k) (\k v -> term v (k, Mark 1 0))

    observed :: Alg Double MarkedBase -> Bytes.ByteString
    observed entries = encode
        ( entries
        , readOrder repeated
        , balanceMapBy (Just . fst) entries
        , repost entries
        , readOrder extended
        )
      where
        repeated :: Alg Double MarkedBase
        repeated = sigma [1, 2 :: Int] (const entries)

        extended :: Alg Double MarkedBase
        extended = (entries .+ term 1 (key 1)) .+ sigma [1..10] (term 1 . key)

    signed :: Hat -> Double -> Double
    signed Hat = negate
    signed _   = id

    splitSides :: Hat -> Double -> (Double, Double)
    splitSides Hat value = (0, value)
    splitSides _   value = (value, 0)

    observe :: (String, Journal.Journal Int Double MarkedBase) -> [Result]
    observe (name, book) =
        [("sides-" <> name, totals id), ("owners-" <> name, totals fst)] ++
        [ (prefix <> name, carried result)
        | (prefix, carry) <- [("before-", Carry.carryBefore), ("entries-", Carry.carryEntries)]
        , let result :: Journal.Journal Int Double MarkedBase
              result = checked "carry" (carry (const True) 9 book)
        ]
      where
        -- The encoded key chosen among equal ones, and its Not and Hat sums. The amounts
        -- are small integers, so these sums are exact.
        sums :: forall k. (Ord k, Binary k)
             => (Bytes.ByteString -> Bytes.ByteString -> Bytes.ByteString)
             -> ((Mark, Mark) -> k)
             -> Map.Map k (Bytes.ByteString, (Double, Double))
        sums choose project = Map.fromListWith
            (\(new, (n, h)) (old, (n', h')) -> (choose new old, (n + n', h + h')))
            [ (projected, (encode projected, splitSides side v))
            | ledger <- HashMap.elems (Journal.toMap book)
            , (side :< coordinates, v) <- readOrder ledger
            , let projected :: k
                  projected = project coordinates
            ]

        -- Invariant: the projected side totals must match the exact sums and key tags.
        totals :: forall k. (Ord k, Binary k) => ((Mark, Mark) -> k) -> Bytes.ByteString
        totals project
            | actual /= expected = error (name <> ": wrong key or amount in the side totals")
            | otherwise          = encode (Map.map sideBits result)
          where
            result :: Map.Map k Carry.SideTotals
            result = checked "sides" (Carry.sideTotalsBy project book)

            actual :: Map.Map k (Bytes.ByteString, Bytes.ByteString)
            actual = Map.mapWithKey (\k v -> (encode k, sideBits v)) result

            expected :: Map.Map k (Bytes.ByteString, Bytes.ByteString)
            expected = Map.map (fmap bits) (sums (\_ old -> old) project)

            sideBits :: Carry.SideTotals -> Bytes.ByteString
            sideBits v = bits (Carry.notTotal v, Carry.hatTotal v)

            -- Side totals promise a positive zero, which '==' does not check.
            bits :: (Double, Double) -> Bytes.ByteString
            bits (n, h) = encode (castDoubleToWord64 n, castDoubleToWord64 h)

        -- Invariant: every input has a nonzero net under carry note 9.
        carried :: Journal.Journal Int Double MarkedBase -> Bytes.ByteString
        carried result
            | actual /= expected                   =
                error (name <> ": wrong key or amount in the carry note")
            | observed entries /= observed rebuilt =
                error (name <> ": the carry note differs from the ascending sum of its postings")
            | otherwise                            = encode result <> observed entries
          where
            entries :: Alg Double MarkedBase
            entries = case HashMap.lookup 9 (Journal.toMap result) of
                Nothing   -> error (name <> ": missing carry note 9")
                Just note -> note

            terms :: [(MarkedBase, Double)]
            terms = sortOn (\(_ :< k, _) -> k) (readOrder entries)

            actual :: [(Bytes.ByteString, Double)]
            actual = [(encode k, signed side v) | (side :< k, v) <- terms]

            expected :: [(Bytes.ByteString, Double)]
            expected = [(k, n - h) | (k, (n, h)) <- Map.elems (sums const id), n /= h]

            rebuilt :: Alg Double MarkedBase
            rebuilt = mconcat [v .@ k | (k, v) <- terms]

-- | Encode the journal and all four indexes, including zero balances and stored tags.
-- Use the same collision and rounding cases as the tagged posting prefix test.
indexedCases :: [Result]
indexedCases =
    treeCases ++ concat
        [ ("indexed-prefix-" <> show i, encode book) :
          [ ("indexed-carry-" <> show (i, cut, dest, closing), encode result)
          | cut <- [1, 2, 3]
          , dest <- [1, 2, 3]
          , (closing, carry) <- [(False, Indexed.carryBefore), (True, Indexed.carryBeforeClosing)]
          , let result :: Indexed.Ledger Int MarkedBase
                result = checked "indexed carry" (carry (< cut) dest book)
          ]
        | (i, book) <- zip [0 :: Int ..] (scanl apply Indexed.emptyLedger rows)
        ]
  where
    -- Keep different tags on equal keys across groups and across the entrance.
    treeCases :: [Result]
    treeCases =
        [ ("indexed-tree-" <> show (groups, prefix), encode result)
        | groups <- [2, 3, length postings]
        , prefix <- [0, 2]
        , let entrance :: Indexed.Ledger Int MarkedBase
              entrance = foldl' apply Indexed.emptyLedger (take prefix rows)

              result :: Indexed.Ledger Int MarkedBase
              result = Indexed.postGroups groups 1 postings entrance
        ]

    postings :: [Posting Double MarkedBase]
    postings =
        [ term NotSide (2 ^ (53 :: Int)) a
        , term NotSide 1 (Mark 1 30, Mark 1 31)
        , term HatSide 2 b
        , term NotSide 1 (Mark 1 40, Mark 1 41)
        , term NotSide 3 c
        , term NotSide 1 (Mark 1 50, Mark 1 51)
        , term HatSide 1 (Mark 2 60, Mark 1 61)
        ]

    a :: (Mark, Mark)
    a = (Mark 1 10, Mark 1 11)

    b :: (Mark, Mark)
    b = (Mark 1 10, Mark 2 12)

    c :: (Mark, Mark)
    c = (Mark 2 20, Mark 1 21)

    term :: PostSide -> Double -> (Mark, Mark) -> Posting Double MarkedBase
    term side value = entry side
                    $ checked "entry"
                    $ posted value

    rows :: [(Int, Posting Double MarkedBase)]
    rows =
        [ (1, foldMap (\v -> term NotSide v a) [2 ^ (53 :: Int), 1, 1])
        , (1, term HatSide 3 (Mark 1 90, Mark 1 91)
           <> term NotSide 5 b
           <> term NotSide 4 c
           <> term HatSide 2 (fst c, wildcard))
        , (2, term HatSide 5 b <> term HatSide 0.1 c)
        , (2, term HatSide 0.2 c)
        , (1, mempty)
        , (2, term NotSide 0 (fst a, wildcard))
        ]

    apply :: Indexed.Ledger Int MarkedBase
          -> (Int, Posting Double MarkedBase)
          -> Indexed.Ledger Int MarkedBase
    apply book (n, items) = Indexed.post n items book

-- | Encode whole runs of the contract economy and the fixed-tree fixture.
simulationResults :: forall m. ( Eval.Sig m
                               , Binary (Model.ObsEnvT m)
                               , Model.CommonT m ~ ()
                               , Binary (Model.RecordT m Val)
                               , Model.TermT m ~ Term
                               , Model.BaseT m ~ AccountBase
                               , Model.CBaseT m ~ ContractBase )
                  => Model.Model m
                  -> LedgerPolicy
                  -> (Model.Model m -> Model.Model m)
                  -> [Result]
simulationResults model retention evaluation =
    [ ("observations", encode (map observationBits (reverse snapshots)))
    , ("boundary", boundaryBits final)
    ]
  where
    configured :: Model.Model m
    configured = Model.withRetention retention (evaluation model)

    spec :: Eval.Spec m
    spec = checked "spec" (Model.specOf configured)

    run :: Eval.Run Term
    run = Eval.Run (toTerm 0, toTerm 3) 1729
    (snapshots, final) = checked "run"
                       $ Eval.runAll spec run (flip (:)) []

-- | Run both contract economies with the default and the tree commit under each retention policy.
simulationCases :: IO [Result]
simulationCases = fmap concat $ forM inputs $ \(name, input) ->
    fmap concat $ forM policies $ \(policy, retention) -> do
        let label :: String
            label = name <> "-" <> policy

            sequential :: [Result]
            sequential = simulationResults input retention id

            parallel :: [Result]
            parallel = simulationResults input retention chunked

            chunked :: Model.Model ContractEconomy -> Model.Model ContractEconomy
            chunked = Model.withParallel (Eval.ParChunk 1)

            named :: String -> [Result] -> [Result]
            named strategy cases =
                [(label <> "-" <> strategy <> "-" <> part, bytes) | (part, bytes) <- cases]
        compareResults label sequential parallel
        pure (named "sequential" sequential <> named "par-chunk" parallel)
  where
    inputs :: [(String, Model.Model ContractEconomy)]
    inputs = concatMap versions [("closed", closedInput), ("open", openInput)]

    versions :: (String, Input) -> [(String, Model.Model ContractEconomy)]
    versions (name, input) =
        [ (name, model), (name <> "-tree", Model.withTreeCommit model) ]
      where
        model :: Model.Model ContractEconomy
        model = checked "model" (Model.mkModel @ContractEconomy input)

-- | The retention policies of the contract economies.
policies :: [(String, LedgerPolicy)]
policies = [("keep-all", KeepAll), ("carryover", CarryoverEvery interval singleTermWindow)]
  where
    interval = checked "carryover interval" (mkWindowLength 2)

-- | Encode the rows that 'Model.streamModelWith' hands to its sink for both contract economies
-- under each retention policy. Before writing them, compare them with the rows that
-- 'Model.runModelWith' returns, with sequential and with parallel evaluation.
rowCases :: IO [Result]
rowCases = fmap concat $ forM [("closed", closedInput), ("open", openInput)] $ \(name, input) ->
    forM policies $ \(policy, retention) -> do
        let label :: String
            label = "rows-" <> name <> "-" <> policy

            changed :: Model.Model ContractEconomy -> Model.Model ContractEconomy
            changed = Model.withRetention retention

            collected :: (Model.Model ContractEconomy -> Model.Model ContractEconomy) -> Result
            collected evaluation = (label, rowBits (Model.reportRows report))
              where
                report = checked label
                       $ Model.runModelWith (evaluation . changed) input run firmSeries
        chunks  <- newIORef []
        outcome <- Model.streamModelWith changed input run firmSeries Model.RowsOnly $ \chunk ->
            modifyIORef' chunks (Model.chunkRows chunk :)
        streamed <- checked label outcome `seq` concat . reverse <$> readIORef chunks
        let result :: Result
            result = (label, rowBits streamed)
        compareResults (label <> " collected") [result] [collected id]
        compareResults (label <> " in parallel") [result] [collected Model.withParallelAgents]
        pure result
  where
    run :: Eval.Run Term
    run = Eval.Run (toTerm 0, toTerm 3) 1729

    rowBits :: [Model.Obs ContractEconomy] -> Bytes.ByteString
    rowBits rows = encode [ ( show (Model.obsWhen row, Model.obsAgent row)
                            , Model.obsTerm row
                            , Model.obsName row
                            , castDoubleToWord64 (Model.obsValue row) )
                          | row <- rows ]

-- | Compare the sequential evaluation with the automatic parallel evaluation before writing either
-- result to the GC probe. The model has more agents than either setting has groups.
treeSimulationCases :: IO [Result]
treeSimulationCases = do
    let model :: Model.Model TreeModel
        model = Model.withTreeCommit (fixture 300 Rounded AllStages)

        sequential :: [Result]
        sequential = simulationResults model KeepAll id

        parallel :: [Result]
        parallel = simulationResults model KeepAll Model.withParallelAgents

    compareResults "tree fixture" sequential parallel
    pure $ [("tree-serial-" <> name, payload) | (name, payload) <- sequential]
        <> [("tree-parallel-" <> name, payload) | (name, payload) <- parallel]

-- | Compare shared and fresh elements across a late split in two varying columns.
splitCases :: IO [Result]
splitCases = do
    let shared = build sharedOwner
        fresh  = build freshOwner
    unless (map fst differences == [257] && map snd differences == [True])
        (die "expected the last row to differ in both owner and amount")
    compareResults "split rows" shared fresh
    pure shared
  where
    inputs owner = [(i, owner i, owner (other i), amount i, amount (other i)) | i <- [1 .. 257]]
    other i | i == 257  = i + 1
            | otherwise = i
    amount i = fromIntegral i / 10 :: Double
    differences = [(i, x /= y && a /= b) | (i, x, y, a, b) <- inputs sharedOwner, x /= y || a /= b]
    build owner =
        [ ("split-entries", ledgerBits castDoubleToWord64 result)
        , ("split-order", encode (toList result))
        , ("split-binary", encode result)
        ]
      where
        result = sigma (inputs owner) $ \(_, x, y, a, b) ->
            a .@ (Not :< (Cash, x, Yen))
            .+ b .@ (Hat :< (Cash, y, Yen))

-- | Print case names and byte counts, or write each full payload to the given file.
-- Keep the complete order within each note, including the hundreds of
-- postings to one destination. Only the note keys are sorted.
transferCases :: IO [Result]
transferCases = do
    let notes = sortOn fst (HashMap.toList (Journal.toMap result))
    unless (map fst notes == [7, 8] && all ((== 2 * length keys) . length . toList . snd) notes)
        (die "expected one cancellation and one destination posting per owner")
    let observed = [(n, map bits (toList a)) | (n, a) <- notes]
    unless (observed == [(n, map bits (toList (expected n))) | n <- [7, 8]])
        (die "transfer changed the posting order or amount")
    pure [("transfer-order", encode observed)]
  where
    keys = [0 .. 384]
    target = (RetainedEarnings, Owner 1, Yen)
    rules = checked "transfer table" (mkTransferTable [(Sales, wildcard, Yen) .-> target |% Relabel])
    book = mconcat [Journal.sigmaOn n keys (postingFor n) | n <- [7, 8 :: Int]]
    amountFor n i = fromIntegral (n + i) / 10 :: Double
    postingFor n i = amountFor n i .@ Not :< (Sales, Owner i, Yen)
    expected n = fromList (concat
        [ [amountFor n i .@ Hat :< (Sales, Owner i, Yen), amountFor n i .@ Not :< target]
        | i <- keys ])
    result = checked "journal transfer" (transferEntriesBy id rules book)
    bits (amount :@ key) = (castDoubleToWord64 amount, key)
    bits _ = error "toList returned a non-singleton"

main :: IO ()
main = do
    args <- getArgs
    doubles    <- ledgerCases "double" fromInteger castDoubleToWord64
    decimals   <- ledgerCases "decimal" fromInteger (id @MoneyDecimal)
    opaque     <- wholeBaseCases
    simulation <- simulationCases
    rows       <- rowCases
    tree       <- treeSimulationCases
    split      <- splitCases
    transfers  <- transferCases
    let note n = fromList [fromIntegral (n + i) .@ Not :< (Cash, Owner i, Yen)
                          | i <- [1..128]] Journal..| n
        settled = Journal.toAlg (bar (Journal.fromList (map note [1..4]))) :: Ledger Double
    unless (length (toList settled) == 128) (die "expected 128 distinct residuals")
    let results = [("map-notes-bar", encode (toList settled))]
               <> carryCases <> indexedCases <> transfers <> split
               <> doubles <> decimals <> opaque <> simulation <> rows <> tree
    case args of
        [] -> mapM_ (\(name, bytes) -> putStrLn (name <> " " <> show (Bytes.length bytes))) results
        [path] -> withBinaryFile path WriteMode $ \handle ->
            mapM_ (\(name, bytes) ->
                Builder.hPutBuilder handle
                    (Builder.string8 name <> Builder.char8 ' ' <>
                     Builder.lazyByteStringHex bytes <> Builder.char8 '\n')) results
        _ -> die "usage: simulation-gc-bits [output-file]"
