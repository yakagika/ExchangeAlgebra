{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# OPTIONS_GHC -Wall #-}

-- | Check columnar construction, queries, and accounting against map-based results.
module Algebra.ColumnarSpec (runTests, checkReverseIndexes) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, replicateM, unless, when)
import Control.Monad.ST (runST)
import qualified Data.Bifunctor as Bifunctor
import qualified Data.Binary as Binary
import qualified Data.Binary.Get as Get
import Data.Bits (shiftL, shiftR, xor)
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.HashMap.Strict as HashMap
import Data.IORef (IORef, modifyIORef', newIORef, readIORef)
import Data.List (isInfixOf, sort)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Sequence as Seq
import Data.STRef (modifySTRef', newSTRef, readSTRef)
import qualified Data.Text as Text
import qualified Data.Vector.Strict as Vector
import Data.Word (Word64)
import ExchangeAlgebra.Accounting.Account (AccountTitles(..), AccountVocabulary(..), accountSpec)
import ExchangeAlgebra.Accounting.Closing (ClosingError(..), ClosingTargetViolation(..),
                                           closingEntries, closingSide)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Accounting.Transfer (TransferError(InvalidPosting),
                                           TransferJournalError(TransferFailed),
                                           TransferShare(Relabel),
                                           mkTransferTable, transferEntries, transferEntriesBy,
                                           transferEntriesWith,
                                           (.->), (|%))
import ExchangeAlgebra.Algebra (Alg, BaseClass, CountUnit(..), Element(..), ElementKey(..),
                                HasElementKeys(..), Hashable(..), Hat(..), HatBase(..),
                                HatBaseClass, HatVal, (.@), (.+))
import qualified ExchangeAlgebra.Algebra as EA
import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import ExchangeAlgebra.Algebra.Core.Representation (columnarCounts)
import qualified ExchangeAlgebra.Algebra.Core.Representation as Core
import qualified ExchangeAlgebra.Algebra.Internal as I
import ExchangeAlgebra.Algebra.Transfer.Representation (TransferApplyError(..), TransferRule,
                                                        matches)
import ExchangeAlgebra.Algebra.Value (MoneyDecimal, moneyDecimalFromText)
import qualified ExchangeAlgebra.Journal as EJ
import ExchangeAlgebra.Journal.Core.Representation (columnarJournalCounts)
import qualified ExchangeAlgebra.Journal.Core.Representation as JournalCore
import qualified Journal.FusionSpec as Fusion
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import GHC.Generics (Generic)
import Support (assertEqual)
import System.Exit (exitFailure)
import System.IO.Unsafe (unsafePerformIO)
import System.Mem.StableName (makeStableName)
import Test.QuickCheck hiding (label)

-- | The auxiliary label is observable in Show and Binary but ignored by Eq and Ord.
data Tagged = Tagged Int String deriving (Show, Generic)

instance Eq Tagged where
    Tagged key _ == Tagged other _ = key == other

instance Ord Tagged where
    compare (Tagged key _) (Tagged other _) = compare key other

instance Hashable Tagged where
    hashWithSalt salt _ = salt

instance Element Tagged where
    wildcard = Tagged (-1) ""

-- As a whole base this type exposes a searchable field outside its equality key.
instance HasElementKeys Tagged where
    toElementKeys (Tagged _ label) = [ElementKey (Text.pack label)]

instance BaseClass Tagged
instance Binary.Binary Tagged
instance EJ.Note Tagged where
    plank = wildcard

-- | Equal grouping keys expose the label chosen by the native map traversal.
newtype GroupLabel = GroupLabel String

instance Eq GroupLabel where
    _ == _ = True

instance Ord GroupLabel where
    compare _ _ = EQ

type Coordinates = (AccountTitles, Tagged, Int, CountUnit)
type Basis = HatBase Coordinates
type Ledger = Alg Double Basis
type Posting = (Double, Basis)

instance ExBaseClass Basis

-- | Coordinates of this non-tuple do not describe how to reconstruct its identifier.
data LooseBase = LooseBase !Int [Int] deriving (Eq, Ord, Show)

instance Hashable LooseBase where
    hashWithSalt salt (LooseBase key _) = hashWithSalt salt key

instance Element LooseBase where
    wildcard = LooseBase (-1) []

instance BaseClass LooseBase

instance HasElementKeys LooseBase where
    toElementKeys (LooseBase _ axes) = map ElementKey axes

-- Closing can send distinct source keys to one destination with different
-- labels. Hash the entire opaque base to exercise a real collision bucket.
data ClosingKey = ClosingKey !AccountTitles !Tagged
    deriving (Eq, Ord, Show)

instance Hashable ClosingKey where
    hashWithSalt salt _ = salt

instance Element ClosingKey where
    wildcard = ClosingKey wildcard wildcard

instance BaseClass ClosingKey

instance ExBaseClass (HatBase ClosingKey) where
    getAccountTitle (Hat :< ClosingKey Sales (Tagged 2 _)) = Cash
    getAccountTitle (_ :< ClosingKey title _) = title
    setAccountTitle (side :< ClosingKey _ owner) title = side :< ClosingKey title owner

posting :: Double -> Hat -> AccountTitles -> Int -> Posting
posting amount side account key = (amount, side :< (account, Tagged key "", 1, Yen))

row :: [Posting] -> Ledger
row = List.foldl' (\ledger (amount, basis) -> ledger .+ amount .@ basis) I.Zero

-- Force each row through the map-only union, then merge in row order.
mapReference :: [[Posting]] -> Ledger
mapReference = I.unionsMerge . map (I.unionsMerge . map (uncurry (.@)))

-- | Group bases and sides while retaining encounter order inside each group.
grouped :: Ord b => [(v, b)] -> Map.Map b [v]
grouped = Map.map reverse . List.foldl' add Map.empty
  where
    add accum (value, basis) = Map.insertWith (++) basis [value] accum

foldPostings :: (HatVal v, HatBaseClass b) => Alg v b -> [(v, b)]
foldPostings = reverse . EA.foldEntries (\acc value basis -> (value, basis) : acc) []

listPostings :: (HatVal v, HatBaseClass b) => Alg v b -> [(v, b)]
listPostings = map singleton . EA.toList
  where
    singleton (I.Single value basis) = (value, basis)
    singleton _ = error "toList returned a non-singleton member"

labelled :: String -> String
labelled name = "ColumnarSpec " ++ name

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check = assertEqual . labelled

-- Read the original rows before grouping can hide a label or a row boundary.
batchRows :: BaseClass bp => C.Batch v bp -> [[(v, HatBase bp)]]
batchRows = reverse . C.foldRows collectBatchRow []
  where
    collectBatchRow acc _ width term =
        [ (amount, side :< basis) | offset <- [0 .. width - 1]
        , let (side, basis, amount) = term offset ] : acc

{-# NOINLINE freshTag #-}
freshTag :: Int -> Tagged
freshTag i = case i `mod` 4 of
    0 -> Tagged (-1) ""
    k -> Tagged k (show k)

checkWholeLabels :: IO ()
checkWholeLabels = do
    let pool = map freshTag [0..3]
        renamed = Tagged 1 "renamed"
        distinct = [Tagged k (show k) | k <- [1..32]]
        shared = take 96 (cycle pool)
    check "whole distinct hash collisions" (32, 1)
        (length (List.nub distinct), length (List.nub (map hash distinct)))
    check "whole equal keys with different labels" (True, True, True)
        (pool !! 1 == renamed, show (pool !! 1) /= show renamed, pool !! 0 == wildcard)
    forM_ [ ("shared", shared ++ [renamed])
          , ("fresh", map freshTag [0..95] ++ [renamed])
          , ("long collision", concat (replicate 4 distinct)) ] $ \(name, keys) -> do
        let terms = zip [1..] [Not :< k | k <- keys] :: [(Double, HatBase Tagged)]
            result = EA.sigma terms (uncurry (.@))
            raw = concatMap batchRows (Core.columnarBatches result)
            select k = grouped (listPostings (EA.proj [HatNot :< k] result))
            concrete = pool !! 1
        when (name /= "long collision") $
            check (name ++ " first label change on Not") [97 :: Int]
                [i | (i, k) <- zip [1..] keys, k == concrete, show k /= show concrete]
        check (name ++ " whole labels by row") (show (map (:[]) terms)) (show raw)
        check (name ++ " whole values") (grouped terms) (grouped (listPostings result))
        check (name ++ " wildcard") (grouped terms) (select wildcard)
        check (name ++ " concrete excludes wildcard")
            (grouped [(v, b) | (v, b@(_ :< k)) <- terms, k == concrete]) (select concrete)

checkScalarPrefix :: IO ()
checkScalarPrefix = do
    let single :: Int -> [(Double, HatBase AccountTitles)]
        single i = [(fromIntegral i, direction i :< Cash)]
        direction i = if i <= 16 || even i then Not else Hat
        rows = map single [1..16 :: Int] ++ [[]] ++ map single [17..22]
            ++ [[(23, Hat :< Sales), (24, Not :< Cash)], single 25, single 26]
            :: [[(Double, HatBase AccountTitles)]]
        make = foldr ((.+) . uncurry (.@)) EA.Zero
        packed = EA.sigma rows make
        stored = Core.linerFromMap (HashMap.fromList [(Sales, Core.HatOne 0),
                                                      (Deposits, Core.NotOne 27)])
        suffix = [stored, EA.Zero, make (single 28)]
        mixed = EA.sigma (map make rows ++ suffix) id
        terms = concat rows
        legacy = [(27, Not :< Deposits)]
        verify name expected actual reference = do
            check (name ++ " ordered amounts") (grouped expected) (grouped (listPostings actual))
            check (name ++ " norm") (fromRational (sum (map (toRational . fst) expected)))
                (EA.norm actual)
            check (name ++ " global order") (listPostings reference) (listPostings actual)
            check (name ++ " Binary") (Binary.encode reference) (Binary.encode actual)
    check "scalar prefix first Hat and widths" (16, [0,1,1,1,1,1,1,2,1,1])
        (length (takeWhile (\(_, h :< _) -> h == Not) terms), map length (drop 16 rows))
    check "scalar prefix side counts" (21, 5)
        (length [() | (_, Not :< _) <- terms], length [() | (_, Hat :< _) <- terms])
    check "scalar prefix rows after Zero" (filter (not . null) rows)
        (concatMap batchRows (Core.columnarBatches packed))
    verify "scalar prefix" terms packed (Core.sigmaMap rows make)
    check "legacy stored zero" True $ case stored of
        Core.Liner pairs _ -> case HashMap.lookup Sales pairs of
            Just (Core.HatOne 0) -> True
            _ -> False
        _ -> False
    check "legacy omits zero from toList" legacy (listPostings stored)
    check "legacy returns to map" 0 (fst (columnarCounts mixed))
    verify "legacy suffix" (terms ++ legacy ++ single 28) mixed
        (Core.sigmaMap (map make rows ++ suffix) id)

storesBlock :: Ledger -> Bool
storesBlock = (> 0) . fst . columnarCounts

checkRepresentation :: String -> Ledger -> Ledger -> IO ()
checkRepresentation name expected actual = do
    check (name ++ " toList") expectedGroups (grouped (listPostings actual))
    check (name ++ " foldEntries") (grouped (foldPostings expected))
        (grouped (foldPostings actual))
    if Binary.encode expected == Binary.encode actual
        then check (name ++ " Binary.encode") True True
        else do
            let decoded = Binary.decode (Binary.encode actual) :: Ledger
            check (name ++ " Binary.decode preserves base/side order")
                expectedGroups (grouped (listPostings decoded))
    check (name ++ " show") (show expected) (show actual)
    check (name ++ " expected == actual") True (expected == actual)
    check (name ++ " actual == expected") True (actual == expected)
    check (name ++ " Ord") EQ (compare expected actual)
    check (name ++ " norm") (EA.norm expected) (EA.norm actual)
    forM_ selections $ \selection ->
        check (name ++ " proj " ++ show selection)
            (grouped (listPostings (EA.proj selection expected)))
            (grouped (listPostings (EA.proj selection actual)))
    check (name ++ " balanceBy") (EA.balanceBy purchases sales expected)
        (EA.balanceBy purchases sales actual)
  where
    expectedGroups = grouped (listPostings expected)
    purchases = [Not :< (Purchases, wildcard, wildcard, Yen)]
    sales = [Hat :< (Sales, wildcard, wildcard, Yen)]
    selections =
        [ [HatNot :< (Cash, Tagged 1 "", 1, Yen)]
        , [HatNot :< (Cash, wildcard, 1, Yen)]
        , [Not :< wildcard]
        , [HatNot :< wildcard]
        ]

requireRight :: Show err => Either err a -> IO a
requireRight = either (fail . labelled . show) pure

checkAccounting :: [[Posting]] -> IO ()
checkAccounting rows = do
    rules <- requireRight (mkTransferTable
        [ (Sales, wildcard, wildcard, Yen) .-> target |% Relabel
        , (Purchases, wildcard, wildcard, Yen) .-> target |% Relabel
        ])
    let note = 1 :: Int
        expected = mapReference rows
        actual = EA.sigma rows row
        expectedJournal = expected EJ..| note
        actualJournal = EJ.sigmaOn note rows row
        perNote = HashMap.map (grouped . listPostings) . EJ.toMap
    check "sigmaOn note observations" (perNote expectedJournal) (perNote actualJournal)
    oldTransfer <- requireRight (transferEntriesBy id rules expectedJournal)
    newTransfer <- requireRight (transferEntriesBy id rules actualJournal)
    check "nonempty transfer fixture" True (not (HashMap.null (EJ.toMap oldTransfer)))
    check "transferEntriesBy" (perNote oldTransfer) (perNote newTransfer)
    oldClosing <- requireRight (closingEntries expected)
    newClosing <- requireRight (closingEntries actual)
    check "nonempty closing fixture" True (not (null (listPostings oldClosing)))
    check "closingEntries" (grouped (listPostings oldClosing)) (grouped (listPostings newClosing))
  where
    target :: Coordinates
    target = (GrossProfit, wildcard, wildcard, Yen)

leftRows :: [[Posting]]
leftRows =
    [ [posting 7 Not Cash 1, posting 2 Not Cash 2]
    , [posting 8 Not Cash 1, posting 3 Hat Sales 1, posting 0 Not Purchases 2]
    , [posting 9 Not Cash 1]
    , [posting 1 Not Purchases 1, posting 4 Not Cash (-1)]
    ]

rightRows :: [[Posting]]
rightRows =
    [ [posting 11 Hat Cash 1, posting 5 Not Cash 2]
    , [posting 12 Hat Cash 1, posting 6 Not Purchases 1]
    , [posting 13 Not Cash 1, posting 14 Hat Sales 2, posting 0 Hat Cash 3]
    ]

-- | Vary one kind of column at a time around the first growth from eight slots.
checkColumnSplits :: IO ()
checkColumnSplits = do
    forM_ [2, 3] $ \width ->
        forM_ [1, 8, 9, 10, 19, 20] $ \at ->
            forM_ [False, True] $ \changeBase -> do
                let inputs = map (makeRow width at changeBase) [1 .. 19]
                    name   = "split " ++ show (width, at, changeBase)
                    actual = EA.sigma inputs row
                    wanted = Core.sigmaMap inputs row
                    stored = concatMap batchRows (Core.columnarBatches actual)
                    changes :: Eq a => (Posting -> a) -> [Int]
                    changes f = [i | (i, xs) <- zip [1 :: Int ..] inputs,
                                     length (List.nub (map f xs)) > 1]
                    splitOn flag = [at | at <= 19, changeBase == flag]
                check (name ++ " base differences") (splitOn True) (changes coordinate)
                check (name ++ " amount differences") (splitOn False) (changes fst)
                check (name ++ " shape") (replicate width 19)
                    [n | b <- Core.columnarBatches actual, (n, _, _) <- C.residualPositionShapes b]
                check (name ++ " ordered rows") (show inputs) (show stored)
                check (name ++ " toList") (listPostings wanted) (listPostings actual)
                check (name ++ " Binary") (Binary.encode wanted) (Binary.encode actual)
    let entries = concat (map (makeRow 3 9 True) [1 .. 19])
        keys   = [k | (_, Not :< (_, k, _, _)) <- entries]
    check "split fixture has a repeated base on both sides" True
        (any (\xs -> length xs > 1) (grouped entries) &&
         any (\(v, h :< k) -> h == Hat && (v, Not :< k) `elem` entries) entries)
    check "split fixture has a wildcard and colliding elements" True
        (wildcard `elem` keys &&
         any (\k -> k /= wildcard && hash k == hash (wildcard :: Tagged)) keys)
  where
    coordinate (_, _ :< (_, _, k, _)) = k
    makeRow :: Int -> Int -> Bool -> Int -> [Posting]
    makeRow width at changeBase i = map term [0 .. width - 1]
      where
        owner = freshTag i
        side 1 = Hat
        side _ = Not
        offset j | i == at   = j
                 | otherwise = 0
        key j | changeBase = i + offset j
              | otherwise  = i
        value j | changeBase = i
                | otherwise  = i + offset j
        term j = (fromIntegral (value j), side j :< (Cash, owner, key j, Yen))

-- | Observe labels and decimal places before grouping equal keys can hide them.
checkSplitPayloads :: IO ()
checkSplitPayloads = do
    one <- requireRight (moneyDecimalFromText (Text.pack "1.0"))
    two <- requireRight (moneyDecimalFromText (Text.pack "1.00"))
    let inputs = map make [1 .. 17 :: Int]
        make i = [(v, Not :< (Cash, k, i, Yen)), (other, Hat :< (Cash, tag, i, Yen))]
          where
            k = freshTag i
            v | even i    = two
              | otherwise = one
            (tag, other) | i == 17   = (Tagged 1 "changed", two)
                         | otherwise = (k, v)
        pack = foldr ((.+) . uncurry (.@)) EA.Zero
        actual = EA.sigma inputs pack
        stored = concatMap batchRows (Core.columnarBatches actual)
    check "last equal key and amount differ in representation" [17 :: Int]
        [i | (i, [(v, _ :< k), (w, _ :< l)]) <- zip [1..] inputs,
             k == l, v == w, show k /= show l, Binary.encode v /= Binary.encode w]
    check "all split labels and decimal places" (Binary.encode inputs) (Binary.encode stored)
    check "split payload Binary" (Binary.encode (Core.sigmaMap inputs pack)) (Binary.encode actual)

-- | Check the shaped table limit and the generic fallback independently of map traversal.
checkTableLimits :: IO ()
checkTableLimits = do
    forM_ [4, 5] $ \count -> do
        let inputs = take count short ++ [wide] ++ reverse (take count short)
            rows   = map (Vector.fromList . map unpack) inputs
        batch <- case rows of
            first : more -> do
                let rest = foldr (C.Row Nothing) (C.End ()) more
                pure (fst (C.buildBatch Nothing first rest))
            [] -> fail "expected nonempty tables"
        check "four or five distinct short templates" count
            (length (List.nub (map (map (EA.hat . snd)) (take count inputs))))
        check "shaped and generic widths" [8, 9] (List.nub (map length inputs))
        check "only four shaped templates, each visited twice" (replicate 32 2)
            [n | (n, _, _) <- C.residualPositionShapes batch]
        check "generic rows retain their offsets" inputs (batchRows batch)
    forM_ invalid $ \(reason, value, side) -> do
        let bad = [posting value side Cash 1]
            later = [posting 1 HatNot Sales 1]
        result <- try (evaluate (EA.sigma (short ++ [bad, later]) row))
            :: IO (Either ErrorCall Ledger)
        check ("first rejection " ++ reason) True
            (either (isInfixOf reason . displayException) (const False) result)
  where
    unpack (v, h :< k) = (h, k, v)
    short = [map (term k) [1 .. 8] | k <- [1 .. 5]]
    wide  = map (term 1) [1 .. 9]
    term k i = posting (fromIntegral i) (direction k i) Cash i
    direction k i | i == k    = Hat
                  | otherwise = Not
    invalid = [("NegativeValue", -1, Not), ("NonFiniteValue", 1 / 0, Hat),
               ("NonFiniteValue", 0 / 0, Not), ("HatNot side val: -1", -1, HatNot)]

checkConstruction :: IO ()
checkConstruction = do
    check "distinct bases collide" True (first /= second && hash first == hash second)
    check "checked two-term row has no packed postings" False
        (storesBlock (row [posting 1 Not Cash 1, posting 2 Hat Cash 2]))
    check "regular sigma retains a block" True (storesBlock regular)
    check "sigmaOn packs all postings for the note" (32, 32)
        (columnarJournalCounts (EJ.sigmaOn note regularRows row))
    check "regular sigma visits 32 postings" 32 (length (foldPostings regular))
    check "sigmaOn omits the note of a zero result" True $
        HashMap.null (EJ.toMap (EJ.sigmaOn note [[posting 0 Not Cash 1]] row))
    check "sigmaOn keeps a singleton note" [note] $
        HashMap.keys (EJ.toMap (EJ.sigmaOn note [[posting 1 Not Cash 1]] row))
    forM_ cases $ \(name, rows, built) ->
        checkRepresentation name (mapReference rows) built
    checkAccounting both
  where
    (_, first) = posting 1 Not Cash 1
    (_, second) = posting 1 Not Cash 2
    note = 1 :: Int
    regularRows = replicate 16 [posting 1 Not Cash 1, posting 2 Hat Cash 2]
    regular = EA.sigma regularRows row
    both = leftRows ++ rightRows
    left = EA.sigma leftRows row
    right = EA.sigma rightRows row
    leading = [posting 19 Not Cash 1, posting 20 Hat Cash 1]
    trailing = [posting 21 Hat Cash 1, posting 22 Not Cash 1]
    surrounded = List.foldl' (.+) (foldr ((.+) . uncurry (.@)) (left .+ right) leading)
        (map (uncurry (.@)) trailing)
    cases =
        [ ("regular", regularRows, regular)
        , ("varying widths and zeros", both, EA.sigma both row)
        , ("nested sigma", both, EA.sigma [left, right] id)
        , ("two blocks with both sides", both, left .+ right)
        , ("prepend and append to blocks", [leading] ++ both ++ [trailing], surrounded)
        ]

checkCollisionRepresentatives :: IO ()
checkCollisionRepresentatives = do
    check "representative fixture contains four distinct bases with one hash" True
        (length (List.nub bases) == 4 && length (List.nub (map hash bases)) == 1)
    let fixtureLabels = [name | _ :< (_, Tagged _ name, _, _) <- bases]
        bucketKeys = map GroupLabel fixtureLabels
    check "four different labels classify as one equal, order-equivalent bucket"
        (4, True) (length (List.nub fixtureLabels),
            and [k == other && compare k other == EQ | k <- bucketKeys, other <- bucketKeys])
    forM_ arrangements $ \(association, legacy, small) -> do
        let mapBatch = I.unionsMerge [legacy]
            batch = EA.sigma [small] id
            secondMap = I.unionsMerge (map (uncurry I.Single) extensions)
            secondBatch = EA.sigma extensions (uncurry (.@))
            rawUpdates = updates (uncurry I.Single)
            checkedUpdates = updates (uncurry (.@))
            update name apply =
                (name, apply mapBatch rawUpdates, apply batch checkedUpdates)
            cases =
                [ ("Small", legacy, small)
                , ("sigma small row", mapBatch, batch)
                , ("nested sigma", I.unionsMerge [mapBatch], EA.sigma [batch] id)
                , ("sigma existing map row", mapBatch, EA.sigma [legacy] id)
                , update "prepend/append/prepend" prependAppendPrepend
                , update "prepend/append/prepend reversed" (flipUpdates prependAppendPrepend)
                , update "append/prepend/append" appendPrependAppend
                , update "append/prepend/append reversed" (flipUpdates appendPrependAppend)
                , ("first batch then second batch", mapBatch .+ secondMap, batch .+ secondBatch)
                , ("second batch then first batch", secondMap .+ mapBatch, secondBatch .+ batch)
                , ("batch then existing map", mapBatch .+ secondMap, batch .+ secondMap)
                , ("existing map then batch", secondMap .+ mapBatch, secondMap .+ batch)
                ]
        forM_ cases $ \(route, expected, actual) -> do
            check (association ++ " " ++ route ++ " native bucket keys")
                (nativeKeys expected) (nativeKeys actual)
            case (groups expected, groups actual) of
                ([(k, balance)], [(k', balance')]) ->
                    check (association ++ " " ++ route ++ " equivalent group key and balance")
                        (True, EQ, balance) (k == k', compare k k', balance')
                _ -> fail "expected exactly one group in the collision fixture"
  where
    entryA, entryB, entryC, entryD :: Posting
    entryA = (1, Not :< (Cash, Tagged 1 "one",   1, Yen))
    entryB = (2, Not :< (Cash, Tagged 2 "two",   1, Yen))
    entryC = (3, Not :< (Cash, Tagged 3 "three", 1, Yen))
    entryD = (4, Not :< (Cash, Tagged 4 "four",  1, Yen))
    bases = map snd [entryA, entryB, entryC, entryD]
    extensionA, extensionB, extensionC :: Posting
    extensionA = (5, Not :< (Cash, Tagged 5 "five",  1, Yen))
    extensionB = (6, Not :< (Cash, Tagged 6 "six",   1, Yen))
    extensionC = (7, Not :< (Cash, Tagged 7 "seven", 1, Yen))
    extensions = [extensionA, extensionB, extensionC]
    updates build = (build extensionA, build extensionB, build extensionC)
    prependAppendPrepend ledger (first, second, third) = third .+ ((first .+ ledger) .+ second)
    appendPrependAppend ledger (first, second, third) = (second .+ (ledger .+ first)) .+ third
    flipUpdates apply ledger (first, second, third) = apply ledger (third, second, first)
    associations =
        [ ("(((a+b)+c)+d)", \a b c d -> ((a .+ b) .+ c) .+ d)
        , ("((a+(b+c))+d)", \a b c d -> (a .+ (b .+ c)) .+ d)
        , ("((a+b)+(c+d))", \a b c d -> (a .+ b) .+ (c .+ d))
        , ("(a+((b+c)+d))", \a b c d -> a .+ ((b .+ c) .+ d))
        , ("(a+(b+(c+d)))", \a b c d -> a .+ (b .+ (c .+ d)))
        ]
    arrangements =
        [ (name, build (uncurry I.Single), build (uncurry (.@)))
        | (name, combine) <- associations
        , let build singleton = combine
                  (singleton entryA) (singleton entryB) (singleton entryC) (singleton entryD)
        ]
    groups :: Ledger -> [(GroupLabel, Double)]
    groups algebra = Map.toList balances
      where
        balances = EA.balanceMapBy (\(_, Tagged _ name, _, _) -> Just (GroupLabel name)) algebra
    -- Merge one input into an empty accumulator to expose its map representation.
    -- Native traversal leaves each hash collision bucket in its stored order.
    nativeKeys :: Ledger -> [(Int, String)]
    nativeKeys algebra = case I.unionsMerge [algebra] of
        I.Liner entries _ -> reverse (HashMap.foldlWithKey' visit [] entries)
        _ -> error "expected a multi-base representation in the collision fixture"
    visit keys (_, Tagged key name, _, _) _ = (key, name) : keys

checkLinerRows :: IO ()
checkLinerRows = do
    check "Liner rows each contain three colliding bases" True $
        all (\keys -> length keys == 3 && length (List.nub (map hash keys)) == 1) bucketOrders
    check "Liner rows have different collision orders" True $
        length (List.nub bucketOrders) == length rows
    check "Liner rows retain packed postings" True (storesBlock actual)
    check "Liner rows toList" (listPostings expected) (listPostings actual)
    check "Liner rows foldEntries per base and side"
        (grouped (foldPostings expected)) (grouped (foldPostings actual))
    check "Liner rows Binary.encode" (Binary.encode expected) (Binary.encode actual)
    check "Liner rows show" (show expected) (show actual)
  where
    rows =
        [ [posting 1 Not Cash 1, posting 2 Hat Cash 2, posting 3 Not Cash 3
          , posting 4 Not Cash 1, posting 5 Hat Cash 2]
        , [posting 6 Not Cash 3, posting 7 Not Cash 1, posting 8 Hat Cash 2
          , posting 9 Not Cash 3, posting 10 Not Cash 1]
        , [posting 11 Hat Cash 2, posting 12 Not Cash 3, posting 13 Not Cash 1
          , posting 14 Hat Cash 2, posting 15 Not Cash 1]
        ]
    linerRows = zipWith makeRow ["first row", "second row", "third row"] rows
    makeRow name = I.unionsMerge . map (uncurry (.@) . tag name)
    tag name (value, side :< (account, Tagged key _, company, unit)) =
        (value, side :< (account, Tagged key name, company, unit))
    bucketOrders = [HashMap.keys entries | I.Liner entries _ <- linerRows]
    expected = I.unionsMerge linerRows
    actual = EA.sigma linerRows id

-- Equal ledgers built by bulk and incremental addition preserve per-side term order
-- and give the same results for order-independent readouts.
checkPublicFoldOrder :: IO ()
checkPublicFoldOrder = do
    let a = Tagged 1 "red"
        b = Tagged 2 "other"
        renamed = Tagged 1 "blue"
        inputs = [(1, Not, a), (2, Hat, b), (3, Not, renamed),
                  (4, Not, b), (0, Hat, a), (5, Hat, b)]
        term (v, side, k) = v .@ side :< k :: Alg Double (HatBase Tagged)
        bulk = EA.sigma inputs term
        incremental = List.foldl' (\acc x -> acc .+ term x) I.Zero inputs
        count = EA.foldEntries (\n _ _ -> n + 1) (0 :: Int)
        expectedGroups = grouped [(v, side :< k) | (v, side, k) <- inputs, v /= 0]
    check "fold fixture alternates colliding bases and includes an equal key with a distinct label"
        True ([k | (_, _, k) <- inputs] == take 6 (cycle [a,b])
              && a /= b && hash a == hash b && a == renamed && show a /= show renamed
              && any (\(v, _, _) -> v == 0) inputs)
    check "fold fixture exercises different storage" ((5,5),(0,5))
        (columnarCounts bulk, columnarCounts incremental)
    check "bulk and incremental ledgers compare equal" True (bulk == incremental)
    check "toList agrees for equal bulk and incremental ledgers"
        (EA.toList incremental) (EA.toList bulk)
    check "foldEntries counts agree for equal bulk and incremental ledgers"
        (count incremental) (count bulk)
    check "foldEntries preserves term order within each base and side"
        [expectedGroups, expectedGroups] (map (grouped . foldPostings) [bulk, incremental])

-- Inspect the labels stored by sigma on a list of scalar rows.
scalarRowPostings :: Ledger -> [Posting]
scalarRowPostings x = case x of
    Core.Blocks{} -> concatMap (reverse . C.foldBatchEntries (\xs h bp v -> (v,h :< bp) : xs) [])
        (Core.columnarBatches x)
    _ -> foldPostings x

checkTupleReconstruction :: IO ()
checkTupleReconstruction = do
    check "Eq ignores a label that Show observes" True
        (Tagged 1 "first" == Tagged 1 "later" && show (Tagged 1 "first") /= show (Tagged 1 "later"))
    check "tuple base reconstruction preserves each displayed coordinate" expected observed
  where
    inputs =
        [ (1, Not :< (Cash, Tagged 1 "first", 1, Yen))
        , (2, Not :< (Cash, Tagged 1 "later", 1, Yen))
        , (3, Hat :< (Sales, Tagged 2 "other", 2, Yen))
        , (4, Hat :< (Sales, Tagged 2 "renamed", 2, Yen))
        ] :: [Posting]
    ledger = EA.sigma inputs (uncurry (.@))
    describe (value, basis) = (value, basis, show basis)
    expected = sort (map describe inputs)
    observed = sort (map describe (scalarRowPostings ledger))

checkFallback :: IO ()
checkFallback = do
    check "non-tuple fallback preserves entries" (grouped (foldPostings expected))
        (grouped (foldPostings actual))
    check "non-tuple fallback preserves materialized entries" (grouped (listPostings expected))
        (grouped (listPostings actual))
  where
    input =
        [ (7, Not :< LooseBase 3 [1, 2])
        , (3, Hat :< LooseBase 4 [1, 2])
        , (9, Not :< LooseBase 5 [1])
        , (4, Not :< LooseBase 3 [1, 2])
        ] :: [(Double, HatBase LooseBase)]
    actual = EA.sigma input (uncurry (.@))
    expected = I.unionsMerge (map (uncurry (.@)) input)

checkDecimalColumns :: IO ()
checkDecimalColumns = do
    onePlace <- requireRight (moneyDecimalFromText (Text.pack "1.0"))
    twoPlaces <- requireRight (moneyDecimalFromText (Text.pack "1.00"))
    check "decimal scales compare equal but encode differently" True
        (onePlace == twoPlaces && Binary.encode onePlace /= Binary.encode twoPlaces)
    let basis = Not :< (Cash, Tagged 1 "", 1, Yen)
        rows = [(onePlace, twoPlaces), (twoPlaces, onePlace)]
        actual = EA.sigma rows (\(left, right) -> left .@ basis .+ right .@ basis)
        expected = I.unionsMerge [value .@ basis | (left, right) <- rows, value <- [left, right]]
        encodings = map (Binary.encode . fst) . foldPostings
        decoded = Binary.decode (Binary.encode actual) :: Alg MoneyDecimal Basis
    let (gross, residual) = I.normBarPostings rows (\(l,r) -> [(l,basis),(r,basis)])
    check "decimal generated gross scale" (Binary.encode (EA.norm actual)) (Binary.encode gross)
    check "decimal generated residual scale" (Binary.encode (EA.bar actual)) (Binary.encode residual)
    check "decimal columns preserve each scale during folding" (encodings expected)
        (encodings actual)
    check "decimal columns preserve each scale in Binary" (Binary.encode expected)
        (Binary.encode actual)
    let cancelled = actual .+ (EA..^) actual
    check "signed decimal bucket preserves the scale of a cancelled balance"
        (Binary.encode (EA.balanceMapBy Just (Core.materialize cancelled)))
        (Binary.encode (EA.balanceMapBy Just cancelled))
    check "cancelled decimal bucket has no residual pair" Map.empty (EA.netPairMapBy Just cancelled)
    check "decimal scale round trip" (encodings expected) (encodings decoded)

checkHatNot :: IO ()
checkHatNot = forM_ [0, 1] $ \amount -> do
    let invalid = [posting amount HatNot Cash 1]
    result <- try (evaluate (EA.sigma [invalid] row)) :: IO (Either ErrorCall Ledger)
    check ("HatNot rejected with amount " ++ show amount) True $
        either (isInfixOf "HatNot" . displayException) (const False) result

genInputPair :: Gen (Posting, Posting)
genInputPair = do
    key <- chooseInt (1, 30)
    amount <- fromIntegral <$> chooseInt (1, 50)
    other <- fromIntegral <$> chooseInt (1, 50)
    badAmount <- elements [0, other]
    let first = posting amount Not Cash key
    elements
        [ (first, posting other Not Cash (key + 1))
        , (first, (other, Not :< (Cash, Tagged key "alternate label", 1, Yen)))
        , (first, posting 0 Not Cash (key + 1))
        , (first, posting badAmount HatNot Cash key)
        ]

checkCoverageOfInputs :: IO ()
checkCoverageOfInputs = do
    result <- quickCheckWithResult stdArgs { maxSuccess = 200 } $
        checkCoverage $ forAll genInputPair $ \(first@(_, basis), second@(amount, other)) ->
            ioProperty $ do
                let inputs = [first, second]
                    invalid = EA.hat other == HatNot
                    expected = sort (map describe (filter ((> 0) . fst) inputs))
                    describe (value, key) = (value, key, show key)
                built <- try (evaluate (EA.sigma inputs (uncurry (.@))))
                    :: IO (Either ErrorCall Ledger)
                let rejected = either (isInfixOf "HatNot" . displayException) (const False) built
                    observed = either (const []) (sort . map describe . scalarRowPostings) built
                    collisions = not invalid && amount > 0 && basis /= other
                        && hash basis == hash other
                    labelledKey = not invalid && basis == other && show basis /= show other
                    validZero = not invalid && amount == 0
                pure $
                    cover 18 collisions "distinct bases with equal hashes"
                    $ cover 18 labelledKey "equal base with different label"
                    $ cover 18 validZero "valid zero posting"
                    $ cover 8 (invalid && amount == 0) "zero HatNot input"
                    $ cover 8 (invalid && amount > 0) "positive HatNot input"
                    $ if invalid then property rejected else observed === expected
    unless (isSuccess result) $ do
        putStrLn ("[FAIL] " ++ labelled "input coverage")
        exitFailure
    check "collision, label, zero and HatNot input coverage" True (isSuccess result)

genRows :: Gen [[Posting]]
genRows = do
    count <- frequency [(1, pure 0), (1, pure 1), (1, chooseInt (2, 8))]
    amounts <- vectorOf count (chooseInt (1, 50))
    keys <- vectorOf count (chooseInt (1, 3))
    sides <- vectorOf count (elements [Hat, Not])
    pure ([[posting (fromIntegral value) side Cash key, posting 0 Not Cash key]
           | (value, key, side) <- zip3 amounts keys sides] ++ [[posting 0 Hat Cash 1]])

checkCoverageOfResults :: IO ()
checkCoverageOfResults = do
    result <- quickCheckWithResult stdArgs { maxSuccess = 200 } $
        checkCoverage $ forAll genRows $ \rows ->
            let actual = EA.sigma rows row
                expected = mapReference rows
                (gross, residual) = I.normBarPostings rows id
                kind = case actual of
                    I.Zero -> "Zero"
                    I.Single _ _ -> "Single"
                    _ -> "multiple postings"
                count = length (foldPostings expected)
            in cover 25 (count == 0) "expected Zero"
                $ cover 25 (count == 1) "expected Single"
                $ cover 25 (count > 1) "expected multiple postings"
                $ conjoin
                    [ grouped (foldPostings actual) === grouped (foldPostings expected)
                    , gross === EA.norm expected
                    , residual === EA.bar expected
                    , kind === case count of
                        0 -> "Zero"
                        1 -> "Single"
                        _ -> "multiple postings"
                    ]
    unless (isSuccess result) $ do
        putStrLn ("[FAIL] " ++ labelled "result shape coverage")
        exitFailure
    check "Zero, Single and multi-posting coverage" True (isSuccess result)

genGenericRows :: Gen [[Posting]]
genGenericRows = do
    patterns <- shuffle [[Not, Not], [Not, Hat], [Hat, Not], [Hat, Hat], [Not], [Hat]]
    let (templates, overflow) = splitAt 4 patterns
    wide <- arbitrary
    genericRows <- if wide
        then do
            width <- chooseInt (9, 16)
            mapM (\n -> vectorOf n (elements [Hat, Not])) [width, width + 1]
        else pure (take 1 overflow)
    -- Revisit both classes of row after the generic table has been used.
    let schedule = templates ++ genericRows ++ reverse templates ++ reverse genericRows
    mapM genRow (zip [1 :: Int ..] schedule)
  where
    genRow (index, sides) = do
        keys <- vectorOf (length sides) (chooseInt (1, 3))
        offsets <- shuffle [1 .. length sides]
        pure (zipWith3 (\offset side key -> posting (fromIntegral (100 * index + offset))
            side Cash key) offsets sides keys)

checkCoverageOfGenericRows :: IO ()
checkCoverageOfGenericRows = do
    result <- quickCheckWithResult stdArgs { maxSuccess = 200 } $
        checkCoverage $ forAll genGenericRows $ \rows ->
            let actual = EA.sigma rows row
                expected = mapReference rows
                shapes = map (map (EA.hat . snd)) rows
                wideRow = any ((> 8) . length) shapes
                smallTemplates = List.nub (filter ((<= 8) . length) shapes)
            in cover 35 wideRow "row wider than eight postings"
                $ cover 35 (length smallTemplates >= 5) "fifth distinct small template"
                $ conjoin
                    [ counterexample "packed postings" (storesBlock actual)
                    , counterexample "toList" (listPostings actual === listPostings expected)
                    , counterexample "foldEntries per base and side" $
                        grouped (foldPostings actual) === grouped (foldPostings expected)
                    , counterexample "Binary.encode" (Binary.encode actual === Binary.encode expected)
                    ]
    unless (isSuccess result) $ do
        putStrLn ("[FAIL] " ++ labelled "generic row coverage")
        exitFailure
    check "wide row and fifth-template coverage" True (isSuccess result)

-- The rows agree in shape, but Sales and Purchases vary in owner. Cash has a
-- wildcard owner stored in a constant position of the left batch.
directLeftRows, directRightRows, directMapRows :: [[Posting]]
directLeftRows =
    [ [posting 10 Not Sales 1, posting 22 Not Cash (-1), posting 9 Not Purchases 1]
    , [posting 14 Not Sales 2, posting 23 Not Cash (-1), posting 2 Not Purchases 2]
    ]
directRightRows =
    [ [posting 7 Hat Sales 1, posting 4 Not Purchases 1]
    , [posting 8 Hat Sales 2, posting 8 Not Purchases 2]
    ]
directMapRows =
    [ [posting 2 Not Sales 1, posting 3 Hat Sales 1, posting 5 Not Purchases 1] ]

-- Use the retained map-only sigma and build its rows without Small or Blocks.
directMapReference :: [[Posting]] -> Ledger
directMapReference rows = Core.sigmaMap rows (I.unionsMerge . map (uncurry (.@)))

data ClosingFailure
    = ClosingTarget AccountTitles ClosingTargetViolation
    | ClosingBalance Basis
    | ClosingResult (TransferRule Double Basis) Word64 Basis
    deriving (Eq, Show)

observeClosingFailure :: ClosingError Double Basis -> ClosingFailure
observeClosingFailure failure = case failure of
    InvalidClosingTarget title why -> ClosingTarget title why
    ClosingTransferError (NonFiniteBalance basis) -> ClosingBalance basis
    ClosingTransferError (NonFiniteResult rule value basis) ->
        ClosingResult rule (castDoubleToWord64 value) basis

checkDirectReads :: IO ()
checkDirectReads = do
    rules <- requireRight (mkTransferTable
        [(Sales, wildcard, wildcard, Yen) .-> target |% Relabel])
    check "direct left batch stores all six postings" (6, 6) (columnarCounts left)
    check "direct right batch stores all four postings" (4, 4) (columnarCounts right)
    check "direct map reference is a thirteen-posting Liner" (True, (0, 13))
        (case reference of { I.Liner {} -> True; _ -> False }, columnarCounts reference)
    check "direct map part stores three unpacked postings" (0, 3) (columnarCounts loose)
    check "direct mixed ledger retains both batches and map part" (10, 13)
        (columnarCounts mixed)
    check "direct mixed ledger has two packed batches" 2 (length (Core.columnarBatches mixed))
    check "direct transfer row selects the same base in both batches and the map"
        (map (observations . row)
            [ [posting 10 Not Sales 1, posting 14 Not Sales 2]
            , [posting 7 Hat Sales 1, posting 8 Hat Sales 2]
            , [posting 2 Not Sales 1, posting 3 Hat Sales 1]
            ])
        (map (Map.filterWithKey (\basis _ -> matches salesPattern (EA.base basis)) . observations)
            [left, right, loose])
    check "direct fixture has two sides of the same base in separate batches"
        ([10], [7])
        (Map.findWithDefault [] notSales (observations left),
         Map.findWithDefault [] hatSales (observations right))
    check "direct fixture repeats the base and side across batches and the map"
        [[9], [4], [5]] (map (Map.findWithDefault [] purchases . observations) [left, right, loose])
    check "direct wildcard pattern selects one shaped batch and skips the other"
        (45, 0) (EA.projNetNorm [anyCash] left, EA.projNetNorm [anyCash] right)
    check "direct fixture stores Cash with wildcard owner" [22, 23]
        (Map.findWithDefault [] unspecifiedCash (observations left))
    check "direct exact net across separate sides" 3 (EA.projNetNorm [exactSales] (left .+ right))
    check "direct concrete owner excludes stored wildcard in exact query" 0
        (EA.projNetNorm [concreteCash] mixed)
    check "direct concrete owner excludes stored wildcard in wildcard query" 0
        (EA.projNetNorm [concreteCashAnyCompany] mixed)
    let transfer = fmap resultObservations . transferEntriesWith EA.Nearest rules
        closing = Bifunctor.first observeClosingFailure . fmap resultObservations . closingEntries
    check "direct transfer fixture produces entries" True (nonempty (transfer reference))
    check "direct closing fixture produces entries" True (nonempty (closing reference))
    forM_ [("map-only sigma", reference), ("materialized input", Core.materialize mixed)] $
        \(name, expected) -> do
            check ("direct ledger norm against " ++ name) (EA.norm expected) (EA.norm mixed)
            check ("direct bar against " ++ name)
                (resultObservations (EA.bar expected)) (resultObservations (EA.bar mixed))
            check ("direct transferEntriesWith against " ++ name)
                (transfer expected) (transfer mixed)
            check ("direct closingEntries against " ++ name) (closing expected) (closing mixed)
            check ("direct balanceBy against " ++ name)
                (EA.balanceBy [exactSales] [anyCash] expected)
                (EA.balanceBy [exactSales] [anyCash] mixed)
            forM_ queryCases $ \(queryName, queries) -> do
                let projected = EA.exactAccum . Core.projectedNetState queries
                check ("direct projectedNetState " ++ queryName ++ " against " ++ name)
                    (projected expected) (projected mixed)
    let invalidNegative = I.Single (-1) notSales
        invalidNonFinite = I.Single (1 / 0) hatSales
        invalid = invalidNegative .+ mixed .+ invalidNonFinite
        invalidReference = invalidNegative .+ reference .+ invalidNonFinite
    check "direct invalid transfer fixture keeps packed and invalid map terms" (10, 15)
        (columnarCounts invalid)
    check "direct invalid transfer fixture has both error values in map parts"
        (Just [Just EA.NegativeValue, Nothing, Nothing],
         Just [Nothing, Nothing, Just EA.NonFiniteValue])
        (map EA.valueError <$> Map.lookup notSales (observations invalid),
         map EA.valueError <$> Map.lookup hatSales (observations invalid))
    check "direct transfer prioritizes a non-finite value at the same base"
        (Left (InvalidPosting notSales EA.NonFiniteValue)) (transfer invalid)
    check "direct transfer error against map-only sigma"
        (transfer invalidReference) (transfer invalid)
    check "direct transfer error against materialized input"
        (transfer (Core.materialize invalid)) (transfer invalid)
    check "direct closing error against map-only sigma" (closing invalidReference) (closing invalid)
    check "direct closing error against materialized input"
        (closing (Core.materialize invalid)) (closing invalid)
  where
    left = EA.sigma directLeftRows row
    right = EA.sigma directRightRows row
    loose = directMapReference directMapRows
    mixed = left .+ right .+ loose
    reference = directMapReference directLeftRows .+ directMapReference directRightRows .+ loose
    observations = grouped . foldPostings
    resultObservations = grouped . listPostings
    (_, notSales) = posting 0 Not Sales 1
    (_, hatSales) = posting 0 Hat Sales 1
    (_, exactSales) = posting 0 HatNot Sales 1
    (_, purchases) = posting 0 Not Purchases 1
    (_, unspecifiedCash) = posting 0 Not Cash (-1)
    (_, concreteCash) = posting 0 HatNot Cash 1
    anyCash = HatNot :< (Cash, wildcard, 1, Yen)
    concreteCashAnyCompany = HatNot :< (Cash, Tagged 1 "", wildcard, Yen)
    salesPattern = (Sales, wildcard, wildcard, Yen)
    anyOwnerSales = HatNot :< (Sales, wildcard, 1, Yen)
    ownerSalesAnyCompany = HatNot :< (Sales, Tagged 1 "", wildcard, Yen)
    target = (GrossProfit, wildcard, wildcard, Yen)
    queryCases =
        [ ("exact", [exactSales])
        , ("varying owner", [anyOwnerSales])
        , ("owner selected in a varying column", [ownerSalesAnyCompany])
        , ("constant wildcard owner", [anyCash])
        , ("overlapping patterns", [exactSales, ownerSalesAnyCompany, exactSales, anyCash])
        ]
    nonempty (Right entries) = not (Map.null entries)
    nonempty (Left _) = False

checkClosingSplit :: IO ()
checkClosingSplit = do
    check "closing split fixture has four distinct full bases with one hash"
        (4, 1) (length inputKeys, length (List.nub (map hash inputKeys)))
    check "closing split fixture classifies the same base by side"
        (Sales, Cash) (getAccountTitle notSalesTwo, getAccountTitle hatSalesTwo)
    check "closing split inputs share an equal destination with distinct labels"
        True (salesDestination == purchasesDestination
            && show salesDestination /= show purchasesDestination)
    check "closing split reference independently builds a sixty-posting map"
        (True, (0, 60)) (isLiner reference, columnarCounts reference)
    check "closing split input packs all sixty postings into two batches"
        ((60, 60), 2) (columnarCounts packed, length (Core.columnarBatches packed))
    check "closing split amount is not representable by one Double" True
        (toRational (fromRational exactSales :: Double) /= exactSales)
    expected <- requireRight (closingEntries reference)
    actual <- requireRight (closingEntries packed)
    let observed = grouped . foldPostings
        representatives = grouped . map (\(amount, basis) -> (amount, show basis)) . foldPostings
        emitted key = Map.findWithDefault [] key (observed actual)
        reversal = Hat :< salesOne
    check "closing split has two ordered positive terms on each closing leg"
        [pieces, pieces] (map emitted [reversal, salesDestination])
    check "closing split reversal has the exact unrounded amount"
        exactSales (sum (map toRational (emitted reversal)))
    check "closing split preserves each map reference sequence"
        (observed expected) (observed actual)
    check "closing split preserves map reference representatives"
        (representatives expected) (representatives actual)
  where
    salesOne = ClosingKey Sales (Tagged 1 "sales")
    purchasesOne = ClosingKey Purchases (Tagged 1 "purchases")
    salesTwo = ClosingKey Sales (Tagged 2 "side-dependent sales")
    purchasesThree = ClosingKey Purchases (Tagged 3 "purchases")
    notSalesTwo = Not :< salesTwo
    hatSalesTwo = Hat :< salesTwo
    salesDestination = setAccountTitle (Not :< salesOne) RetainedEarnings
    purchasesDestination = setAccountTitle (Not :< purchasesOne) RetainedEarnings
    inputKeys = List.nub (map (EA.base . snd) (concat singleBatch))
    large :: Double
    large = 9007199254740992
    exactSales = 2 * toRational large + 10
    pieces = [2 * large + 8, 2]
    singleBatch =
        [ [ (amount, Not :< salesOne)
          , (amount, Not :< purchasesOne)
          , (amount, notSalesTwo)
          , (amount, hatSalesTwo)
          , (1, Hat :< purchasesThree)
          ]
        | amount <- large : replicate 5 1
        ]
    buildBatch rows = EA.sigma rows (List.foldl' append I.Zero)
    append ledger (amount, basis) = ledger .+ amount .@ basis
    packed = buildBatch singleBatch .+ buildBatch (reverse singleBatch)
    mapBatch rows = Core.sigmaMap rows (I.unionsMerge . map (uncurry (.@)))
    reference = mapBatch singleBatch .+ mapBatch (reverse singleBatch)
    isLiner (I.Liner {}) = True
    isLiner _ = False

-- Select by the map's surviving label and sum both sides of the complete base.
checkSupplementaryQuery :: IO ()
checkSupplementaryQuery = do
    check "direct supplementary coordinate spans two equal-key batches"
        (4,4) (columnarCounts packed)
    let expected = balances reference
    check "supplementary coordinate selects the complete base once"
        [0,10] (sort expected)
    check "direct supplementary coordinate agrees with the map representative"
        expected (balances packed)
    check "supplementary fixture has a short operand" True
        (case short of Core.Small {} -> True; _ -> False)
    -- One of the two labels represents all postings, so the pair selects their total.
    forM_ [["red","blue"], ["blue","red"]] $ \colors ->
        check ("supplementary coordinates in one query list: " ++ unwords colors)
            [10,10,7] (map (balanceOf colors) [reference, packed, short])
    check "supplementary coordinates that no posting has"
        [0,0,0] (map (balanceOf ["green","amber"]) [reference, packed, short])
    let key = Tagged 1 "third"
        terms = [(7, Not :< Tagged 1 "red"), (2, Hat :< Tagged 1 "blue"),
                 (11, Not :< Tagged 2 "red"), (3, Not :< Tagged 1 "blue")]
        bulk = EA.sigma terms (uncurry (.@)) :: Alg Double (HatBase Tagged)
        mapped = Core.sigmaMap terms (uncurry (.@))
        plus = Not :< key
        minus = Hat :< Tagged 1 "fourth"
        balance = EA.balanceBy [plus] [minus]
        general = EA.balanceBy [plus,plus] [minus,minus]
    check "exact balance fixture uses a concrete supplementary key and a packed batch"
        (True, False, True, (4,4))
        (C.hasSupplementaryCoordinates key, haveWildcard key, EA.base plus == EA.base minus,
         columnarCounts bulk)
    check "map balance at the equality key" 8 (balance mapped)
    check "exact balance matches the map and the general projection"
        (balance mapped, balance mapped) (balance bulk, general bulk)
    let addTwice a = (5 .@ Not :< Tagged 1 "blue" .+ a) .+ 6 .@ Not :< Tagged 1 "red"
    check "direct supplementary coordinate after repeated updates at both ends"
        (balances (addTwice reference)) (balances (addTwice packed))
    forM_ [False,True] $ \singletonLast -> do
        let journal algebra = EJ.fromMap $ HashMap.fromList $
                zip [Tagged 1 "first", Tagged 2 "second"] $
                    if singletonLast then [algebra, single] else [single, algebra]
            single = 6 .@ Not :< Tagged 1 "blue"
        check ("direct supplementary coordinate across notes, singleton last " ++ show singletonLast)
            (balances (JournalCore.toAlgMapReference (journal reference)))
            (balances (EJ.toAlg (journal packed)))
  where
    entries label values = [(v, Not :< Tagged 1 label) | v <- values]
    left = entries "red" [1,2]
    right = entries "blue" [3,4]
    build sumRows = sumRows left (uncurry (.@)) .+ sumRows right (uncurry (.@))
    packed, reference, short :: Alg Double (HatBase Tagged)
    packed = build EA.sigma
    reference = build Core.sigmaMap
    short = 3 .@ Not :< Tagged 1 "red" .+ 4 .@ Not :< Tagged 1 "blue"
    balances a = [EA.projNetNorm [Not :< Tagged (-1) label] a | label <- ["red","blue"]]
    balanceOf colors = EA.projNetNorm [Not :< Tagged (-1) color | color <- colors]

checkDirectJournalReads :: IO ()
checkDirectJournalReads = do
    check "direct toAlg fixture has three colliding notes" (3, True)
        (HashMap.size (EJ.toMap journal), hash note1 == hash note2 && hash note2 == hash note3)
    check "direct toAlg fixture has two packed notes and an unpacked note"
        [(6, 6), (4, 4), (0, 3)]
        (map (columnarCounts . (EJ.toMap journal HashMap.!)) [note1, note2, note3])
    check "direct toAlg preserves both notes' batches" (10, 13) (columnarCounts combined)
    check "direct toAlg preserves order across equal-hash notes" [9, 4, 5]
        (Map.findWithDefault [] purchases (grouped (foldPostings combined)))
    forM_ [("map-only sigma", reference), ("materialized notes", materialized)] $
        \(name, expected) -> do
            check ("direct toAlg against " ++ name)
                (grouped (foldPostings (JournalCore.toAlgMapReference expected)))
                (grouped (foldPostings combined))
            check ("direct journal norm against " ++ name) (EA.norm expected) (EA.norm journal)
    rules <- requireRight (mkTransferTable
        [(Sales, wildcard, wildcard, Yen) .-> (GrossProfit, wildcard, wildcard, Yen) |% Relabel])
    let observeJournal = HashMap.map (grouped . listPostings) . EJ.toMap
        transfer = fmap observeJournal . transferEntriesBy (const note3) rules
        oldTransfer = Bifunctor.first (TransferFailed note3)
                    . fmap (observeJournal . (EJ..| note3))
                    . transferEntriesWith EA.Nearest rules
                    . JournalCore.toAlgMapReference
    check "direct transferEntriesBy across notes against map-only sigma"
        (oldTransfer reference) (transfer journal)
    check "direct transferEntriesBy across notes against materialized notes"
        (oldTransfer materialized) (transfer journal)
  where
    note1 = Tagged 1 "first"
    note2 = Tagged 2 "second"
    note3 = Tagged 3 "third and transfer target"
    loose = directMapReference directMapRows
    build left right = EJ.fromMap (HashMap.fromList [(note3, loose), (note2, right)])
                    .+ (left EJ..| note1)
    journal = build (EA.sigma directLeftRows row) (EA.sigma directRightRows row)
    reference = build (directMapReference directLeftRows) (directMapReference directRightRows)
    materialized = EJ.fromMap (HashMap.map Core.materialize (EJ.toMap journal))
    combined = EJ.toAlg journal
    (_, purchases) = posting 0 Not Purchases 1

-- Prepend groups in the reference fold and compare the displayed label of the
-- first representative for each equality key.
checkBarRepresentative :: IO ()
checkBarRepresentative = do
    checkMapNotes
    let batch label = EA.sigma [1,2] $ \i ->
            (fromIntegral i :: Double) .@ Not :< (Cash, Tagged i label, 1 :: Int, Yen)
        loose = directMapReference [[(2, Not :< (Cash, Tagged 1 "loose", 1, Yen))]]
        joined = batch "left" .+ loose .+ batch "right" .+ loose
        groups = Core.foldColumnGroups Nothing (\_ _ -> True) (+) 0
            (\xs _ k _ -> k:xs) [] joined
        expected = List.sort (map show (List.nub groups))
        actual = List.sort [show (EA.base b) | (_,b) <- foldPostings (EA.bar joined)]
    check "streaming bar uses the map reference's label for each colliding key" expected actual
    check "streaming bar has two packed operands in the label fixture" 2 (length (Core.columnarBatches joined))
    -- Each term has a distinct label. The last term on each base supplies its label.
    forM_ [1,2] $ \bases -> do
        let input = row
                [ (fromIntegral i, Not :< (Cash, Tagged (i `mod` bases) (show i), 1, Yen))
                | i <- [1..6] ]
            name = "short row bar, base count " ++ show bases
            totals =
                [ (sum [fromIntegral i | i <- [k, k - bases .. 1]], k `mod` bases, show k)
                | k <- [7 - bases .. 6] ]
        check (name ++ ", representation") True $ case input of
            Core.Small _ _ -> True
            _ -> False
        check (name ++ ", amounts and labels") totals $
            List.sortOn (\(_,_,label) -> label)
                [ (v, key, label)
                | (v, _ :< (_, Tagged key label, _, _)) <- foldPostings (EA.bar input) ]

-- | Assign note numbers in the traversal order of toAlg, newest first here.
noteBook :: (HatVal v, HatBaseClass b) => [Alg v b] -> EJ.Journal Int v b
noteBook xs
    | length (List.nub (map hash ids)) == length ids &&
      reverse (HashMap.keys (EJ.toMap book)) == order = book
    | otherwise = error "ambiguous note order"
  where
    ids = [1..length xs]
    order = reverse (HashMap.keys (HashMap.fromList [(i,()) | i <- ids]))
    book = EJ.fromMap (HashMap.fromList (zip order xs))

-- | The first occurrence supplies the label. Sum the original terms exactly
-- and preserve each nonfinite base in forward note order on both sides.
checkMapNotes :: IO ()
checkMapNotes = forM_ cases $ \(name, collision, chunks) -> do
    let notes = map construct chunks
        book = noteBook notes
        rows = concatMap snd chunks
        keys = List.nub (map (EA.base . snd) rows)
        terms k = [(v,h) | (v,h :< b) <- reverse rows, b == k]
        expected = Core.linerFromMap (HashMap.fromList
            [(k,p) | k <- keys, Just p <- [settle (terms k)]]) :: Ledger
        shape (kind, xs) a =
            let bases = map (EA.base . snd) xs
                count = length bases
            in count == length (List.nub bases) && case (kind,a) of
                ("column", Core.Blocks _) -> count >= 9 && columnarCounts a == (count,count)
                ("row", Core.Small _ _) -> count <= 8
                ("map", I.Liner m _) -> count >= 9 && HashMap.size m == count
                _ -> False
        observe x = ( [(castDoubleToWord64 v,show b) | (v,b) <- listPostings x]
                    , show x, Binary.encode x, castDoubleToWord64 (EA.norm x) )
    check (name ++ " note representations") True (and (zipWith shape chunks notes))
    check (name ++ " colliding keys") collision
        (length (List.nub (map hash keys)) < length keys)
    check (name ++ " overlapping bases with different labels") True $
        case (chunks, reverse chunks) of
            ((_, newest):_, (_, oldest):_) -> or
                [k == l && x /= y | (_, _ :< k@(_, Tagged _ x, _, _)) <- newest
                                   , (_, _ :< l@(_, Tagged _ y, _, _)) <- oldest]
            _ -> False
    forM_ [EA.bar (EJ.toAlg book), EJ.toAlg (EA.bar book)] $ \actual ->
        check (name ++ " representatives, order, show, bytes and norm")
            (observe expected) (observe actual)
  where
    construct ("column",xs) = EA.sigma xs (uncurry (.@))
    construct ("row",xs) = foldl (.+) mempty (map (uncurry (.@)) xs)
    construct (_,xs) = EA.fromList (map buildOne xs)
    buildOne (v,b) | isNaN v || isInfinite v = I.Single v b
                   | otherwise = v .@ b
    settle xs
        | any (\(v,_) -> isNaN v || isInfinite v) xs =
            Just (Core.mkPair (Seq.fromList (side Hat)) (Seq.fromList (side Not)))
        | net > 0 = Just (Core.NotOne (fromRational net))
        | net < 0 = Just (Core.HatOne (fromRational (abs net)))
        | otherwise = Nothing
      where
        side h = [v | (v,s) <- xs, h == s]
        net = sum (map toRational (side Not)) - sum (map toRational (side Hat))
    entry :: String -> Int -> Int -> Hat -> Double -> Posting
    entry tag k i h v = (v, h :< (Cash, Tagged k tag, i, Yen))
    filler tag = [entry tag k k Not 1 | k <- [3..11]]
    chunk tag special = ("map", special ++ filler tag)
    one tag = chunk tag [entry tag 1 1 Not 1]
    two tag = chunk tag [entry tag 1 1 Not 1, entry tag 2 1 Not 1]
    other h = chunk "third" [entry "third" 2 1 h 1]
    column = ("column", filler "column")
    short = ("row", take 4 (filler "short"))
    nan = castWord64ToDouble
    cases =
        [ ("distinct", False, [one "new", one "older", one "oldest"])
        , ("merged then row", False, [one "new", one "older", short])
        , ("merged then column", False, [one "new", one "older", column])
        , ("intermediate", True, [one "new", other Not, one "old"])
        , ("reverse collision", True, [one "new", two "old", one "last"])
        , ("exceptional", False,
            [ chunk "a" [entry "a" 1 1 Not (nan 0x7ff8000000000005), entry "a" 2 2 Not 1e308]
            , chunk "b" [entry "b" 1 1 Not (nan 0x7ff8000000000007), entry "b" 2 2 Not 1e308]
            , chunk "c" [entry "c" 1 1 Hat 3, entry "c" 12 12 Hat (1/0)]
            ])
        ] ++
        [(name ++ show h, True, prefix ++ [two "new", one "old", other h] ++ suffix)
        | h <- [Hat,Not]
        , (name,prefix,suffix) <- [("collision ",[],[]), ("mixed collision ",[column],[short])]]

checkDirectToAlgShape :: IO ()
checkDirectToAlgShape = do
    check "direct toAlg reduces a single nonzero note to Single" (Just (value, basis)) $
        case EJ.toAlg ((value .@ basis) EJ..| note) of
            I.Single amount key -> Just (amount, key)
            _ -> Nothing
    check "direct toAlg drops an unchecked zero note" True $
        case EJ.toAlg (I.Single 0 basis EJ..| note) :: Ledger of
            I.Zero -> True
            _ -> False
    check "direct toAlg drops zero before inspecting a wildcard side" True $
        case EJ.toAlg (I.Single 0 (HatNot :< EA.base basis) EJ..| note) :: Ledger of
            I.Zero -> True
            _ -> False
    check "direct toAlg of an empty journal is Zero" True $
        case EJ.toAlg (mempty :: EJ.Journal Int Double Basis) of
            I.Zero -> True
            _ -> False
  where
    note = 1 :: Int
    (value, basis) = posting 1 Not Sales 1

checkDirectUpdateRead :: IO ()
checkDirectUpdateRead = do
    check "direct update starts with a packed batch" (6, 6) (columnarCounts original)
    check "direct update warms the exact query" 10 (readBalance basis original)
    originalBatches <- batchNames original
    let prepend term ledger = term .+ ledger
        append term ledger = ledger .+ term
    forM_ [("prepend", prepend), ("append", append)] $ \(direction, add) -> do
        let rawZero = I.Single 0 (HatNot :< EA.base basis)
        check ("direct update ignores zero with a wildcard side " ++ direction)
            (readBalance basis reference) (readBalance basis (add rawZero original))
        let updateBasis = [("existing base", basis), ("new base", newBasis)]
        forM_ updateBasis $ \(name, key) -> do
            let added = 5 .@ key
                extended = add added original
                expected = add added reference
            check ("direct update read " ++ direction ++ " " ++ name)
                (readBalance key expected) (readBalance key extended)
            extendedBatches <- batchNames extended
            check ("direct update shares warm batch " ++ direction ++ " " ++ name) True
                (extendedBatches == originalBatches)
  where
    original = EA.sigma directLeftRows row
    reference = directMapReference directLeftRows
    (_, basis) = posting 0 Not Sales 1
    (_, newBasis) = posting 0 Not Sales 3
    readBalance key = EA.balanceBy [key] []
    -- The reverse index is a lazy field inside the immutable batch tables.
    -- Evaluating each batch to WHNF gives StableName the object, not a thunk.
    batchNames = mapM (\batch -> evaluate batch >>= makeStableName) . Core.columnarBatches

-- Reorder only full base records. Their original bytes retain both side
-- sequences, including value representations and the stored base labels.
encodedBaseRecords :: forall bp. (BaseClass bp, HasElementKeys bp, Binary.Binary bp)
                   => Alg Double (HatBase bp) -> (Int, [Bytes.ByteString])
encodedBaseRecords ledger = case Get.runGetOrFail readLedger (Binary.encode ledger) of
    Right (rest, _, records) | Bytes.null rest -> records
    Right _ -> error "encoded ledger has trailing bytes"
    Left (_, _, message) -> error message
  where
    readLedger = do
        tag <- Binary.get
        records <- case tag of
            0 -> pure []
            1 -> (:[]) <$> capture (Binary.get :: Get.Get (Double, HatBase bp))
            2 -> do
                count <- Binary.get
                sort <$> replicateM count (capture (Binary.get :: Get.Get (bp, Core.Pair Double)))
            _ -> fail "unexpected ledger tag"
        pure (tag, records)
    capture :: Get.Get a -> Get.Get Bytes.ByteString
    capture parser = do
        start <- Get.bytesRead
        end <- Get.lookAhead (parser >> Get.bytesRead)
        Get.getLazyByteString (end - start)

checkBaseObservations :: (BaseClass bp, HasElementKeys bp, Binary.Binary bp)
                      => String -> [bp] -> Alg Double (HatBase bp) -> Alg Double (HatBase bp)
                      -> IO ()
checkBaseObservations name queryBases expected actual = do
    check (name ++ " toList") (grouped (listPostings expected)) (grouped (listPostings actual))
    check (name ++ " foldEntries") (grouped (foldPostings expected))
        (grouped (foldPostings actual))
    check (name ++ " show") (show expected) (show actual)
    check (name ++ " expected == actual") True (expected == actual)
    check (name ++ " actual == expected") True (actual == expected)
    check (name ++ " norm") (EA.norm expected) (EA.norm actual)
    check (name ++ " balanceBy") (map (\queryBase -> balance queryBase expected) queries)
        (map (\queryBase -> balance queryBase actual) queries)
    check (name ++ " projNetNorm") (map (\queryBase -> net queryBase expected) queries)
        (map (\queryBase -> net queryBase actual) queries)
    check (name ++ " Binary.encode by base") (encodedBaseRecords expected)
        (encodedBaseRecords actual)
  where
    queries = wildcard : queryBases
    balance queryBase = EA.balanceBy [Not :< queryBase] [Hat :< queryBase]
    net queryBase = EA.projNetNorm [HatNot :< queryBase]

checkBaseTransform :: (BaseClass bp, HasElementKeys bp, Binary.Binary bp)
                   => String -> [bp] -> (Alg Double b -> Alg Double (HatBase bp))
                   -> Alg Double b -> Alg Double b -> IO ()
checkBaseTransform name queryBases transform reference input = do
    checkBaseObservations (name ++ " vs map-only sigma") queryBases (transform reference) actual
    checkBaseObservations (name ++ " vs materialized input") queryBases
        (transform (Core.materialize input)) actual
  where
    actual = transform input

type TradeBase = (AccountTitles, Int, Int, CountUnit)
type TradeLedger = Alg Double (HatBase TradeBase)

checkPackedBaseTransforms :: IO ()
checkPackedBaseTransforms = do
    check "trade fixture includes a positive self-trade" True $
        any (\(seller, buyer, amount) -> seller == buyer && amount > 0) trades
    check "trade fixture includes one dropped zero row" [1, 1, 0, 1, 1] $
        map (length . foldPostings . makeRow . purchase) trades
    check "trade fixture has constant and varying coordinates" (1, 3) $
        (length (List.nub [title | (_, _ :< (title, _, _, _)) <- foldPostings purchases]),
         length (List.nub [buyer | (_, _ :< (_, _, buyer, _)) <- foldPostings purchases]))
    check "trade fixture repeats a full base and side in different rows" (Just [7, 11]) $
        Map.lookup (Not :< (Purchases, wildcard, 2, Yen)) (grouped (foldPostings purchases))
    check "trade purchases and sales each occupy one packed batch" [1, 1] $
        map (length . Core.columnarBatches) [purchases, sales]
    check "trade purchases and sales pack every nonzero posting" [(4, 4), (4, 4)] $
        map columnarCounts [purchases, sales]
    check "irregular fixture includes mixed widths and a row wider than a template"
        [1, 1, 2, C.maxRowWidth + 1] $
        map (length . foldPostings . makeRow) irregularRows
    check "irregular fixture retains all postings in a packed batch"
        (C.maxRowWidth + 5, C.maxRowWidth + 5) (columnarCounts irregular)
    check "trade short operand starts as Small" True (isSmall short)
    check "trade loose operand starts as Liner" True (isLiner loose)
    check "trade joined fixture contains two batches, a loose map and a short sum"
        (2, (8, 12)) (length (Core.columnarBatches joined), columnarCounts joined)
    check "trade updated fixture adds postings at both ends of the join"
        (2, (8, 14)) (length (Core.columnarBatches updated), columnarCounts updated)
    forM_ cases $ \(name, reference, input) -> do
        check (name ++ " hat retains packed postings") (columnarCounts input)
            (columnarCounts ((EA..^) input))
        checkBaseTransform (name ++ " hat") queryBases (EA..^) reference input
        checkBaseTransform (name ++ " mapBasePart toCash") queryBases
            (EA.mapBasePart toCash) reference input
        checkBaseObservations (name ++ " hat involution") queryBases input ((EA..^) ((EA..^) input))
        checkBaseObservations (name ++ " mapBasePart id") queryBases input (EA.mapBasePart id input)
    checkBaseTransform "trade mapBasePart toProducts" queryBases
        (EA.mapBasePart toProducts) salesReference sales
    checkBaseTransform "trade mapBasePart swaps owner and counterparty" queryBases
        (EA.mapBasePart swapCompanies) purchasesReference purchases
    checkBaseTransform "trade mapBasePart changes tuple arity"
        [(Purchases, 2, Yen), (Sales, wildcard, Yen)]
        (EA.mapBasePart dropOwner) updatedReference updated
    checkBaseTransform "trade mapBasePart with only its last row changed" queryBases
        (EA.mapBasePart changeLast) purchasesReference purchases
    let changed = EA.mapBasePart changeLast purchases :: TradeLedger
    check "trade changed last company moves its amount" [0, 13] $
        [EA.projNetNorm [HatNot :< (Cash, wildcard, company, Yen)] changed | company <- [4, 8]]
    let genericInput = EA.sigma [wideRow] makeRow :: TradeLedger
        cash = EA.mapBasePart toCash genericInput :: TradeLedger
        products = EA.mapBasePart toProducts cash :: TradeLedger
    check "generic-only input exceeds the template width" (C.maxRowWidth + 1, C.maxRowWidth + 1)
        (columnarCounts genericInput)
    checkTradeSharing "generic with newly split fields" genericInput cash False
    checkTradeSharing "generic reuses the split company field twice" cash products True
    checkBaseObservations "generic repeated relabelling" queryBases
        (EA.mapBasePart (toProducts . toCash) (mapRows [wideRow])) products
    let repeated = [1,2,1,2,3,3,1,2,3,4,4,4] :: [Int]
        dictionaryRows = [[(fromIntegral n, Not :< (Sales,wildcard,k,Yen))]
                         | (n,k) <- zip [1::Int ..] repeated]
        dictionary = EA.sigma dictionaryRows makeRow :: TradeLedger
        oldDictionary = mapRows dictionaryRows
        mergeCompanies, changeFourth :: TradeBase -> TradeBase
        mergeCompanies (_,_,k,_) = (Cash,wildcard,k `mod` 2,Yen)
        changeFourth (_,_,k,_) = (Cash,wildcard,if k == 4 then 8 else k,Yen)
        queryBases' = [(Cash,wildcard,k,Yen) | k <- [0,1,4,8]]
    check "repeated company fixture has four codes and twelve entries" (4,12)
        (length (List.nub repeated),length (foldPostings dictionary))
    check "repeated company fixture uses the checked single-position dictionary" [True]
        (map C.canonicalPosition (Core.columnarBatches dictionary))
    checkTradeSharing "duplicated dictionary company" dictionary (EA.mapBasePart toProducts dictionary) True
    checkTradeSharing "last distinct company changed" dictionary (EA.mapBasePart changeFourth dictionary) False
    check "dictionary relabelling merges four companies into two" 2 (length (List.nub (map (`mod` 2) repeated)))
    checkBaseTransform "repeated codes keep non-injective source order" queryBases'
        (EA.mapBasePart mergeCompanies) oldDictionary dictionary
    checkBaseTransform "last distinct code moves alone" queryBases'
        (EA.mapBasePart changeFourth) oldDictionary dictionary
    checkTradeSharing "hat" purchases ((EA..^) purchases) True
    checkTradeSharing "toCash" purchases (EA.mapBasePart toCash purchases) True
    checkTradeSharing "toProducts with a duplicated company" sales
        (EA.mapBasePart toProducts sales) True
    checkTradeSharing "changed last row" purchases changed False
  where
    trades :: [(Int, Int, Double)]
    trades = [(2, 1, 5), (2, 2, 7), (9, 9, 0), (1, 2, 11), (3, 4, 13)]
    purchase (_, buyer, amount) = [(amount, Not :< (Purchases, wildcard, buyer, Yen))]
    sale (seller, _, amount) = [(amount, Not :< (Sales, wildcard, seller, Yen))]
    makeRow = List.foldl' (\ledger (amount, basis) -> ledger .+ amount .@ basis) I.Zero
    mapRow = I.unionsMerge . map (uncurry (.@))
    mapRows rows = Core.sigmaMap rows mapRow
    purchases = EA.sigma trades (makeRow . purchase) :: TradeLedger
    sales = EA.sigma trades (makeRow . sale) :: TradeLedger
    purchasesReference = mapRows (map purchase trades)
    salesReference = mapRows (map sale trades)
    irregularRows =
        [ [(9, Not :< (Purchases, wildcard, 2, Yen))]
        , [(11, Not :< (Sales, wildcard, 2, Yen)), (0, Hat :< (Cash, wildcard, 2, Yen))]
        , [(13, Not :< (Purchases, wildcard, 1, Yen)), (14, Hat :< (Cash, wildcard, 1, Yen))]
        , wideRow
        ]
    wideRow = [(fromIntegral company, Not :< (Cash, company, company, Yen))
              | company <- [1 .. C.maxRowWidth + 1]]
    irregular = EA.sigma irregularRows makeRow :: TradeLedger
    looseEntries = [(2, Not :< (Cash, 1, 1, Yen)), (3, Hat :< (Cash, 2, 2, Yen))]
    shortEntries = [(4, Not :< (Sales, wildcard, 1, Yen)), (6, Hat :< (Sales, wildcard, 1, Yen))]
    loose = mapRow looseEntries
    short = makeRow shortEntries
    joined = purchases .+ sales .+ loose .+ short
    joinedReference = purchasesReference .+ salesReference .+ loose .+ mapRow shortEntries
    front = 17 .@ Not :< (Purchases, wildcard, 2, Yen)
    back = 19 .@ Not :< (Purchases, wildcard, 2, Yen)
    updated = front .+ joined .+ back
    updatedReference = front .+ joinedReference .+ back
    queryBases =
        [ (Cash, wildcard, 2, Yen), (Cash, 1, 1, Yen)
        , (Purchases, wildcard, 2, Yen), (Purchases, 2, wildcard, Yen)
        , (Products, 2, 2, Amount)
        ]
    cases =
        [ ("trade purchases", purchasesReference, purchases)
        , ("trade irregular", mapRows irregularRows, irregular)
        , ("trade joined", joinedReference, joined)
        , ("trade updated", updatedReference, updated)
        , ("trade Small", mapRow shortEntries, short)
        ]
    toCash :: TradeBase -> TradeBase
    toCash (_, _, company, _) = (Cash, wildcard, company, Yen)
    toProducts :: TradeBase -> TradeBase
    toProducts (_, _, company, _) = (Products, company, company, Amount)
    swapCompanies (title, owner, company, unit) = (title, company, owner, unit)
    dropOwner (title, _, company, unit) = (title, company, unit)
    changeLast :: TradeBase -> TradeBase
    changeLast (_, _, 4, _) = (Cash, wildcard, 8, Yen)
    changeLast basis = toCash basis
    isSmall Core.Small {} = True
    isSmall _ = False
    isLiner Core.Liner {} = True
    isLiner _ = False

checkTradeSharing :: String -> TradeLedger -> TradeLedger -> Bool -> IO ()
checkTradeSharing name input result varying = case (batches input, batches result) of
    ([original], [transformed]) -> do
        amounts <- C.sharesAmountColumns original transformed
        columns <- C.sharesVaryingColumn original transformed
        check (name ++ " shares the amount columns") True amounts
        check (name ++ " shares all varying coordinates") varying columns
    (before, after) -> check (name ++ " single batch before and after") (1, 1)
        (length before, length after)
  where
    batches = Core.columnarBatches

checkSmallBaseTransformExamples :: IO ()
checkSmallBaseTransformExamples = do
    check "hand-written hat example reverses sides and keeps the sequence" reversedExpected $
        grouped (foldPostings ((EA..^) (row reverseInput)))
    check "hand-written non-injective fixture has distinct colliding source bases" True $
        first /= second && hash first == hash second
    check "hand-written non-injective fixture maps both bases to one target" (collapse first) $
        collapse second
    check "hand-written non-injective example packs all four terms" (4, 4) $
        columnarCounts packed
    forM_ [("Small", row collapseInput), ("Packed", packed)] $ \(name, input) -> do
        check ("hand-written mapBasePart example preserves legacy merge order in " ++ name)
            collapsedExpected (grouped (foldPostings (EA.mapBasePart collapse input :: Ledger)))
        checkBaseTransform ("non-injective " ++ name) [target]
            (EA.mapBasePart collapse) (mapReference rows) input
  where
    reverseInput = [posting 11 Not Cash 1, posting 7 Hat Cash 1,
                    posting 13 Not Cash 1, posting 5 Not Sales 2]
    reversedExpected = Map.fromList
        [ (snd (posting 0 Hat Cash 1), [11, 13])
        , (snd (posting 0 Not Cash 1), [7])
        , (snd (posting 0 Hat Sales 2), [5])
        ]
    collapseInput = [posting 6 Not Cash 2, posting 2 Not Cash 1,
                     posting 8 Not Cash 2, posting 4 Hat Cash 1]
    first = EA.base (snd (posting 0 Not Cash 1))
    second = EA.base (snd (posting 0 Not Cash 2))
    target = (Cash, Tagged 0 "", 1, Yen)
    collapse _ = target
    -- The source bases have equal hashes. The ordered bucket traversal visits base 1
    -- before base 2 and prepends the new pair on collision.
    collapsedExpected = Map.fromList [(Hat :< target, [4]), (Not :< target, [6, 8, 2])]
    rows = map (:[]) collapseInput
    packed = EA.sigma rows row

checkLabelDependentBaseTransform :: IO ()
checkLabelDependentBaseTransform = do
    check "label-dependent map input has one source base and two visible labels" (1, 2) $
        (length (List.nub keys), length (List.nub (map show keys)))
    check "label-dependent map would produce two distinct integer coordinates" [1, 2] $
        sort (List.nub [company | (_, company) <- map relabel keys])
    check "label-dependent map fixture packs all three terms" (3, 3) (columnarCounts packed)
    let left = EA.sigma [[(5, Not :< red)],[(1, Not :< blue)]] row
        right = EA.sigma [[(6, Hat :< blue)],[(9, Not :< blue)]] row
        joined = left .+ right
        updated = (1 .@ Hat :< red) .+ (joined .+ (1 .@ Not :< blue))
    forM_ [("Small", row entries), ("Packed", packed), ("Joined", joined), ("Updated", updated)] $ \(name, input) -> do
        let reference = Core.materialize input
            materialized = EA.mapBasePart relabel reference :: Alg Double (HatBase (AccountTitles, Int))
            actual = EA.mapBasePart relabel input
        check ("label-dependent " ++ name ++ " materialized input has one target base") 1 $
            length (List.nub (map (EA.base . snd) (listPostings materialized)))
        check ("label-dependent " ++ name ++ " sends the whole net to one target") [0, 9] $
            sort [EA.projNetNorm [HatNot :< queryBase] actual | queryBase <- queryBases]
        check ("equal source bases give the same signed balance in " ++ name)
            (EA.balanceMapBy sourceKey reference) (EA.balanceMapBy sourceKey input)
        -- Equal bases can differ in their label, and which label the ledger keeps is
        -- unspecified: it depends on how the hash map treats an equal key. Read the chosen
        -- target from the result, and compare with a map that ignores the label.
        case List.nub (map (EA.base . snd) (listPostings actual)) of
            [target] -> do
                check ("label-dependent " ++ name ++ " target comes from an input label")
                    True (target `elem` map relabel keys)
                let expected = EA.mapBasePart (const target) reference
                checkBaseObservations ("label-dependent " ++ name ++ " vs constant target")
                    queryBases expected actual
                checkBaseObservations ("label-dependent " ++ name ++ " discarded label is unused")
                    queryBases expected (EA.mapBasePart (only target) input)
            targets -> fail (labelled
                ("expected one target base in " ++ name ++ ", saw " ++ show targets))
        case Map.keys (EA.netPairMapBy (Just . relabel) input) of
            [target] -> do
                check ("label-dependent " ++ name ++ " pair bucket comes from an input label")
                    True (target `elem` map relabel keys)
                check ("label-dependent " ++ name ++ " pair bucket uses only the chosen label")
                    (Binary.encode (EA.netPairMapBy (const (Just target)) reference))
                    (Binary.encode (EA.netPairMapBy (Just . only target) input))
            targets -> fail (labelled
                ("expected one pair bucket in " ++ name ++ ", saw " ++ show targets))
  where
    red = (Cash, Tagged 1 "red", 1, Yen)
    blue = (Cash, Tagged 1 "blue", 1, Yen)
    entries = [(5, Not :< red), (7, Hat :< blue), (11, Not :< blue)]
    rows = map (:[]) entries
    keys = map (EA.base . snd) entries
    packed = EA.sigma rows row
    queryBases = [(Cash, 1), (Cash, 2)]
    sourceKey (_, Tagged key _, _, _) = Just key
    relabel :: Coordinates -> (AccountTitles, Int)
    relabel (title, Tagged _ label, _, _) = (title, if label == "red" then 1 else 2)
    only target basis
        | relabel basis == target = target
        | otherwise = error "the ledger evaluated a discarded label"

checkDisjointBatchFallback :: IO ()
checkDisjointBatchFallback = do
    check "disjoint fallback input has two three-posting batches" [3, 3] $
        map C.batchSize (Core.columnarBatches joined)
    check "disjoint fallback left maps two distinct bases to a single target" (2, 1) $
        (length (sourceKeys collapsing), length (imageKeys collapsing))
    check "disjoint fallback sibling retains two targets outside the collision" (2, []) $
        (length (imageKeys sibling), List.intersect (imageKeys collapsing) (imageKeys sibling))
    checkBaseTransform "disjoint joined fallback" queryBases
        (EA.mapBasePart relabel) reference joined
    check "disjoint fallback keeps the sibling's three postings packed" (3, 6) $
        columnarCounts actual
    case (Core.columnarBatches packedSibling, Core.columnarBatches actual) of
        ([original], [transformed]) -> do
            shared <- C.sharesAmountColumns original transformed
            check "disjoint fallback shares the sibling's amount columns" True shared
        (before, after) -> check "disjoint fallback leaves one sibling batch" (1, 1)
            (length before, length after)
  where
    collapsing =
        [ (5, Not :< (Purchases, 0, 1, Yen))
        , (7, Not :< (Purchases, 0, 2, Yen))
        , (9, Hat :< (Purchases, 0, 1, Yen))
        ]
    sibling =
        [ (11, Not :< (Sales, 0, 7, Yen))
        , (13, Not :< (Sales, 0, 8, Yen))
        , (17, Not :< (Sales, 0, 7, Yen))
        ]
    relabel :: TradeBase -> TradeBase
    relabel (Purchases, owner, _, unit) = (Cash, owner, 1, unit)
    relabel (_, owner, company, unit) = (Cash, owner, company, unit)
    queryBases = [(Cash, 0, company, Yen) | company <- [1, 7, 8]]
    sourceKeys = List.nub . map (EA.base . snd)
    imageKeys = List.nub . map relabel . sourceKeys
    joined = EA.sigma collapsing (uncurry (.@)) .+ packedSibling :: TradeLedger
    packedSibling = EA.sigma sibling (uncurry (.@)) :: TradeLedger
    reference = Core.sigmaMap collapsing (uncurry (.@)) .+ Core.sigmaMap sibling (uncurry (.@))
    actual = EA.mapBasePart relabel joined :: TradeLedger

checkBucketReadouts :: IO ()
checkBucketReadouts = do
    let t = 2^(53 :: Int) :: Double
        basis k = (Cash, 1, k, Yen) :: TradeBase
        entry side k v = v .@ (side :< basis k)
        batch = flip EA.sigma (\(side,k,v) -> entry side k v)
        left = batch [(Not,1,t), (Not,1,1), (Not,3,6), (Not,4,9)]
        right = batch [(Hat,2,t), (Hat,3,6), (Hat,4,7), (Hat,4,2)]
        joined = left .+ right :: TradeLedger
        updated = joined .+ entry Hat 1 1
        bucket (_,_,k,_) | k <= 2 = Just (0 :: Int)
                         | k == 3 = Just 1
                         | otherwise = Nothing
        signed x = EA.balanceMapBy bucket x
        pairs x = EA.netPairMapBy bucket x
        bits = Map.map castDoubleToWord64
        pairBits = Map.map (Bifunctor.bimap castDoubleToWord64 castDoubleToWord64)
        postings = grouped (foldPostings joined)
    check "bucket fixture joins two batches" [4,4] (map C.batchSize (Core.columnarBatches joined))
    check "bucket edge adds one posting outside both batches" (8,9) (columnarCounts updated)
    check "bucket fixture has repeated terms on one side" (Just [t,1]) (Map.lookup (Not :< basis 1) postings)
    check "bucket fixture has both sides at the cancelled base" [Just [6],Just [6]]
        [Map.lookup (side :< basis 3) postings | side <- [Hat,Not]]
    check "bucket fixture contains an excluded base" (Nothing,Just [7,2])
        (bucket (basis 4),Map.lookup (Hat :< basis 4) postings)
    check "bucket fixture separates the two floating addition orders" (0,1) ((t+1)-t,(t-t)+1)
    forM_ [("joined",joined,1),("updated",updated,0)] $ \(name,input,balance) -> do
        let old = Core.materialize input
        check (name ++ " signed buckets including exact zero") (bits (Map.fromList [(0,balance),(1,0)]))
            (bits (signed input))
        check (name ++ " residual winners omit the cancelled base") (pairBits (Map.singleton 0 (t,t)))
            (pairBits (pairs input))
        check (name ++ " signed bucket bits match the map fold") (bits (signed old)) (bits (signed input))
        check (name ++ " pair bucket bits match the map fold") (pairBits (pairs old)) (pairBits (pairs input))
    let block coords = EA.sigma coords (\(x,y) -> 1 .@ Not :< (Cash,x,y,Yen)) :: TradeLedger
        fixed = block (replicate 4 (1,2))
        single = block [(1,1),(1,2),(1,1),(1,3)]
        double = block [(1,1),(1,2),(2,1),(2,2)]
        coordinates input = [(x,y) | (_, _ :< (_,x,y,_)) <- foldPostings input]
        shape input = let xy = coordinates input in
            (map C.batchSize (Core.columnarBatches input), length (List.nub (map fst xy)),
             length (List.nub (map snd xy)), length (List.nub xy))
        select (_,_,y,_) | odd y = Just y
                         | otherwise = Nothing
        rejected _ = Nothing :: Maybe Int
    check "constant, single-column and independent two-column batches"
        [([4],1,1,1),([4],1,3,3),([4],2,2,4)] (map shape [fixed,single,double])
    check "one-column selector admits some codes and drops another" [Nothing,Just 1,Just 3]
        (sort (List.nub [select (EA.base b) | (_,b) <- foldPostings single]))
    check "one-column rejection covers every posting" [Nothing]
        (List.nub [rejected (EA.base b) | (_,b) <- foldPostings single])
    forM_ [("constant", fixed, const (Just 1), Map.singleton 1 4),
           ("all rejected", single, rejected, Map.empty),
           ("some codes", single, select, Map.fromList [(1,2),(3,1)]),
           ("two varying columns", double, select, Map.singleton 1 2)] $ \(name,input,keyOf,expected) -> do
        let direct = EA.balanceMapBy keyOf input
        check (name ++ " signed balances") expected direct
        check (name ++ " agrees with the materialized fold")
            (EA.balanceMapBy keyOf (Core.materialize input)) direct
    -- Two fields that read one code column still determine the base by the code.
    let mirrored = EA.mapBasePart (\(a,_,y,u) -> (a,y,y,u)) single
    check "mirrored batch keeps one block whose two varying fields move together"
        ([4],3,3,3) (shape mirrored)
    forM_ [("single column", single), ("two fields on one code column", mirrored)] $ \(name,input) -> do
        calls <- newIORef (0 :: Int)
        let counting bp = unsafePerformIO (modifyIORef' calls (+1) >> pure (select bp))
        check (name ++ " signed balances with a counted selector") (Map.fromList [(1,2),(3,1)])
            (EA.balanceMapBy counting input)
        used <- readIORef calls
        check (name ++ " calls keyOf once per code, not once per row") 3 used
        check (name ++ " counted fixture agrees with the materialized fold")
            (EA.balanceMapBy select (Core.materialize input)) (EA.balanceMapBy select input)
    let zeroKey = basis 3
        stored = Core.linerFromMap (HashMap.singleton zeroKey (Core.NotOne 0)) :: TradeLedger
        storedInBlock = left .+ stored
        zeroOnly x = EA.balanceMapBy (\bp -> if bp == zeroKey then Just () else Nothing) x
        onlyZero = EA.sigma [Not,Hat] (\side -> entry side 3 0) :: TradeLedger
    check "checked zero postings yield no bucket" Map.empty (signed onlyZero)
    check "a stored zero pair yields a zero signed bucket" (Map.singleton () 0) (zeroOnly stored)
    let unrelated = batch [(Not,1,4),(Not,2,5)] :: TradeLedger
        attached = unrelated .+ stored
    check "a stored zero pair survives next to a batch" (Map.singleton () 0) (zeroOnly attached)
    check "a stored zero pair gives no residual winner" Map.empty
        (EA.netPairMapBy (\bp -> if bp == zeroKey then Just () else Nothing) attached)
    let nan bits64 = castWord64ToDouble bits64
        rawPair side amount = Core.linerFromMap (HashMap.singleton (basis 1) (side amount)) :: TradeLedger
        exceptional = unrelated .+ rawPair Core.HatOne (nan 0x7ff8000000000005)
                                .+ rawPair Core.NotOne (nan 0x7ff8000000000007)
        oldExceptional = Core.materialize exceptional
    check "bucket fixture has two different stored NaN payloads" 2 $
        length (List.nub [castDoubleToWord64 x | (x,_) <- foldPostings exceptional, isNaN x])
    check "legacy signed bucket contains NaN" (Map.singleton 0 True) (Map.map isNaN (signed oldExceptional))
    check "signed bucket preserves the NaN classification" (Map.map isNaN (signed oldExceptional))
        (Map.map isNaN (signed exceptional))
    forM_ [(Core.NotOne, 1/0), (Core.HatOne, -1/0)] $ \(side, expected) -> do
        let infinite = unrelated .+ rawPair side (1/0)
        check "signed bucket keeps the sign of infinity" (Map.singleton 0 expected) (signed infinite)
        check "infinite signed balance agrees with the map fold"
            (signed (Core.materialize infinite)) (signed infinite)
    check "pair bucket preserves legacy NaN payload" (pairBits (pairs oldExceptional)) (pairBits (pairs exceptional))
    forM_ [("empty", I.Zero),("all checked zeros",onlyZero)] $ \(name,input) -> do
        check (name ++ " starts with no postings") (0,0) (columnarCounts input)
        checkBaseObservations (name ++ " hat") [zeroKey] input ((EA..^) input)
        checkBaseObservations (name ++ " base map") [zeroKey] input
            (EA.mapBasePart (const (basis 4)) input)
    check "stored zero coexists with nonzero at its own base"
        (bits (signed (Core.materialize storedInBlock))) (bits (signed storedInBlock))

checkClosingObservations :: String -> Ledger -> IO (Ledger, Ledger)
checkClosingObservations name input = do
    expected <- requireRight (closingEntries reference)
    actual <- requireRight (closingEntries input)
    let expectedBalance = EA.bar (reference .+ Core.materialize expected)
        actualBalance = EA.bar (input .+ actual)
        queryBases = List.nub (map (EA.base . snd) (foldPostings (input .+ expected)))
    checkBaseObservations (name ++ " closing entries") queryBases expected actual
    checkBaseObservations (name ++ " closing balance") queryBases expectedBalance actualBalance
    pure (actual, actualBalance)
  where
    reference = Core.materialize input

postingBits :: Ord b => [(Double, b)] -> Map.Map b [Word64]
postingBits = grouped . map (Bifunctor.first castDoubleToWord64)

closingBits :: HatBaseClass b => Alg Double b -> Map.Map b [Word64]
closingBits = postingBits . foldPostings

-- | Check packed residuals and the two map fallbacks on inputs above the packing threshold.
checkBarResult :: IO ()
checkBarResult = do
    -- Each half has 128 rows in the mixed case. The last field makes every
    -- base distinct even when the first two fields use identical dictionaries.
    forM_ [(1,1), (8,8), (23,24), (24,24), (25,32), (80,80), (160,160)] $ \(a,b) ->
        forM_ [False,True] $ \both -> do
            let field n i | i `mod` n == 0 = wildcard
                          | otherwise = i `mod` n
                key i = (field a i, field b i, Tagged (i `mod` 3) (show i), i)
                side i | both && i >= 128 = Hat
                       | otherwise = Not
                terms = [(fromIntegral (i+1), side i :< key i) | i <- [0..255]]
                source = EA.sigma terms (uncurry (.@)) ::
                    Alg Double (HatBase (Int,Int,Tagged,Int))
                result' = EA.bar source
                expected' = Core.linerFromMap (HashMap.fromList
                    [(k, if h == Hat then Core.HatOne v else Core.NotOne v)
                    | (v,h :< k) <- terms]) `asTypeOf` source
                matchesField p x = p == wildcard || p == x
                matchesKey (x,y,z,t) (_, _ :< (u,v,w,r)) =
                    matchesField x u && matchesField y v && matchesField z w && matchesField t r
                anyKey = (wildcard,wildcard,wildcard,wildcard)
                queries = [ anyKey, (1,wildcard,wildcard,wildcard)
                          , (wildcard,1,wildcard,wildcard)
                          , (wildcard,wildcard,Tagged 1 "",wildcard)
                          , (wildcard,wildcard,wildcard,1)
                          , (1,1,wildcard,wildcard) ]
                name = "residual fields " ++ show (a,b,both)
            check (name ++ " packed and distinct")
                ((256,256),256)
                    (columnarCounts result', length (List.nub (map (hash . key) [0..255])))
            forM_ queries $ \q ->
                check (name ++ " query " ++ show q)
                    (show (filter (matchesKey q) (listPostings expected')))
                    (show (listPostings (EA.proj [HatNot :< q] result')))
    let input = EA.sigma [1..96] (\i -> fromIntegral i .@ basis i) :: Ledger
        result = EA.bar input
        expected = EA.bar (Core.materialize input)
        extra = 1 .@ basis 1
    check "bar packs every distinct residual" (96, 96) (columnarCounts result)
    forM_ [ ("result", id), ("append", (.+ extra)), ("prepend", (extra .+))
          , ("projection", EA.proj [HatNot :< (Sales, wildcard, wildcard, Yen)])
          , ("reverse", (EA..^)), ("repeat", EA.bar) ] $ \(name, op) -> do
        let old = op expected
            new = op result
        check (name ++ " EQ, bytes, term order, show and norm")
            (True, Binary.encode old, listPostings old, show old, EA.norm old)
            (old == new, Binary.encode new, listPostings new, show new, EA.norm new)
    forM_ [Hat, Not] $ \side -> do
        let labelledBase :: Int -> Basis
            labelledBase i = side :< (Sales, Tagged 0 (show i), i, Yen)
            owner i = case labelledBase i of _ :< (_, x, _, _) -> x
            singleSide = EA.sigma [1..96] (\i -> 1 .@ labelledBase i) :: Ledger
            actual = EA.bar singleSide
            old = EA.bar (Core.materialize singleSide)
            payload x = (Binary.encode x, show (listPostings x), EA.norm x)
        check "uniform residuals have distinct hashes and equal fields with different labels"
            (96, True, False) (length (List.nub [hash (labelledBase i) | i <- [1..96]]),
                owner 1 == owner 2, show (owner 1) == show (owner 2))
        check "uniform residuals retain all labels in traversal order"
            ((96, 96), payload old) (columnarCounts actual, payload actual)
    let collision = EA.sigma [1..96] (\i -> uncurry (.@) (posting 3 Not Cash i))
        invalid = input .+ I.Single (1/0) (basis 2) .+ (4 .@ basis 2)
    forM_ [("collision", collision), ("nonfinite", invalid)] $ \(name, source) -> do
        let actual = EA.bar source
            old = EA.bar (Core.materialize source)
        check (name ++ " retains all map entries") (0, length (listPostings old))
            (columnarCounts actual)
        check (name ++ " retains side sequences and encoded order")
            (True, Binary.encode old) (actual == old, Binary.encode actual)
    let collisionRows = [posting 3 Not Cash i | i <- [1..96]]
        ref = EA.bar (Core.sigmaMap collisionRows (uncurry (.@)))
        keys = map (EA.base . snd) collisionRows
    check "bar order fixture has 96 distinct colliding bases"
        (96,1) (length (List.nub keys), length (List.nub (map hash keys)))
    check "bar toList preserves map order for colliding residuals"
        (listPostings ref) (listPostings (EA.bar collision))
  where
    basis :: Int -> Basis
    basis i = (if even i then Hat else Not) :< (Sales, Tagged 0 "", i, Yen)

-- | Intersect a concrete column with a partially specified tuple component.
checkQueryIntersection :: IO ()
checkQueryIntersection = do
    let key i = ((EA.Exactly (i `mod` 4), EA.Exactly (i `div` 64)),
                 EA.Exactly (i `mod` 64), if odd i then Yen else Amount)
        source = EA.sigma [0..255 :: Int] (\i -> (1 :: Double) .@ Not :< key i)
        packed = EA.bar source
        reference = Core.materialize packed
        partial x = ((EA.Exactly x, EA.Wild), EA.Exactly 1, Yen)
        exact = key 65
        balance q = EA.balanceBy [Not :< q] [Hat :< q]
    check "intersection fixture packs all residuals" (256, 256) (columnarCounts packed)
    forM_ [(exact, 1), (partial 1, 4), (partial 3, 0)] $ \(q, expected) ->
        check "exact and partial tuple intersections agree with the map"
            (expected, expected) (balance q reference, balance q packed)
    let overlap = [Not :< partial 1, Not :< exact]
    check "overlapping intersections preserve projected term order"
        (listPostings (EA.proj overlap reference)) (listPostings (EA.proj overlap packed))

-- | Colliding pairs, with ordinary equality and a separate wildcard.
newtype IndexKey = IndexKey Int deriving (Eq, Ord, Show, Generic)
instance Binary.Binary IndexKey
instance Hashable IndexKey where
    hashWithSalt salt (IndexKey i) = hashWithSalt salt (i `div` 2)
instance Element IndexKey where
    wildcard = IndexKey (-1)
instance BaseClass IndexKey

-- | Two skewed coordinates make opposite query columns selective.
type IndexFields = (AccountTitles, IndexKey, EA.Wild Int, EA.Wild Int)
instance ExBaseClass (HatBase IndexFields)

-- | Expose the same coordinates from a non-tuple so basisLayout selects wholeAxis.
newtype IndexWhole = IndexWhole IndexFields deriving (Eq, Ord, Show, Generic)
instance Binary.Binary IndexWhole
instance Hashable IndexWhole where
    hashWithSalt salt (IndexWhole k) = hashWithSalt salt k
instance Element IndexWhole where
    wildcard = IndexWhole wildcard
    haveWildcard (IndexWhole k) = haveWildcard k
    ignoreWildcard (IndexWhole a) (IndexWhole b) = IndexWhole (ignoreWildcard a b)
instance HasElementKeys IndexWhole where
    toElementKeys (IndexWhole fields) = toElementKeys fields
instance BaseClass IndexWhole
instance ExBaseClass (HatBase IndexWhole) where
    getAccountTitle (_ :< IndexWhole (title, _, _, _)) = title
    setAccountTitle (side :< IndexWhole (_, k, x, y)) title =
        side :< IndexWhole (title, k, x, y)

-- | Check indexed queries and pass their serialized observations to the supplied callback.
checkReverseIndexes :: (String -> Bytes.ByteString -> IO ()) -> IO ()
checkReverseIndexes record = do
    check "distinct index values have the same hash" True $
        IndexKey 0 /= IndexKey 1 && hash (IndexKey 0) == hash (IndexKey 1)
    forM_ [512,128,100,1] $ \width -> do
        let keys = map (fields width) [0..511]
        check "index cardinality" width (length (List.nub [k | (_,k,_,_) <- keys]))
        check "stored wildcard" True (any haveWildcard keys)
        let bin a = hash a `mod` 64
            left = [bin x | (_,_,x,_) <- keys]
            right = [bin y | (_,_,_,y) <- keys]
            freq bins k = length (List.filter (== bin (EA.Exactly (k :: Int))) bins)
        check "left and right frequency classes exchange precedence" True $
            freq left 2 == 1 && freq right 1 > 256 && freq right 2 == 1 && freq left 1 > 256
        fixture ("tuple-" ++ show width) id keys
        fixture ("whole-" ++ show width) IndexWhole keys
    forM_ [65535, 65536, 131071, 131072] $ \size ->
        boundaryFixture size (0, 2, 4)
    case map rankedKey [64, 127, 65] of
        [Just first, Just lastInWord, Just empty] ->
            boundaryFixture 131073 (first, lastInWord, empty)
        _ -> fail (labelled "could not find keys for the ranked directory fixture")
  where
    fields width i = (Sales, IndexKey (i `rem` width), x, y)
      where
        x | i == 1 = EA.Exactly 2
          | i == 3 = EA.Wild
          | otherwise = EA.Exactly 1
        y = EA.Exactly (if i == 2 then 2 else 1)
    fixture :: forall a. (BaseClass a, HasElementKeys a, ExBaseClass (HatBase a), Binary.Binary a)
            => String -> (IndexFields -> a) -> [IndexFields] -> IO ()
    fixture label wrap keys = do
        let rows :: [Alg Double (HatBase a)]
            rows = zipWith (\i k -> fromIntegral (1 + i `rem` 11) .@ Not :< wrap k)
                       [0 :: Int ..] keys
            input = EA.sigma rows id
            mapping = I.unionsMerge rows
            patterns = [("exact", keys !! 1), ("one", (wildcard, IndexKey 0, wildcard, wildcard)),
                        ("left", (wildcard,wildcard,EA.Exactly 2,EA.Exactly 1)),
                        ("right", (wildcard,wildcard,EA.Exactly 1,EA.Exactly 2)),
                        ("empty", (wildcard,IndexKey 999,wildcard,wildcard)),
                        ("all", wildcard)]
            save field actual expected = do
                unless (actual == expected && expected == actual) (fail (label ++ " " ++ field))
                record (label ++ "-" ++ field) $ Binary.encode
                    (Binary.encode actual, Binary.encode (EA.toList actual), show actual)
        check (label ++ " stores rows in a batch") (512,512) (columnarCounts input)
        forM_ patterns $ \(name, query) -> do
            let bp = wrap query
                select = EA.proj [HatNot :< bp]
                scalars alg = (EA.projNetNorm [HatNot :< bp] alg,
                               EA.balanceBy [Not :< bp] [Hat :< bp] alg)
                groups = concatMap (C.foldSelected [(HatNot,bp)] (flip (:)) []
                                    (\xs _ _ values -> values : xs) []) (Core.columnarBatches input)
            case name of
                "left" -> check (label ++ " concrete x excludes the stored wildcard")
                              2 (EA.norm (select input))
                "right" -> check (label ++ " rare y selects only its posting")
                               3 (EA.norm (select input))
                "empty" -> check (label ++ " no matching key") True (EA.isZero (select input))
                _ -> pure ()
            save name (select input) (select mapping)
            check (label ++ " projected term order " ++ name)
                (listPostings (select mapping)) (listPostings (select input))
            check (label ++ " indexed scalar " ++ name) (scalars mapping) (scalars input)
            check (label ++ " selected rows " ++ name)
                (EA.norm (select mapping)) (sum (concat groups))
            record (label ++ "-rows-" ++ name) (Binary.encode (scalars input, groups))
        let byBase a = (EA.balanceMapBy Just a, EA.netPairMapBy Just a)
            observed = byBase input
        check (label ++ " grouped balances") (byBase mapping) observed
        record (label ++ "-grouped-balances") (Binary.encode observed)
        rules <- requireRight (mkTransferTable
            [wrap (Sales, wildcard, wildcard, wildcard)
                .-> wrap (GrossProfit, wildcard, wildcard, wildcard) |% Relabel])
        transferred <- requireRight (transferEntries rules input)
        mapTransfer <- requireRight (transferEntries rules mapping)
        unless (EA.norm transferred > 0) (fail (label ++ " empty transfer"))
        save "transfer" transferred mapTransfer
        save "hat" ((EA..^) input) ((EA..^) mapping)
        save "bar" (EA.bar input) (EA.bar mapping)
        result <- requireRight (closingEntries input)
        reference <- requireRight (closingEntries mapping)
        save "closing" result reference

    boundaryFixture :: Int -> (Int, Int, Int) -> IO ()
    boundaryFixture size (first, other, empty) = do
        let label = "reverse index with " ++ show size ++ " rows"
            recordName name = "boundary-" ++ show size ++ "-" ++ name
            offsets = [0 .. size - 1]
            termAt i = valueAt i .@ Not :< keyAt i
            input = EA.sigma offsets termAt
            mapping = I.unionsMerge (map termAt offsets)
            batches = Core.columnarBatches input
            (ranked, _) = C.reverseIndexDetails size (\i -> let (k,_,_) = keyAt i in k)
        check (label ++ " uses the expected directory representation")
            (if usesDenseDirectory then Nothing else Just 32) ranked
        check (label ++ " has an absent key that collides with an occupied bucket") True
            (hash (IndexKey other) == hash (IndexKey (other + 1)))
        check (label ++ " packs every row") (size, size) (columnarCounts input)
        check (label ++ " has one packed batch") [size] (map C.batchSize batches)
        forM_ (exactQueries ++ partialQueries) $ \(name, query) -> do
            let observe alg =
                    ( listPostings (EA.proj [HatNot :< query] alg)
                    , EA.projNetNorm [HatNot :< query] alg
                    , EA.balanceBy [Not :< query] [Hat :< query] alg
                    )
                actual = observe input
                selected = List.foldl'
                    (C.foldSelected [(HatNot, query)] (flip (:)) [] visit)
                    Map.empty
                    batches
            check (label ++ " matches the map for " ++ name) (observe mapping) actual
            check (label ++ " selects in descending row order for " ++ name)
                (expectedFor query) selected
            record (recordName name) (Binary.encode (actual, selected))
        forM_ exactQueries $ \(name, query) -> do
            let visits = reverse (List.foldl' (C.foldExact query consValue) [] batches)
            check (label ++ " visits exact rows in descending order for " ++ name)
                (Map.findWithDefault [] query (expectedFor query)) visits
            record (recordName (name ++ "-visits")) (Binary.encode visits)
      where
        valueAt i = fromIntegral (i + 1) :: Double
        key i unit tag = (IndexKey i, unit, EA.Exactly (tag :: Int))
        filler = key (first + 1) Yen 1
        exact = key first Yen 1
        separate = key other Yen 1
        usesDenseDirectory = size < 131073
        extraCount
            | usesDenseDirectory = Map.size extraRows
            | otherwise          = 0
        keyAt i
            | i >= 2 && i < 2 + extraCount = Map.findWithDefault filler i extraRows
            | otherwise                    = Map.findWithDefault filler i markedRows
        exactQueries =
            [ ("exact", exact)
            , ("separate-bucket", separate)
            , ("intersection-miss", key first Amount 2)
            ]
        partialQueries =
            [ ("one-concrete-element", (IndexKey first, wildcard, wildcard))
            , ("two-concrete-elements", (IndexKey first, Yen, wildcard))
            , ("separate-concrete-element", (IndexKey other, wildcard, wildcard))
            , ("colliding-miss", (IndexKey (other + 1), wildcard, wildcard))
            , ("empty-bucket", (IndexKey empty, wildcard, wildcard))
            ]
        expectedFor query = grouped
            [ (valueAt i, basis)
            | (i, basis) <- Map.toDescList markedRows
            , i < size
            , matches query basis
            ]
        -- Reverse each cons list to expose the actual visit order for its key.
        visit acc _ basis values = Map.insert basis (reverse values) acc
        consValue values _ value = value : values
        markedRows :: Map.Map Int (IndexKey, CountUnit, EA.Wild Int)
        markedRows = Map.fromDistinctAscList
            [ (0, separate)
            , (1, exact)
            , (65532, key first Yen 2)
            , (65533, key first Amount 1)
            , (65534, exact)
            , (65535, exact)
            , (65536, separate)
            , (131068, key first Amount 1)
            , (131069, separate)
            , (131070, exact)
            , (131071, exact)
            , (131072, separate)
            ]

    -- Distinct 15-bit prefixes remain distinct at all the larger directory widths.
    -- Add these rows only to the fixtures that exercise the dense directory.
    extraRows = Map.fromDistinctAscList (zip [2 ..] (take 2304 (Map.elems extras)))
      where
        primary = fixturePrefix 49 (IndexKey 0)
        other = fixturePrefix 49 (IndexKey 2)
        empty = fixturePrefix 49 (IndexKey 4) `shiftR` 2
        extras = Map.fromList
            [ (prefix, (k, Yen, EA.Exactly (1 :: Int)))
            | i <- [8, 10 .. 32768]
            , let k = IndexKey i
            , let prefix = fixturePrefix 49 k
            , prefix < max primary other
            , prefix /= primary
            , prefix /= other
            , prefix `shiftR` 2 /= empty
            ]

    -- Search even keys so the corresponding odd keys can test hash collisions.
    rankedKey bucket = List.find inBucket [8, 10 .. 1048576]
      where inBucket i = fixturePrefix 47 (IndexKey i) == bucket

    -- Keep the observation inputs identical across index implementations.
    fixturePrefix bits k = (fromIntegral (hash k) * 0x9e3779b97f4a7c15 :: Word64) `shiftR` bits

checkPagedResidualGrowth :: IO ()
checkPagedResidualGrowth = do
    check "residual table grows across key pages without a map-backed opening"
        ((2400, 2400), [1200, 1200], 1200)
        (columnarCounts input, map C.batchSize (Core.columnarBatches input),
         Map.size (closingBits original))
    check "paged residual fixture adds to all previously inserted bases"
        (postingBits [(2, basis owner) | owner <- owners]) (closingBits updates)
    check "materialized bar preserves every updated key across page boundaries"
        expected reference
    check "paged bar preserves every updated key across page boundaries"
        reference (closingBits (EA.bar input))
  where
    owners = [1 .. 1200]
    basis owner = Not :< (Cash, 1, owner, Yen) :: HatBase TradeBase
    original = EA.sigma owners (\owner -> fromIntegral owner .@ basis owner) :: TradeLedger
    updates = EA.sigma (reverse owners) (\owner -> 2 .@ basis owner) :: TradeLedger
    input = original .+ updates
    expected = postingBits [(fromIntegral owner + 2, basis owner) | owner <- owners]
    reference = closingBits (EA.bar (Core.materialize input))

checkPackedExceptionalBar :: IO ()
checkPackedExceptionalBar =
    forM_ [ ("local aggregation", (2, "second"), 2, True)
          , ("streaming",       (3, "third"),  3, False) ] $
        \(name, infinityBase, width, local) -> do
            let input = EA.sigma (rows infinityBase) (uncurry I.Single)
                batches = Core.columnarBatches input
                packed = postingBits (concatMap readBatch batches)
                exceptional = postingBits
                    [ term Not focus (castWord64ToDouble nanFirst)
                    , term Hat focus 4
                    , term Not infinityBase (1/0)
                    , term Not focus 2
                    , term Hat infinityBase 1
                    , term Hat focus (castWord64ToDouble nanHat)
                    , term Not focus (castWord64ToDouble nanSecond)
                    , term Not infinityBase 5
                    , term Hat focus 6
                    , term Not focus 3
                    , term Hat infinityBase 2
                    ]
                expected = Map.union exceptional (postingBits [term Not finiteBase 5])
                reference = closingBits (EA.bar (Core.materialize input))
                actual = closingBits (EA.bar input)
            check (name ++ " exceptional fixture stores every term in one Packed")
                ((15, 15), [15]) (columnarCounts input, map C.batchSize batches)
            check (name ++ " exceptional fixture has two independent dictionary columns")
                [(8, [width, width], local), (7, [width, width], local)]
                (concatMap C.residualPositionShapes batches)
            check (name ++ " Packed positions keep both NaN payloads, infinity and finite terms in order")
                exceptional (Map.intersection packed exceptional)
            check (name ++ " map bar keeps exceptional pairs and reduces finite postings")
                expected reference
            check (name ++ " Packed bar matches the map bar bits by base and side")
                reference actual
  where
    focus = (1, "first")
    finiteBase = (1, "second")
    cancelledBase = (2, "first")
    nanFirst = 0x7ff8000000000005
    nanSecond = 0x7ff8000000000007
    nanHat = 0x7ff8000000000009
    term :: Hat -> (Int, String) -> Double -> (Double, HatBase (AccountTitles, Int, Text.Text, CountUnit))
    term side (owner, company) value = (value, side :< (Cash, owner, Text.pack company, Yen))
    -- The raw singleton is deliberate. The public constructor rejects the
    -- non-finite values, while sigma copies these terms into the batch.
    rows infinityBase =
        [ term Not focus (castWord64ToDouble nanFirst)
        , term Hat focus 4
        , term Not infinityBase (1/0)
        , term Not focus 2
        , term Hat infinityBase 1
        , term Hat focus (castWord64ToDouble nanHat)
        , term Not focus (castWord64ToDouble nanSecond)
        , term Not finiteBase 7
        , term Hat finiteBase 2
        , term Not cancelledBase 8
        , term Hat cancelledBase 8
        , term Not infinityBase 5
        , term Hat focus 6
        , term Not focus 3
        , term Hat infinityBase 2
        ]
    readBatch = reverse . C.foldBatch (\acc side basis value -> (value, side :< basis) : acc) []

checkPackedStreamingRounding :: IO ()
checkPackedStreamingRounding = do
    check "signed residual fixture packs both positions with independent sparse columns"
        (((14, 14), [14]), [(7, [3, 3], False), (7, [3, 3], False)])
        ((columnarCounts input, map C.batchSize batches), concatMap C.residualPositionShapes batches)
    check "signed residual fixture adds three Not terms and subtracts the large Hat term"
        (Just (map castDoubleToWord64 [large, 1, 1]), Just [castDoubleToWord64 large])
        (Map.lookup (basis Not focus) terms, Map.lookup (basis Hat focus) terms)
    check "rounding each signed addition loses the two unit terms"
        0 (((large + 1) + 1) - large)
    check "materialized bar keeps both unit terms and the signed residuals"
        expected reference
    check "streamed signed residuals match the map bar bits"
        reference (closingBits (EA.bar input))
  where
    large = 9007199254740992 :: Double
    focus = (1, "first")
    first = (1, "second")
    second = (2, "first")
    third = (3, "third")
    basis :: Hat -> (Int, String) -> HatBase (AccountTitles, Int, Text.Text, CountUnit)
    basis side (owner, company) = side :< (Cash, owner, Text.pack company, Yen)
    rows =
        [ ((focus, large), (focus, large))
        , ((focus,     1), (first,     2))
        , ((focus,     1), (second,    1))
        , ((first,     7), (first,     2))
        , ((second,    8), (second,    8))
        , ((third,     5), (third,     3))
        , ((first,     3), (first,     4))
        ]
    input = EA.sigma rows $ \((notKey, notAmount), (hatKey, hatAmount)) ->
        notAmount .@ basis Not notKey .+ hatAmount .@ basis Hat hatKey
    batches = Core.columnarBatches input
    terms = closingBits input
    expected = postingBits
        [ (2, basis Not focus)
        , (2, basis Not first)
        , (1, basis Hat second)
        , (2, basis Not third)
        ]
    reference = closingBits (EA.bar (Core.materialize input))

checkPackedDenseExactResiduals :: IO ()
checkPackedDenseExactResiduals = do
    check "exact residual fixture packs both positions with independent dense columns"
        (((12, 12), [12]), [(8, [2, 2], True), (4, [2, 2], True)])
        ((columnarCounts input, map C.batchSize batches), concatMap C.residualPositionShapes batches)
    check "same dense slot stores each finite component in order"
        (postingBits rows) (closingBits input)
    -- Rounding the three-component sum gives large. Its exact residual
    -- middle + 1 needs two more words because middle has an ULP above one.
    check "third component cannot fit in the low word" True
        (large + middle == large && middle + 1 == middle)
    check "two finite terms overflow only when their sum is rounded" (False, True)
        (isInfinite huge, isInfinite (huge + huge))
    check "map bar keeps the spill, finite overflow and two-word residuals exactly"
        expected reference
    check "dense Packed bar matches the exact map bar bits"
        reference (closingBits (EA.bar input))
  where
    spill = (1, "first")
    overflow = (1, "second")
    twoWords = (2, "first")
    large, middle, huge, rounding :: Double
    large = encodeFloat 1 120
    middle = encodeFloat 1 60
    huge = encodeFloat 1 1023
    rounding = encodeFloat 1 53
    basis :: Hat -> (Int, String) -> HatBase (AccountTitles, Int, Text.Text, CountUnit)
    basis side (owner, company) = side :< (Cash, owner, Text.pack company, Yen)
    rows =
        [ (large,    basis Not spill)
        , (huge,     basis Not overflow)
        , (rounding, basis Not twoWords)
        , (large,    basis Hat spill)
        , (middle,   basis Not spill)
        , (huge,     basis Hat overflow)
        , (1,        basis Not twoWords)
        , (middle,   basis Hat spill)
        , (huge,     basis Not overflow)
        , (1,        basis Not spill)
        , (1,        basis Not twoWords)
        , (rounding, basis Hat twoWords)
        ]
    input = EA.sigma rows (uncurry (.@))
    batches = Core.columnarBatches input
    expected = postingBits [(1, basis Not spill), (huge, basis Not overflow), (2, basis Not twoWords)]
    reference = closingBits (EA.bar (Core.materialize input))

checkPackedSparseResiduals :: IO ()
checkPackedSparseResiduals = do
    check "repeated sparse pairs occupy one Packed with two independent dictionaries"
        ((40, 40), [(20, [5, 5], False), (20, [5, 5], False)])
        (columnarCounts input, concatMap C.residualPositionShapes batches)
    check "repeated sparse pairs emit one group per complete base and no single rows"
        [ (Map.fromList [(Hat, 7), (Not, 7)], 0) ] (map callbacks batches)
    check "distinct sparse pairs keep the same shape and use the stream"
        ([(20, [5, 5], False)], [(Map.empty, 20)])
        (concatMap C.residualPositionShapes distinctBatches, map callbacks distinctBatches)
    check "a repeated pair after the first sixteen rows also selects sparse grouping"
        ([(20, [5, 5], False)], [(Map.singleton Not 19, 0)])
        (concatMap C.residualPositionShapes lateBatches, map callbacks lateBatches)
    check "sparse exceptional and rounding amounts are stored inside Packed"
        (postingBits inputRows) (closingBits input)
    check "sparse bar keeps exceptional pairs and the exact unit residual"
        (Map.union exceptional (postingBits [(2, basis Not rounding)]))
        (Map.filterWithKey retained reference)
    check "sparse pair bar matches the map bar bits"
        reference (closingBits (EA.bar input))
  where
    nanFirst = castWord64ToDouble 0x7ff8000000000005
    nanSecond = castWord64ToDouble 0x7ff8000000000007
    nanHat = castWord64ToDouble 0x7ff8000000000009
    large = encodeFloat 1 53
    focus = (1, "first")
    infinityKey = (2, "second")
    rounding = (3, "third")
    basis :: Hat -> (Int, String) -> HatBase (AccountTitles, Int, Text.Text, CountUnit)
    basis side (owner, company) = side :< (Cash, owner, Text.pack company, Yen)
    exceptionalRows side
        | side == Not = [(nanFirst, focus), (1/0, infinityKey), (2, focus),
                         (nanSecond, focus), (5, infinityKey), (3, focus)]
        | otherwise   = [(4, focus), (1, infinityKey), (nanHat, focus),
                         (6, focus), (2, infinityKey)]
    fill n = take n (cycle [(1, (4, "fifth")), (2, (5, "fourth")),
                           (3, (4, "fourth")), (4, (5, "fifth"))])
    orient side = map (Bifunctor.second (basis side))
    inputRows = orient Not (exceptionalRows Not ++ [(large, rounding), (1, rounding), (1, rounding)] ++ fill 11)
             ++ orient Hat (exceptionalRows Hat ++ [(large, rounding)] ++ fill 14)
    input = EA.sigma inputRows (uncurry I.Single)
    batches = Core.columnarBatches input
    distinct = [(owner, show other) | owner <- [1..5], other <- [1..5 :: Int], owner /= other]
    distinctBatches = Core.columnarBatches (EA.sigma distinct (\key -> (1 :: Double) .@ basis Not key))
    late = take 19 distinct ++ take 1 distinct
    lateBatches = Core.columnarBatches (EA.sigma late (\key -> (1 :: Double) .@ basis Not key))
    exceptional = postingBits (orient Not (exceptionalRows Not) ++ orient Hat (exceptionalRows Hat))
    retained key _ = Map.member key exceptional || key == basis Not rounding
    reference = closingBits (EA.bar (Core.materialize input))
    callbacks batch = runST $ do
        groups <- newSTRef (Map.empty :: Map.Map Hat Int)
        singles <- newSTRef (0 :: Int)
        C.foldBarBatch EA.addAccum EA.emptyAccum
            (\side _ _ -> modifySTRef' groups (Map.insertWith (+) side 1))
            (\_ _ _ -> modifySTRef' singles (+1)) batch
        (,) <$> readSTRef groups <*> readSTRef singles

-- Only the auxiliary labels distinguish the two streams' representatives.
-- All full hashes collide, including the retained base outside both streams.
checkOppositeStreams :: IO ()
checkOppositeStreams = do
    let keys = [(i, j) | i <- [1..5], j <- [1..5], i /= j]
        basis side label (i, j) = side :< (Tagged i label, Tagged j label)
        build side label values = EA.sigma (zip values keys) $ \(amount, key) ->
            I.Single amount (basis side label key)
        left :: Alg Double (HatBase (Tagged, Tagged))
        left = build Not "left" (repeat 3)
        right = build Hat "right" (repeat 3)
        disjoint = 7 .@ basis Not "outside" (8, 9)
        overlapKey = (2, 1)
        overlap = 7 .@ basis Not "overlap" overlapKey
        observe alg = (Binary.encode alg, show (listPostings alg), castDoubleToWord64 (EA.norm alg))
        dimensions = concatMap C.residualPositionShapes . Core.columnarBatches
        probe absent = runST $ do
            let steps = concatMap
                    (C.barSteps EA.addAccum EA.emptyAccum (\_ _ _ -> pure ()) (\_ _ _ -> pure ()))
                    (Core.columnarBatches (left .+ right))
            C.withoutOppositeStreams steps (pure Nothing) $ \_ verify -> Just <$> verify (pure . absent)
    check "opposite sparse streams have distinct bases with a single hash"
        (20, 1) (length (List.nub keys), length (List.nub (map (hash . basis Not "left") keys)))
    check "equal stream bases have observably different labels" (True, False)
        (basis Not "left" (1, 2) == basis Not "right" (1, 2),
         show (basis Not "left" (1, 2)) == show (basis Not "right" (1, 2)))
    check "each stream occupies two varying columns"
        [(20, [5,5], False), (20, [5,5], False)] (dimensions (left .+ right))
    check "the pair can be omitted only when its bases are absent"
        (Just True, Just False) (probe (const True), probe (/= EA.base (basis Not "" overlapKey)))
    let changed = build Hat "right" (replicate 4 3 ++ [2] ++ repeat 3)
        infinite = build Hat "right" (replicate 4 3 ++ [1/0] ++ repeat 3)
        moved = EA.sigma (take 4 keys ++ [(9, 9)] ++ drop 5 keys) $ \key ->
            I.Single 3 (basis Hat "right" key)
        -- A permutation outside the exceptional key prevents selection of
        -- the candidate pair and keeps the first representative of every base.
        ordinary = EA.sigma (reverse keys) $ \key -> I.Single 3 (basis Not "left" key)
        labelledKey tag coords = EA.base (basis Not tag coords)
        outside = (labelledKey "outside" (8, 9), Core.NotOne 7)
        atRight = labelledKey "right" overlapKey
        inputDisjoint = (left .+ disjoint) .+ right
        retained pairs = observe
            (Core.linerFromMap (HashMap.fromList pairs) :: Alg Double (HatBase (Tagged, Tagged)))
    check "disjoint colliding input stores both packed sides and one loose posting"
        ([(20, [5,5], False), (20, [5,5], False)], [[Not], [Hat]], (40, 41))
        (dimensions inputDisjoint,
         [List.nub (C.foldBatch (\xs side _ _ -> side:xs) [] batch)
         | batch <- Core.columnarBatches inputDisjoint],
         columnarCounts inputDisjoint)
    check "colliding disjoint inputs cancel and retain one table key"
        (Core.CancelledStreams False, 1) (fst (Core.barWithRoute inputDisjoint))
    check "an unrelated colliding base keeps its bytes, term order and norm"
        ((Core.CancelledStreams False, 1), observe (EA.bar (Core.materialize inputDisjoint)))
        (fst (Core.barWithRoute inputDisjoint), observe (EA.bar inputDisjoint))
    check "colliding disjoint inputs leave exactly the outside balance"
        ((Core.CancelledStreams False, 1), retained [outside])
        (fst (Core.barWithRoute inputDisjoint), observe (EA.bar inputDisjoint))
    forM_ [("overlap", overlap, right, 20, [(atRight, Core.NotOne 7)]),
           ("late amount mismatch", disjoint, changed, 21, [outside, (atRight, Core.NotOne 1)]),
           ("late key mismatch", disjoint, moved, 22, [outside, (labelledKey "left" overlapKey, Core.NotOne 3),
                                                     (labelledKey "right" (9, 9), Core.HatOne 3)]),
           ("nonfinite amount", disjoint, infinite, 21,
                [outside, (atRight, Core.pairAppend (Core.HatOne (1/0)) (Core.NotOne 3))])]
            $ \(name, third, second, tableKeys, expected) -> do
        let input = (left .+ third) .+ second
            net first = EA.bar ((first .+ third) .+ second)
        check (name ++ " two packed side positions")
            [[(Not,20)], [(Hat,20)]]
            [Map.toList (C.foldBatch (\counts h _ _ -> Map.insertWith (+) h (1 :: Int) counts)
                                      Map.empty batch) | batch <- Core.columnarBatches input]
        check (name ++ " replays with all distinct keys")
            (Core.ReplayedStreams False, tableKeys) (fst (Core.barWithRoute input))
        check (name ++ " preserves representative, encoded order and norm")
            (observe (net ordinary)) (observe (net left))
        check (name ++ " equals the hand-written residuals") (retained expected) (observe (net left))
    let withNan bits = replicate 4 3 ++ [castWord64ToDouble bits] ++ repeat 3
        hatNan = 0x7ff8000000000005
        notNan = 0x7ff8000000000007
        nanReadout alg = (map (Bifunctor.first castDoubleToWord64) (listPostings alg), Binary.encode alg)
    forM_ [("NaN on one side", repeat 3, [[], [hatNan]]),
           ("NaN on both sides", withNan notNan, [[notNan], [hatNan]])] $
            \(name, notValues, payloads) -> do
        let input = build Not "shared" notValues .+ build Hat "shared" (withNan hatNan)
            batches = Core.columnarBatches input
            rows = [reverse (C.foldBatch (\xs h k v -> (h,k,v) : xs) [] batch) | batch <- batches]
            ((route, used), result) = Core.barWithRoute input
            reference = nanReadout (EA.bar (Core.materialize input))
        check (name ++ " has matching keys in two opposite 20-row positions")
            [[(h, labelledKey "shared" k) | k <- keys] | h <- [Not, Hat]]
            [[(h,k) | (h,k,_) <- col] | col <- rows]
        check (name ++ " stores the NaN payloads outside the sampled rows")
            [map ((,) (4 :: Int)) ps | ps <- payloads]
            [[(i,castDoubleToWord64 v) | (i,(_,_,v)) <- zip [0..] col, isNaN v] | col <- rows]
        check (name ++ " replays both streams") (Core.ReplayedStreams False, 20) (route, used)
        check (name ++ " preserves term bits, order and bytes")
            (reference, reference) (nanReadout result, nanReadout (EA.bar input))

type StreamKey = (Text.Text, Text.Text)
type StreamLedger = Alg Double (HatBase StreamKey)
type StreamColumn = (Hat, [(StreamKey, Double)])

-- Net the input lists on each side before rounding. The map supplies the
-- native wire framing and traversal order, including for a single survivor.
streamReference :: [StreamColumn] -> StreamLedger
streamReference columns
    | HashMap.null balances = I.Zero
    | otherwise = Core.linerFromMap balances
  where
    sides = Map.fromListWith (flip (++))
        [((key, side), [value]) | (side, rows) <- columns, (key, value) <- rows]
    sideTotal side key = List.foldl' (flip EA.addAccum) EA.emptyAccum
                         (Map.findWithDefault [] (key, side) sides)
    balance key = case EA.signAccum net of
        Just GT -> [(key, Core.NotOne (EA.roundAccum net))]
        Just LT -> [(key, Core.HatOne (EA.roundAccum (EA.negateAccum net)))]
        _ -> []
      where net = EA.mergeAccum (sideTotal Not key) (EA.negateAccum (sideTotal Hat key))
    balances = HashMap.fromList (concatMap balance (List.nub (map fst (Map.keys sides))))

checkBarRoutes :: IO ()
checkBarRoutes = do
    let fromKeys ks = EA.fromList [1 .@ basis k | k <- ks] :: Ledger
        basis i = Not :< (Sales, Tagged 0 "", i, Yen)
        mapped n = fromKeys [1..n]
        direct = (Core.MapBar, 0)
        table n = (Core.OrdinaryBar, n)
        column = EA.sigma [1..20] (\i -> 1 .@ basis i)
        collision tag ks = EA.fromList
            [1 .@ Not :< (Cash,Tagged i tag,k,Yen) | (i,k) <- ks]
        common = [(i,i) | i <- [3..11]]
        newer = collision "new" ((1,1):(2,1):common)
        older = collision "old" ((1,1):common)
    forM_ [ ("ratio equal", direct, [mapped 320, mapped 10])
          , ("ratio below", table 320, [mapped 320, mapped 9])
          , ("ratio reversed", direct, [mapped 10, mapped 320])
          , ("capacity equal", direct, [mapped 16384, mapped 16384])
          , ("capacity above", table 16385, [mapped 16384, mapped 16385])
          , ("recount", direct, replicate 40 (mapped 1000))
          , ("disjoint", table 48000,
             [fromKeys [n+1..n+12000] | n <- [0,12000,24000,36000]])
          , ("mixed", table 20, [mapped 10, mapped 10, column])
          , ("collision", table 11, [newer,older])
          ] $ \(name,expected,notes) ->
        check ("bar notes route " ++ name) expected
            (fst (Core.barWithRoute (EJ.toAlg (noteBook notes))))
    forM_ [(15, Core.OrdinaryBar), (16, cancelled)] $ \(n, route) ->
        run ("candidate boundary " ++ show n) route n 0
            [(Not, take n single), (Hat, take n single)]
    check "each repeated key occupies two rows on each side"
        (replicate 64 (2 :: Int)) (Map.elems (Map.fromListWith (+) [(k,1) | (k,_) <- repeated]))
    run "repeated keys on matching rows" cancelled 64 0 [(Hat, repeated), (Not, repeated)]
    check "late permutation has the same multiset but different rows"
        (True, False) (sort repeated == sort permuted, repeated == permuted)
    run "same multiset with a late permutation" (Core.ReplayedStreams False) 64 0
        [(Hat, repeated), (Not, permuted)]
    check "zero-row fixture contains exactly one zero per side" 1
        (length (filter ((== 0) . snd) withZero))
    run "stored zero on opposite sides" cancelled 64 0 [(Not, withZero), (Hat, withZero)]
    check "two finite amounts overflow ordinary Double addition" (True, True)
        (all (not . isInfinite . snd) huge, isInfinite (1e308 + 1e308 :: Double))
    run "overflowing side totals in row order" cancelled 64 0 [(Not, huge), (Hat, huge)]
    run "overflowing side totals in reverse order" Core.OrdinaryBar 64 0
        [(Not, huge), (Hat, reverse huge)]
    forM_ [63,64] $ \n -> do
        let retained = take n outside
        run ("survivor boundary " ++ show n) (Core.CancelledStreams True) (64+n) n
            [(Not, repeated), (Hat, repeated), (Not, retained)]
        let orderedKeys = HashMap.keys (HashMap.fromList retained)
        forM_ [("alternating", take n (cycle [Hat, Not])),
               ("consecutive", replicate 32 Not ++ replicate (n-32) Hat)] $ \(order, sides) -> do
            let name = "mixed survivors " ++ order ++ " " ++ show n
                rows = zip3 sides orderedKeys [1..]
                balances h = [(k,v) | (side,k,v) <- rows, side == h]
                columns = [(Not, repeated), (Hat, repeated), (Hat, balances Hat), (Not, balances Not)]
            check (name ++ " reference traversal")
                [(v,h :< k) | (h,k,v) <- rows] (foldPostings (streamReference columns))
            run name (Core.CancelledStreams True) (64+n) n columns
    run "late mismatch after growing the remaining table" (Core.ReplayedStreams True) 128 65
        [(Not, repeated), (Hat, changed), (Not, outside)]
    -- The table starts with 32 slots, then grows to 65 and 131. Two full
    -- passes in separate positions update the same keys across those grows.
    check "distinct upper hash bits share a home slot after growth" True $
        or [x /= y && hash x `mod` 131 == hash y `mod` 131 &&
            hash x `shiftR` 8 /= hash y `shiftR` 8 | (x,_) <- outside, (y,_) <- outside]
    run "spread hashes updated across table growth" (Core.CancelledStreams True) 128 64
        [(Not, repeated), (Hat, repeated), (Hat, outside), (Not, [(k,7) | (k,_) <- outside]),
         (Not, take 2 outside), (Not, take 2 outside)]
  where
    cancelled = Core.CancelledStreams False
    keys prefix = [(text (i `mod` 16), text ((3*i + 1 + i `div` 16) `mod` 16))
                  | i <- [0..63 :: Int]]
      where text i = Text.pack (prefix ++ show i)
    single = [(k,3) | k <- keys "pair"]
    outside = [(k,2) | k <- keys "other"]
    repeated = concatMap (replicate 2) single
    permuted = take 2 repeated ++ reverse (take 4 (drop 2 repeated)) ++ drop 6 repeated
    withZero = zipWith (\i (k,v) -> (k, if i == (4 :: Int) then 0 else v)) [0..] repeated
    changed = zipWith (\i (k,v) -> (k, if i == (4 :: Int) then 2 else v)) [0..] repeated
    huge = [(k,1e308) | (k,_) <- repeated]

    build (side, rows) = EA.sigma rows $ \(key,v) ->
        let basis = side :< key
        in if v == 0 then Core.Small C.Leaf (Vector.singleton (C.Term v basis)) else v .@ basis
    run name route distinct survivors columns = do
        let input = List.foldl' (.+) I.Zero (map build columns)
            batches = Core.columnarBatches input
            stored = [reverse (C.foldBatch (\xs h k v -> (h,k,v):xs) [] b) | b <- batches]
            source = [[(h,k,v) | (k,v) <- rows] | (h,rows) <- columns]
            reference = streamReference columns
            readout x = (listPostings x, Binary.encode x, castDoubleToWord64 (EA.norm x))
            ((decision, tableKeys), result) = Core.barWithRoute input
            expectedKeys = case route of
                Core.CancelledStreams _ -> length (List.nub [k | (_, rows) <- drop 2 columns, (k,_) <- rows])
                _ -> distinct
        check (name ++ " positions and row counts")
            (map (pure . length . snd) columns)
            [[n | (n,_,_) <- C.residualPositionShapes b] | b <- batches]
        check (name ++ " column sides, keys and values") source stored
        check (name ++ " distinct input bases") distinct
            (length (List.nub [k | col <- stored, (_,k,_) <- col]))
        check (name ++ " reference survivor count") survivors (length (listPostings reference))
        check (name ++ " keys in residual table") expectedKeys tableKeys
        check (name ++ " route") route decision
        check (name ++ " residual storage") (if survivors >= 64 then survivors else 0, survivors)
            (columnarCounts result)
        when (survivors == 63) $
            check (name ++ " retains the residual map") True $
                case result of
                    Core.Liner {} -> True
                    _ -> False
        when (survivors >= 64) $
            check (name ++ " packed row traversal") [foldPostings reference]
                [reverse (C.foldBatch (\xs h k v -> (v,h :< k) : xs) [] batch)
                | batch <- Core.columnarBatches result]
        check (name ++ " observed result") (readout reference) (readout result)
        check (name ++ " public bar result") (readout reference) (readout (EA.bar input))

checkClosingAndBar :: IO ()
checkClosingAndBar = do
    check "closing model stores two rows with a constant title and varying owner"
        ([4], [[posting 9 Not Sales 1, posting 4 Not Cash (-1)],
               [posting 2 Not Sales 2, posting 3 Not Cash (-1)]])
        (map C.batchSize modelBatches, concatMap batchRows modelBatches)
    check "closing joins two packed batches" ((8, 8), [4, 4])
        (columnarCounts joined, map C.batchSize (Core.columnarBatches joined))
    check "closing joined input repeats a side, shares a base across sides, and cancels Sales 2"
        [[4, 6], [9], [3], [2], [2]]
        (map (onSide joined) [notPurchases, notSales, hatSales, notSalesTwo, hatSalesTwo])
    check "closing update adds one term on an existing side outside the batches"
        ((8, 9), [4, 4], [9, 5])
        (columnarCounts updated, map C.batchSize (Core.columnarBatches updated),
         onSide updated notSales)
    check "closing opening balance is stored in a Liner" True $
        case opening of
            Core.Liner {} -> True
            _ -> False
    check "closing mixed period combines a two-term map with a packed batch"
        ((4, 6), [11])
        (columnarCounts mixed, onSide mixed (snd (posting 0 Not RetainedEarnings 1)))
    check "closing non-target batch contains only excluded account titles"
        ((2, 2), [Nothing, Nothing])
        (columnarCounts assets, map (closingSide . getAccountTitle . snd) (foldPostings assets))
    check "closing varying title shares a position across eligible and excluded titles"
        ([[posting 8 Not Sales 1], [posting 3 Not Cash 1], [posting 2 Not Purchases 1]],
         (3, 3))
        (concatMap batchRows (Core.columnarBatches varyingTitle), columnarCounts varyingTitle)
    check "closing hand-worked cost and revenue input stays Small with four terms"
        (True, (0, 4)) (isSmall small, columnarCounts small)
    check "closing empty input is Zero" True $
        case empty of
            Core.Zero -> True
            _ -> False
    (modelEntries, modelBalance) <- checkClosingObservations "reference-shaped batch" model
    check "hand-worked closing revenue at two owners"
        (grouped [ posting 9 Hat Sales 1, posting 9 Not RetainedEarnings 1
                 , posting 2 Hat Sales 2, posting 2 Not RetainedEarnings 2 ])
        (grouped (foldPostings modelEntries))
    check "hand-worked closing balance for two owners"
        (grouped [ posting 7 Not Cash (-1)
                 , posting 9 Not RetainedEarnings 1, posting 2 Not RetainedEarnings 2 ])
        (grouped (foldPostings modelBalance))
    (smallEntries, smallBalance) <- checkClosingObservations "Small" small
    check "hand-worked cost and negative revenue close to the same side in source order"
        (grouped [ posting 7 Hat Purchases 1, posting 7 Hat RetainedEarnings 1
                 , posting 4 Not Sales 1, posting 4 Hat RetainedEarnings 1 ])
        (grouped (foldPostings smallEntries))
    check "hand-worked closing balance for cost and negative revenue"
        (grouped [posting 1 Not Cash 1, posting 11 Hat RetainedEarnings 1])
        (grouped (foldPostings smallBalance))
    (joinedEntries, joinedBalance) <- checkClosingObservations "Joined" joined
    check "cancelled Sales 2 emits no reversal and leaves no balance"
        (replicate 4 [])
        [ onSide joinedEntries notSalesTwo, onSide joinedEntries hatSalesTwo
        , onSide joinedBalance notSalesTwo, onSide joinedBalance hatSalesTwo ]
    forM_ [ ("Updated", updated), ("opening map and packed current period", mixed)
          , ("varying account title", varyingTitle), ("Zero", empty) ] $ \(name, input) ->
        checkClosingObservations name input
    (assetEntries, _) <- checkClosingObservations "excluded account batch" assets
    check "excluded account batch emits no entries" True (EA.isZero assetEntries)
  where
    model = EA.sigma
        [ [posting 9 Not Sales 1, posting 4 Not Cash (-1)]
        , [posting 2 Not Sales 2, posting 3 Not Cash (-1)] ] row
    modelBatches = Core.columnarBatches model
    right = EA.sigma
        [ [posting 3 Hat Sales 1, posting 4 Not Purchases 1]
        , [posting 2 Hat Sales 2, posting 6 Not Purchases 1] ] row
    joined = model .+ right
    updated = joined .+ 5 .@ notSales
    opening = directMapReference [[posting 11 Not RetainedEarnings 1, posting 12 Not Cash 1]]
    mixed = opening .+ model
    assets = EA.sigma [posting 2 Not Cash 1, posting 3 Not Cash 2] (uncurry (.@))
    varyingTitle = EA.sigma
        [posting 8 Not Sales 1, posting 3 Not Cash 1, posting 2 Not Purchases 1]
        (uncurry (.@))
    small = row [posting 6 Not Sales 1, posting 10 Hat Sales 1,
                 posting 7 Not Purchases 1, posting 1 Not Cash 1]
    empty = I.Zero
    notPurchases = snd (posting 0 Not Purchases 1)
    notSales = snd (posting 0 Not Sales 1)
    hatSales = snd (posting 0 Hat Sales 1)
    notSalesTwo = snd (posting 0 Not Sales 2)
    hatSalesTwo = snd (posting 0 Hat Sales 2)
    onSide ledger basis = Map.findWithDefault [] basis (grouped (foldPostings ledger))
    isSmall Core.Small {} = True
    isSmall _ = False

-- A stored zero survives in a loose map inside Blocks. This exercises the
-- transfer's group fold even though checked posting construction drops zeros.
checkTransferZeroSide :: IO ()
checkTransferZeroSide = do
    let basis = (Sales, Tagged 1 "", 1, Yen)
        unknown = (AccountTitle, Tagged 1 "", 1, Yen)
        terms = [posting 3 Not Sales 1, posting 2 Not Sales 1]
        stored = Core.linerFromMap (HashMap.fromList [(basis, Core.HatOne 0),
                                                      (unknown, Core.NotOne 0)])
        packed = EA.sigma terms (uncurry (.@)) .+ stored
        mapped = I.unionsMerge [Core.sigmaMap terms (uncurry (.@)), stored]
        sides = Core.foldColumnGroups Nothing (\_ _ -> True) (flip (:)) []
                    (\xs side bp vs -> (side,bp,vs) : xs) [] packed
    check "transfer selects stored zero-only side groups alongside packed sales"
        True (columnarCounts packed == (2,2) && (Hat,basis,[0]) `elem` sides
              && (Not,unknown,[0]) `elem` sides)
    rules <- requireRight (mkTransferTable
        [(wildcard,wildcard,1,Yen) .-> (GrossProfit,wildcard,2,Yen) |% Relabel])
    expected <- requireRight (transferEntries rules mapped)
    actual <- requireRight (transferEntries rules packed)
    check "zero-only unclassified base is skipped and the nonzero side transfers"
        [5,5] (sort (map fst (listPostings expected)))
    check "transfer of a group with a zero-only side agrees with the map"
        (listPostings expected) (listPostings actual)

checkClosingRounding :: IO ()
checkClosingRounding = do
    check "closing bar rounding fixture spans two cash batches"
        ((4, 4), [2, 2], Just [large, 1, 1])
        (columnarCounts input, map C.batchSize (Core.columnarBatches input),
         Map.lookup focus (grouped (foldPostings input)))
    check "closing bar rounding fixture changes under a naive Double fold"
        True (((large + 1) + 1) /= (large + (1 + 1)))
    (_, actual) <- checkClosingObservations "closing bar rounds once" input
    referenceEntries <- requireRight (closingEntries reference)
    check "closing bar residual bits match the materialized path"
        (closingBits (EA.bar (reference .+ referenceEntries))) (closingBits actual)
    check "closing bar residual rounds to the next representable Double"
        (Just [castDoubleToWord64 (large + 2)]) (Map.lookup focus (closingBits actual))
  where
    large = 9007199254740992 :: Double
    focus = snd (posting 0 Not Cash 1)
    first = EA.sigma [posting large Not Cash 1, posting 1 Not Cash 1] (uncurry (.@))
    second = EA.sigma [posting 1 Not Cash 1, posting 7 Not Cash 2] (uncurry (.@))
    input = first .+ second
    reference = Core.materialize input

newtype BadClosingTitle = BadClosingTitle AccountTitles deriving (Eq, Ord, Show, Generic)

instance Hashable BadClosingTitle

instance Element BadClosingTitle where
    wildcard = BadClosingTitle wildcard

instance AccountVocabulary BadClosingTitle where
    vocabSpec (BadClosingTitle title) = accountSpec title
    closingTarget = BadClosingTitle AccountTitle

instance ExBaseClass (HatBase (BadClosingTitle, Int)) where
    type TitleOf (HatBase (BadClosingTitle, Int)) = BadClosingTitle

checkClosingFailures :: IO ()
checkClosingFailures = do
    check "closing error fixture keeps malformed postings alongside four packed terms"
        ((4, 7), Just [True], Just [True, False], Just [1e308, 1e308],
         Just [Just EA.NegativeValue])
        (columnarCounts combined, map isNaN <$> Map.lookup nanBasis terms,
         map isInfinite <$> Map.lookup infinityBasis terms, Map.lookup overflowBasis terms,
         map EA.valueError <$> Map.lookup negativeBasis terms)
    check "closing error fixture overflows only when finite terms are totaled"
        True (not (isInfinite huge) && isInfinite (huge + huge))
    forM_ [ ("negative value", negativeBasis, valid .+ negative)
          , ("finite overflow", overflowBasis, amounts)
          , ("infinity takes precedence over overflow", infinityBasis, infinity .+ amounts)
          , ("earlier NaN takes precedence over infinity, overflow, and a negative value",
             snd (posting 0 Not Sales 1), combined) ] $ \(name, basis, input) -> do
        let result = Bifunctor.first observeClosingFailure . closingEntries
            reference = result (Core.materialize input)
        check ("closing " ++ name ++ " in reference") (Left (ClosingBalance basis)) reference
        check ("closing " ++ name ++ " agrees with reference") reference (result input)
    let cancellations = [posting 7 Not Sales 1, posting 7 Hat Sales 1,
                         posting 5 Not Sales 2, posting 5 Hat Sales 2]
        exceptional = [I.Single (1/0) (snd (posting 0 side Sales k))
                      | k <- [2,1], side <- [Hat,Not]]
        inputs = map (uncurry (.@)) cancellations ++ exceptional
        packed = EA.sigma inputs id
        mapped = Core.sigmaMap inputs id
        failure = Bifunctor.first observeClosingFailure . closingEntries
    check "closing packs all finite and infinite terms" (8,8) (columnarCounts packed)
    check "two eligible groups cancel their finite terms" True
        (EA.isZero (EA.bar (Core.sigmaMap cancellations (uncurry (.@)))))
    check "closing error order on cancelling groups with infinity on both sides"
        (Left (ClosingBalance (snd (posting 0 Not Sales 1)))) (failure mapped)
    check "columnar closing reports the map's first invalid key"
        (failure mapped) (failure packed)
    check "closing invalid target fixture packs valid sales alongside an invalid posting"
        ((2, 3), [(BadClosingTitle Sales, False), (BadClosingTitle Sales, False),
                  (BadClosingTitle Sales, True)])
        (columnarCounts badTarget, sort
            [(getAccountTitle basis, isInfinite amount) | (amount, basis) <- foldPostings badTarget])
    forM_ [badTarget, Core.materialize badTarget] $ \input ->
        case closingEntries input of
            Left (InvalidClosingTarget title violation) ->
                check "closing invalid target precedes the non-finite posting"
                    (BadClosingTitle AccountTitle, ClosingTargetIsWildcard) (title, violation)
            other -> fail ("unexpected invalid-target result: " ++ show other)
    check "closing exceptional bar fixture stores two NaN payloads and an infinity"
        ((2, 5), Just [nanBits, castDoubleToWord64 2, otherNanBits], Just [castDoubleToWord64 (1/0)])
        (columnarCounts assetInput, Map.lookup cashOne (closingBits assetInput),
         Map.lookup cashTwoHat (closingBits assetInput))
    expectedEntries <- requireRight (closingEntries (Core.materialize assetInput))
    actualEntries <- requireRight (closingEntries assetInput)
    check "closing skips invalid amounts on excluded bases" [True, True]
        (map EA.isZero [expectedEntries, actualEntries])
    check "closing bar preserves each exceptional pair and its original amount bits"
        (closingBits (EA.bar (Core.materialize assetInput .+ expectedEntries)))
        (closingBits (EA.bar (assetInput .+ actualEntries)))
  where
    huge = 1e308 :: Double
    nanBits = 0x7ff8000000000005
    otherNanBits = 0x7ff8000000000007
    nanBasis = snd (posting 0 Hat Sales 1)
    infinityBasis = snd (posting 0 Not Sales 2)
    overflowBasis = snd (posting 0 Not Sales 3)
    negativeBasis = snd (posting 0 Not Sales 4)
    valid = EA.sigma [posting 2 Not Sales 1, posting 3 Not Sales 2] (uncurry (.@))
    amounts = EA.sigma
        [posting huge Not Sales 3, posting huge Not Sales 3,
         posting 2 Not Sales 1, posting 3 Not Sales 2] (uncurry (.@))
    infinity = I.Single (1/0) infinityBasis
    negative = I.Single (-1) negativeBasis
    combined = infinity .+ amounts .+ I.Single (castWord64ToDouble nanBits) nanBasis .+ negative
    terms = grouped (foldPostings combined)
    sales owner = Not :< (BadClosingTitle Sales, owner)
    badTarget = EA.sigma [1, 2] (\owner -> (2 :: Double) .@ sales owner)
        .+ I.Single (1/0) (sales (1 :: Int))
    cashOne = snd (posting 0 Not Cash 1)
    cashTwoHat = snd (posting 0 Hat Cash 2)
    assetBatch = EA.sigma [posting 2 Not Cash 1, posting 3 Not Cash 2] (uncurry (.@))
    assetInput = I.Single (castWord64ToDouble nanBits) cashOne .+ assetBatch
        .+ I.Single (castWord64ToDouble otherNanBits) cashOne .+ I.Single (1/0) cashTwoHat

newtype BucketKey = BucketKey Int deriving (Eq, Ord, Show)
instance Hashable BucketKey where
    hash (BucketKey k) = k
    hashWithSalt salt (BucketKey k) = hashWithSalt salt k
instance Element BucketKey where wildcard = BucketKey (-1)

-- Fixed outputs exercise sign conversion and make the mapping repeatable
-- across processes. All directory sizes used by the compact index fit in Int.
checkHashBuckets :: IO ()
checkHashBuckets = do
    let hashes = [0, 1, -1, 8192, 65536]
    check "stable SplitMix64 bucket numbers" [0, 44324, 92576, 7901, 105835]
        (map (C.hashBucket 47) hashes)
    forM_ [0..31] $ \bits -> do
        let width = 1 `shiftL` bits :: Integer
            buckets = map (toInteger . C.hashBucket (64-bits)) (minBound : maxBound : hashes)
        check ("bucket bounds at " ++ show bits ++ " bits") True
            (all (\k -> 0 <= k && k < width) buckets)
    let maxLength keys = maximum (Map.fromListWith (+)
            [(C.hashBucket 48 k, 1 :: Int) | k <- keys])
        rows = [0 .. 99999]
        -- The inverse multipliers also exercise strides that collapse under
        -- either of the single-multiplication bucket functions.
        strides = [1, 3, 64, 4096, 8192, 65536, 1000003]
               ++ map fromIntegral ([0xf1de83e19937733d, 0xdc56e6f5090b32d9] :: [Word64])
    forM_ strides $ \step ->
        check ("bounded bucket length for stride " ++ show step) True
            (maxLength (map (*step) rows) <= 16)
    check "bounded bucket length for upper-bit changes" True
        (maxLength [(i `xor` (i `shiftR` 1)) `shiftL` 16 | i <- rows] <= 16)

-- Inspect the allocated directory and the matching offsets from that index.
checkIndexDirectories :: IO ()
checkIndexDirectories = do
    let (_, empty) = C.reverseIndexDetails 0 (\_ -> error "empty row read")
        (_, single) = C.reverseIndexDetails 1 (const (4 :: Int))
    check "empty index" [] (empty (0 :: Int))
    check "singleton hit" [0] (single 4)
    check "singleton miss" [] (single 5)
    forM_ [(65535,16,49), (65536,32,48)] $ \(n,width,shift) -> do
        -- Place one key in the first mask and two in the second. The
        -- missing key selects an unset bit between the two occupied bits.
        let keyIn bucket = BucketKey <$> List.find (\k -> C.hashBucket shift k == bucket) [0..2000000]
        case traverse keyIn [0, 64, 127, 65] of
            Just [first, bit0, bit63, missing] -> do
                let at i | i == 0 = first
                         | even i = bit0
                         | otherwise = bit63
                    (ranked, query) = C.reverseIndexDetails n at
                check ("ranked offset width at " ++ show n) (Just width) ranked
                check "ranked first mask" [0] (query first)
                check "ranked bit 0" (reverse [2,4..n-1]) (query bit0)
                check "ranked bit 63" (reverse [1,3..n-1]) (query bit63)
                check "ranked missing bit" [] (query missing)
            _ -> fail "missing ranked directory fixture key"

-- Each read supplies the payload at run time, even for equal keys.
{-# NOINLINE freshOrderKey #-}
freshOrderKey :: IORef Int -> IO Tagged
freshOrderKey ref = readIORef ref >>= \i -> evaluate (Tagged i "key")

checkStorageOrder :: IO ()
checkStorageOrder = do
    ref <- newIORef 0
    shared <- freshOrderKey ref
    fresh <- replicateM 512 (freshOrderKey ref)
    let queries = [(shared,wildcard), wildcard, (shared,Yen), (Tagged 99 "missing",Yen)]
        decimalRow (i,k) = fractional i .@ Not :< base .+ debit .@ Hat :< base
          where
            base = (k, if even i then Yen else Dollar)
            debit = if even i then 0.2 else 0.1
        fractional :: Int -> Double
        fractional i | i < 171 = 0.1
                     | i < 342 = 0.2
                     | otherwise = 0.7
        build keys = EA.sigma (zip [0..511] keys) decimalRow
        fixed = build (replicate 512 shared)
        boxed = build fresh
        dimensions ledger = [(n,cs) | b <- Core.columnarBatches ledger,
                                      (n,cs,_) <- C.residualPositionShapes b]
        public ledger = [Binary.encode (EA.balanceBy [Not :< q] [Hat :< q] ledger) | q <- queries]
            ++ [Binary.encode (EA.projNetNorm [HatNot :< q] ledger) | q <- queries]
            ++ [Binary.encode (EA.norm (EA.proj [HatNot :< q] ledger)) | q <- queries]
            ++ [Binary.encode (EA.toList (EA.proj [HatNot :< q] ledger)) | q <- queries]
            ++ [Binary.encode (EA.balanceMapBy (Just . snd) ledger),
                Binary.encode (EA.netPairMapBy (Just . snd) ledger), Binary.encode (EA.bar ledger),
                Binary.encode (EA.toList ledger)]
    check "shared key was folded at both positions" (replicate 2 (512,[2])) (dimensions fixed)
    check "separate keys occupy boxed columns at both positions" (replicate 2 (512,[2,1])) (dimensions boxed)
    check "fractional public bytes across storage" (public boxed) (public fixed)
    compareFolds queries (shared,Yen) (Core.columnarBatches boxed) (Core.columnarBatches fixed)

    let whole ks = EA.sigma (zip [0..511] ks) $ \(i,k) -> fractional i .@ Not :< k
        fixedWhole = whole (replicate 512 shared)
        boxedWhole = whole fresh
    check "opaque shared base is fixed" [(512,[])] (dimensions fixedWhole)
    check "opaque equal bases are boxed" [(512,[1])] (dimensions boxedWhole)
    compareFolds [shared,wildcard] shared (Core.columnarBatches boxedWhole) (Core.columnarBatches fixedWhole)

    other <- newIORef 1
    twins <- mapM (\r -> (,) <$> freshOrderKey r <*> freshOrderKey r) (take 512 (cycle [ref,other]))
    let pairs same = EA.sigma (zip [0..511] twins) $ \(i,(a,b)) ->
            fractional i .@ Not :< (a, if same then a else b)
        sharedCols = pairs True
        separateCols = pairs False
    check "two fields reuse one physical code vector" [(512,[2])] (dimensions sharedCols)
    check "separate fields keep two physical code vectors" [(512,[2,2])] (dimensions separateCols)
    compareFolds [wildcard,(shared,wildcard),(shared,shared)] (shared,shared)
        (Core.columnarBatches separateCols) (Core.columnarBatches sharedCols)

    let matching = [3,17,400] :: [Int]
        keys swap i = if i `elem` matching then (Yen,Yen)
                      else if even i then (Dollar,Dollar)
                      else if swap then (Yen,Dollar) else (Dollar,Yen)
        hits swap = EA.sigma [0..511] $ \i ->
            (fromIntegral i + 1) .@ Not :< keys swap i
        visits batch = reverse (C.foldExact (Yen,Yen) (\acc _ x -> x:acc) [] batch)
        selected batch = C.foldSelected [(Not,(Yen,Yen))] (flip (:)) []
            (\acc _ _ xs -> reverse xs : acc) [] batch
    check "candidate directory separates Yen and Dollar frequency bins" True
        (hash Yen `mod` 64 /= hash Dollar `mod` 64)
    forM_ [False,True] $ \swap -> do
        let batches = Core.columnarBatches (hits swap)
            expected = [401,18,4] :: [Double]
        check "either rarer indexed field yields descending exact rows" [expected] (map visits batches)
        check "either rarer indexed field yields descending selected rows" [[expected]] (map selected batches)
  where
    compareFolds :: forall bp. HasElementKeys bp => [bp] -> bp -> [C.Batch Double bp] -> [C.Batch Double bp] -> IO ()
    compareFolds qs exact reference candidate = do
        let same :: (Eq a, Show a) => String -> (C.Batch Double bp -> a) -> IO ()
            same name f = check ("callback order across storage: " ++ name)
                (map f reference) (map f candidate)
            entry acc h b v = (h,b,v):acc
            groupedEntry acc h b vs = (h,b,vs):acc
        same "foldBatch" (C.foldBatch entry [])
        same "foldBatchEntries" (C.foldBatchEntries entry [])
        same "foldRows" (C.foldRows (\acc _ n at -> map at [0..n-1] : acc) [])
        same "foldAmounts" (C.foldAmounts (flip (:)) [])
        same "foldExact" (C.foldExact exact (\acc h v -> (h,v):acc) [])
        same "foldBalanceGroups" (C.foldBalanceGroups Just (\acc b v -> (b,EA.roundAccum v):acc) [])
        same "foldBarBatch" (\batch -> runST $ do
            seen <- newSTRef []
            C.foldBarBatch EA.addAccum EA.emptyAccum
                (\h b v -> modifySTRef' seen ((True,h,b,EA.roundAccum v):))
                (\h b v -> modifySTRef' seen ((False,h,b,v):)) batch
            readSTRef seen)
        same "foldSelected union, including rejected fixed predicates"
            (C.foldSelected [(HatNot,q) | q <- take 1 qs ++ take 1 (reverse qs)] (flip (:)) [] groupedEntry [])
        forM_ qs $ \q -> do
            same "foldSelected" (C.foldSelected [(HatNot,q)] (flip (:)) [] groupedEntry [])
            forM_ [C.LocalGroups,C.ClosingGroups] $ \mode ->
                same "foldPreparedGroups" (C.foldPreparedGroups mode (Just [q]) (\_ -> Just)
                    (flip (:)) [] groupedEntry [])

-- Compare all three consumers with the checked public constructors. In
-- particular, rounding the first row before the second loses the unit.
checkGeneratedPostings :: IO ()
checkGeneratedPostings = do
    let p v h = posting v h Cash 1
        patterns = [HatNot :< (Cash, wildcard, 1, Yen)]
        cases = [ [], [[]], [[p 0 Hat]], [[p 2 Not]], [[p 0 Hat,p 2 Not],[]]
                , [[p (2^(53::Int)) Not, p 1 Not], [p 1 Hat]]
                , [[p (2^(53::Int)) Not, p 1 Not], [p (2^(53::Int)) Hat]]
                , [[p 1 Hat, p 1 Not], [], [p 0 Not]]
                , [[p 1 Not,p 2 Not,p 3 Hat], [p 4 Not], [p 5 Hat,p 6 Not]]
                , [[(3, Not :< (Cash, wildcard, 1, Yen))], [p 1 Hat]]
                , [[posting 1 Not Cash k, posting 2 Hat Sales k] | k <- [1..150]]
                , [[posting 3 Not Cash k, posting 5 Hat Cash (k+1)] | k <- [1..300]]
                , [[p 1e308 Not, p 1e308 Not]]
                , [[p 1e308 Hat, p 1e308 Hat], [p 1e308 Not, p 1e308 Not, p 1 Not]]
                , [take n (cycle [p 1 Hat,p 2 Not,p 3 Not]) | n <- [0..32]] ]
    let singletonShape (I.Single _ _) = True
        singletonShape _ = False
    forM_ cases $ \rows -> do
        let reference = EA.sigma rows row
            built = Core.buildPostings rows id
        check "generated sequences" (grouped (concat rows >>= nonzero)) (grouped (foldPostings built))
        check "generated ledger" reference built
        check "generated singleton" (singletonShape reference) (singletonShape built)
        check "generated bar singleton" (singletonShape (EA.bar reference))
            (singletonShape (I.barPostings rows id))
        check "generated projection" (EA.proj patterns reference) (EA.proj patterns built)
        check "generated norm" (EA.norm reference) (I.normPostings rows id)
        let expected = EA.bar reference
            actual = I.barPostings rows id
            (gross, residual) = I.normBarPostings rows id
        check "generated gross before cancellation" (EA.norm reference) gross
        check "generated combined residual" expected residual
        check "generated combined terms" (listPostings expected) (listPostings residual)
        check "generated combined singleton" (singletonShape expected) (singletonShape residual)
        check "generated bar" expected actual
        check "generated bar ordered terms" (listPostings expected) (listPostings actual)
        check "generated bar projection" (EA.proj patterns expected) (EA.proj patterns actual)
        let decodeResult ledger = case Binary.decodeOrFail (Binary.encode ledger) of
                Left (_,_,err) -> Left err
                Right (_,_,result) -> Right (result :: Ledger)
        check "generated bar binary validation" (decodeResult expected) (decodeResult actual)
        case decodeResult actual of
            Right decoded -> check "generated bar roundtrip" actual decoded
            Left decodeError -> check "only rounded overflow is rejected" True
                ("NonFiniteValue" `isInfixOf` decodeError && any (isInfinite . fst) (foldPostings actual))
    -- All Tagged keys hash identically. Collapsing them after bar exposes
    -- the term order within the target base, including at the packing boundary.
    forM_ [63,64,65] $ \n -> do
        let rows = [[posting (fromIntegral k) Not Cash k | k <- [i..min n (i+2)]]
                   | i <- [1,4..n]]
            expected = EA.bar (EA.sigma rows row)
            (_,actual) = I.normBarPostings rows id
            collapse :: Ledger -> Ledger
            collapse = EA.mapBasePart (const (Cash, Tagged 1 "", 1, Yen))
        check "generated collision collapse" (grouped (foldPostings (collapse expected)))
            (grouped (foldPostings (collapse actual)))
    let labelledTerm k label v h = (v, h :< (Cash, Tagged k label, 1, Yen)) :: Posting
        inputs = [[labelledTerm 2 "first" 7 Not, labelledTerm 1 "" 4 Hat],
                  [labelledTerm 2 "other" 3 Hat, labelledTerm 3 "" 2 Not]]
        (gross, net) = I.normBarPostings inputs id
    check "generated labelled gross" 16 gross
    check "generated survivor encounter order"
        (show [labelledTerm 2 "first" 4 Not, labelledTerm 1 "" 4 Hat, labelledTerm 3 "" 2 Not])
        (show (foldPostings net))
    let oneLeft = [[p 2 Not, posting 7 Hat Cash 2], [p 2 Hat]]
    check "generated single survivor" (EA.bar (EA.sigma oneLeft row))
        (snd (I.normBarPostings oneLeft id))
    forM_ [p (-1) Not, p (0/0) Hat, p (1/0) Not, p 0 HatNot] $ \bad -> do
      forM_ [[[p 3 Not], [bad]], [[p 1 Hat, p 2 Not, bad]]] $ \rows -> do
        let rejects value = do
                result <- try (evaluate value) :: IO (Either ErrorCall Double)
                case result of
                    Left err -> pure (takeWhile (/= '\n') (displayException err))
                    Right _ -> fail "invalid generated posting accepted"
        message <- rejects (EA.norm (EA.sigma rows row))
        forM_ [EA.norm (Core.buildPostings rows id), I.normPostings rows id,
               EA.norm (I.barPostings rows id), fst (I.normBarPostings rows id),
               EA.norm (snd (I.normBarPostings rows id))] $ \value ->
            rejects value >>= check "generated posting validation" message
  where
    nonzero term@(v,_) = [term | v /= 0]


runTests :: IO ()
runTests = do
    checkColumnSplits
    checkSplitPayloads
    checkTableLimits
    checkWholeLabels
    checkScalarPrefix
    Fusion.runTests
    checkGeneratedPostings
    checkPublicFoldOrder
    checkHashBuckets
    checkIndexDirectories
    checkStorageOrder
    checkReverseIndexes (\_ _ -> pure ())
    checkQueryIntersection
    checkBarResult
    checkPagedResidualGrowth
    checkConstruction
    checkCollisionRepresentatives
    checkLinerRows
    checkTupleReconstruction
    checkFallback
    checkDecimalColumns
    checkHatNot
    checkCoverageOfInputs
    checkCoverageOfResults
    checkCoverageOfGenericRows
    checkDirectReads
    checkClosingSplit
    checkDirectJournalReads
    checkSupplementaryQuery
    checkDirectToAlgShape
    checkBarRepresentative
    checkDirectUpdateRead
    checkPackedBaseTransforms
    checkSmallBaseTransformExamples
    checkLabelDependentBaseTransform
    checkDisjointBatchFallback
    checkBucketReadouts
    checkClosingAndBar
    checkTransferZeroSide
    checkClosingRounding
    checkClosingFailures
    checkPackedExceptionalBar
    checkPackedStreamingRounding
    checkPackedDenseExactResiduals
    checkPackedSparseResiduals
    checkOppositeStreams
    checkBarRoutes
