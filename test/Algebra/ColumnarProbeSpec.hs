{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeSynonymInstances #-}
{-# OPTIONS_GHC -Wall #-}

-- | Compare the experimental sigma result to the map-only construction.
module Algebra.ColumnarProbeSpec (runTests) where

import Control.Exception (ErrorCall, displayException, evaluate, try)
import Control.Monad (forM_, unless)
import qualified Data.Binary as Binary
import qualified Data.HashMap.Strict as HashMap
import Data.List (isInfixOf, sort)
import qualified Data.List as List
import qualified Data.Map.Strict as Map
import qualified Data.Text as Text
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Accounting.Transfer (TransferShare(Relabel), mkTransferTable,
                                           transferEntriesBy, (.->), (|%))
import ExchangeAlgebra.Algebra (Alg, BaseClass, CountUnit(..), Element(..), ElementKey(..),
                                HasElementKeys(..), Hashable(..), Hat(..), HatBase(..),
                                HatBaseClass, HatVal, (.@), (.+))
import qualified ExchangeAlgebra.Algebra as EA
import ExchangeAlgebra.Algebra.Core.Representation (columnarCounts)
import qualified ExchangeAlgebra.Algebra.Internal as I
import ExchangeAlgebra.Algebra.Value (MoneyDecimal, moneyDecimalFromText)
import qualified ExchangeAlgebra.Journal as EJ
import ExchangeAlgebra.Journal.Core.Representation (columnarJournalCounts)
import GHC.Generics (Generic)
import Support (assertEqual)
import System.Exit (exitFailure)
import Test.QuickCheck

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

instance BaseClass Tagged
instance Binary.Binary Tagged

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

instance ExBaseClass Basis where
    getAccountTitle (_ :< (account, _, _, _)) = account
    setAccountTitle (side :< (_, owner, company, unit)) account =
        side :< (account, owner, company, unit)

-- | Coordinates of this non-tuple do not describe how to reconstruct its identifier.
data LooseBase = LooseBase !Int [Int] deriving (Eq, Ord, Show)

instance Hashable LooseBase where
    hashWithSalt salt (LooseBase key _) = hashWithSalt salt key

instance Element LooseBase where
    wildcard = LooseBase (-1) []

instance BaseClass LooseBase

instance HasElementKeys LooseBase where
    toElementKeys (LooseBase _ axes) = map ElementKey axes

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
labelled name = "ColumnarProbeSpec " ++ name

check :: (Eq a, Show a) => String -> a -> a -> IO ()
check = assertEqual . labelled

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
    check "legacy grouping retains different labels across parenthesizations" True
        (length (List.nub [groups legacy | (_, legacy, _) <- arrangements]) > 1)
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
            check (association ++ " " ++ route ++ " group representative")
                (groups expected) (groups actual)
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
    groups :: Ledger -> [(String, Double)]
    groups algebra = [(name, value) | (GroupLabel name, value) <- Map.toList balances]
      where
        balances = EA.balanceMapBy (\(_, Tagged _ name, _, _) -> Just (GroupLabel name)) algebra
    -- Merge one input into an empty accumulator to expose its map representation.
    -- Unlike foldEntries, the native traversal leaves a hash collision bucket in place.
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
    observed = sort (map describe (foldPostings ledger))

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
    check "decimal columns preserve each scale during folding" (encodings expected)
        (encodings actual)
    check "decimal columns preserve each scale in Binary" (Binary.encode expected)
        (Binary.encode actual)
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
                    observed = either (const []) (sort . map describe . foldPostings) built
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

runTests :: IO ()
runTests = do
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
