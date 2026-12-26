{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Check ledger reads against ordered entries across updates, forks and evaluator snapshots.
-- Both hash distributions use the same histories. The evaluator also compares complete
-- encodings across strategies, where even the representative of an equal key must agree.
module LedgerReferenceSpec (ledgerReferenceSpec) where

import Control.Concurrent ( forkFinally
                          , newEmptyMVar
                          , putMVar
                          , readMVar
                          , takeMVar )
import Control.DeepSeq (NFData)
import Control.Exception (evaluate, throwIO)
import Control.Monad ( foldM
                     , foldM_
                     , forM_
                     , replicateM
                     , replicateM_
                     , unless
                     , when )
import Data.Binary ( Binary
                   , decode
                   , decodeOrFail
                   , encode )
import qualified Data.ByteString.Lazy as Bytes
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Hashable (Hashable(..))
import qualified Data.HashMap.Strict as HashMap
import qualified Data.HashSet as HashSet
import Data.Int (Int64)
import Data.List ( dropWhileEnd
                 , groupBy
                 , inits
                 , isInfixOf
                 , tails
                 , transpose )
import qualified Data.Map.Strict as Map
import Data.Maybe (catMaybes)
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set
import Data.Text (Text)
import Data.Typeable (Typeable)
import Data.Word (Word64)
import GHC.Float (castDoubleToWord64)
import GHC.Generics (Generic)
import Test.Hspec ( Spec
                  , describe
                  , errorCall
                  , expectationFailure
                  , it
                  , shouldBe
                  , shouldSatisfy
                  , shouldThrow )
import qualified Test.QuickCheck as Q
import Test.QuickCheck.Gen (unGen)
import Test.QuickCheck.Random (mkQCGen)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Accounting.Closing (retainedEarningsRule)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import qualified ExchangeAlgebra.Algebra as A
import ExchangeAlgebra.Algebra.Base (Element(..), Hat(..), HatBase(..))
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , Posting
                                       , entry
                                       , posted
                                       , postingAlg )
import qualified ExchangeAlgebra.Journal as J
import qualified ExchangeAlgebra.Simulation.Context as C
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import qualified ExchangeAlgebra.Simulation.Internal as Internal
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(..))
import ExchangeAlgebra.Simulation.Ledger.Indexed (Ledger, Partition(..), Signed(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as L
import ExchangeAlgebra.Simulation.Model (ModelSig(..))
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Record (HK, Keep(Keep), Val)
import ExchangeAlgebra.Simulation.Types ( EvalError(..)
                                        , KitEvent(..)
                                        , Located(..)
                                        , StageIx(..)
                                        , Term
                                        , mkWindowLength
                                        , TimeAxis(..)
                                        , unWindowLength
                                        , toTerm )
import KitFixture (requireRight, runOf)
import qualified ReferenceLedger as R
import TreeCommitModel (Event(..), roundRobin)

-- * Partition fixtures

-- | Select a hash distribution without changing equality or order.
class Typeable h => Mode h where
    collisions :: Proxy h -> Bool

-- | Use the full enumeration for hashing.
data Plain

instance Mode Plain where
    collisions _ = False

-- | Force unrelated keys into the same hash buckets.
data Crowded

instance Mode Crowded where
    collisions _ = True

-- | Equality ignores the annotation. Serialization retains it.
data Label h a = Label a Int
    deriving stock (Show, Generic)
    deriving anyclass (Binary, NFData)

instance Eq a => Eq (Label h a) where
    Label a _ == Label b _ = a == b

instance Ord a => Ord (Label h a) where
    compare (Label a _) (Label b _) = compare a b

instance (Mode h, Eq a, Enum a) => Hashable (Label h a) where
    hashWithSalt salt (Label a _)
        | collisions (Proxy @h) = hashWithSalt salt (fromEnum a `mod` 2)
        | otherwise             = hashWithSalt salt (fromEnum a)

instance (Mode h, Typeable a, Bounded a, Enum a, Ord a, Show a) => Element (Label h a) where
    wildcard = Label maxBound 0

-- | Title, item, owner and region. The item mark identifies the writer in evaluator runs.
type Key h = (Label h AccountTitles, Label h Int, Label h Int, Label h Int)

-- | Attach a side to the four elements.
type Base h = HatBase (Key h)

-- | Owners sort before regions in a component. Groups use regions alone.
type Component h = (Label h Int, Label h Int)

instance Mode h => Partition (Base h) where
    type PartKey (Base h) = Component h
    type Group (Base h) = Label h Int
    partKey _ (_, _, owner, region) = (owner, region)
    groupOf _ = snd

instance Mode h => ExBaseClass (Base h) where
    getAccountTitle (_ :< (Label title _, _, _, _)) = title
    setAccountTitle (side :< (Label _ mark, item, owner, region)) title =
        side :< (Label title mark, item, owner, region)

-- | Build a key with no writer marks.
key :: AccountTitles
    -> Int
    -> Int
    -> Int
    -> Key h
key title item owner region = (Label title 0, Label item 0, Label owner 0, Label region 0)

-- | Outside every generated population.
absent :: Key h
absent = key Cash 9999 9999 9999

-- | A term before zero normalization.
type Input h = (PostSide, Double, Key h)

-- | All external magnitudes come from the bounded test vocabulary.
posting :: forall h. Mode h => [Input h] -> Posting Double (Base h)
posting = foldMap checked
  where
    checked :: Input h -> Posting Double (Base h)
    checked (side, valueIn, k) = case posted valueIn of
        Left problem -> error (show problem)
        Right value  -> entry side value k

-- * Exact observations

-- | A mismatch names the first read that differs.
type Check = Either String ()

-- | Keep signed zero and every rounding bit observable.
bits :: Double -> Word64
bits = castDoubleToWord64

-- | Reject a mismatch without printing an entire serialized book.
same :: Eq a => String -> a -> a -> Check
same name expected actual = unless (expected == actual) (Left name)

-- | Only an element of the query can stand for any value.
matches :: Mode h => Key h -> Key h -> Bool
matches (a, b, c, d) (e, f, g, i) = accepts a e && accepts b f && accepts c g && accepts d i
  where
    accepts :: Element a => a -> a -> Bool
    accepts query stored = query == wildcard || query == stored

-- | Compare all matches, including their order and the bits of zero balances. The probes are
-- stored bases that may belong to another component or lack an amount in the table.
selections :: forall h. Mode h
           => String
           -> [Key h]
           -> Map.Map (Key h) Double
           -> (Base h -> [(Key h, Double)])
           -> Check
selections name probes table readQuery = forM_ (probes ++ queries) $ \query -> do
    let expected :: [(Key h, Double)]
        expected = Map.toAscList
                 $ Map.filterWithKey (\k _ -> matches query k) table
        actual   = readQuery (HatNot :< query)
    same (name ++ " " ++ show query) (asBits expected) (asBits actual)
  where
    asBits :: [(Key h, Double)] -> [(Key h, Word64)]
    asBits = map (fmap bits)

    sample :: Key h
    sample = case Map.lookupMin table of
        Nothing     -> absent
        Just (k, _) -> k

    (title, item, owner, region) = sample
    queries :: [Key h]
    queries =
        [ wildcard
        , absent
        , sample
        , (title, wildcard, owner, wildcard)
        , (wildcard, item, wildcard, region)
        , (Label Cash 0, wildcard, wildcard, wildcard)
        , (Label Sales 0, Label 1 0, owner, region)
        , (title, item, Label 9999 0, region) ]

-- | A component can lose zero balances without losing the corresponding side totals.
componentReads :: forall n h. (J.Note n, Mode h)
               => R.Book n (Base h) -> Ledger n (Base h) -> Check
componentReads book ledger = forM_ components $ \part -> do
    let net     = Map.findWithDefault Map.empty part nets
        sides   = Map.findWithDefault Map.empty part totals
        actual  = HashMap.toList (L.component ledger part)
        amounts = HashMap.toList (L.sidesIn ledger part)

    same "component" (Map.map bits net) (Map.fromList [(k, bits v) | (k, Signed v) <- actual])
    same "sidesIn" (Map.map pairBits sides) (Map.fromList [(k, pairBits v) | (k, v) <- amounts])
  where
    proxy      = Proxy @(Base h)
    components = Set.insert (partKey proxy absent) (R.members book)
    nets       = R.byPart proxy (R.balances book)
    totals     = R.byPart proxy (R.sides book)

    pairBits :: (Double, Double) -> (Word64, Word64)
    pairBits (a, b) = (bits a, bits b)

-- | Compare net, group, query and flow reads. Probe missing notes, sides, groups and keys.
indexReads :: forall n h. (J.Note n, Mode h)
           => n
           -> Set.Set (Key h)
           -> R.Book n (Base h)
           -> Ledger n (Base h)
           -> Check
indexReads missing seen book ledger = do
    componentReads book ledger
    forM_ (Set.insert absent seen) $ \k -> do
        let expected = Map.findWithDefault 0 k (R.balances book)
            Signed actual = L.netAt ledger k
        same ("netAt " ++ show k) (bits expected) (bits actual)
    let groupKeys = Set.insert (snd unused) (Map.keysSet groups)
    forM_ groupKeys $ \g -> do
        let parts = Map.findWithDefault Map.empty g groups
        same "componentsOf" (Map.keys parts) (L.componentsOf ledger g)
    forM_ components $ \part -> do
        let net = Map.findWithDefault Map.empty part nets
        selections "queryIn" probes net (unsign . L.queryIn ledger part)
        flow missing part Map.empty
    let flowTables = R.flowMaps book
        notes      = Set.fromList [n | (n, _, _, _) <- R.history book]
        known      = Set.union notes (Map.keysSet flowTables)
    forM_ known $ \n -> do
        let parts = Map.findWithDefault Map.empty n flowTables
        forM_ components $ \part ->
            flow n part (Map.findWithDefault Map.empty part parts)
  where
    proxy      = Proxy @(Base h)
    unused     = partKey proxy absent
    components = Set.insert unused (R.members book)
    nets       = R.byPart proxy (R.balances book)
    groups     = R.groupsOf book

    -- The first and last bases of the ledger, with and without those that carryover dropped.
    probes :: [Key h]
    probes = catMaybes [ Set.lookupMin seen
                       , Set.lookupMax seen
                       , fst <$> Map.lookupMin (R.balances book)
                       , fst <$> Map.lookupMax (R.balances book) ]

    unsign :: [(Key h, Signed)] -> [(Key h, Double)]
    unsign = map (fmap getSigned)

    flow :: n
         -> Component h
         -> Map.Map PostSide (Map.Map (Key h) Double)
         -> Check
    flow n part bySide = forM_ [NotSide, HatSide] $ \side -> do
        let table = Map.findWithDefault Map.empty side bySide
        selections ("flowIn " ++ show (n, side)) probes table (L.flowIn ledger n part side)

-- | Read each public single term separately so equality cannot hide a changed amount.
ordered :: Mode h => [A.Alg Double (Base h)] -> [(Hat, Key h, Word64)]
ordered terms = [(side, k, bits v) | v A.:@ (side :< k) <- terms]

-- | Check note membership, chronological lists per base and side, and the public enumeration.
journalReads :: forall n h. (J.Note n, Mode h)
             => R.Book n (Base h) -> J.Journal n Double (Base h) -> Check
journalReads book actual = do
    same "journal notes" expectedNotes (Map.keysSet tables)
    same "journal sequences" expected observed
    same "journal enumeration" public actualOrder
  where
    tables :: Map.Map n (A.Alg Double (Base h))
    tables = Map.fromList
           $ HashMap.toList
           $ J.toMap actual
    expectedNotes = Set.fromList [n | (n, _, _, _) <- R.history book]
    expected :: Map.Map (n, Key h, PostSide) [Word64]
    expected = Map.fromListWith (flip (++))
        [((n, k, s), [bits v]) | (n, s, k, v) <- R.history book]
    observed :: Map.Map (n, Key h, PostSide) [Word64]
    observed = Map.fromListWith (flip (++))
        [ ((n, k, s), [bits v])
        | (note, algebra) <- Map.toList tables
        , (n, s, k, v) <- R.rows note algebra ]
    actualOrder :: Map.Map n [(Hat, Key h, Word64)]
    actualOrder = Map.map (ordered . A.toList) tables

    public :: Map.Map n [(Hat, Key h, Word64)]
    public = Map.map (ordered . A.toList) (R.algebras book)

-- | Compare the journal prefix and all four ascending maps byte for byte.
wire :: (J.Note n, Binary n, Mode h)
     => R.Book n (Base h) -> Ledger n (Base h) -> Check
wire book ledger = same "encode" expected (encode ledger)
  where
    expected = encode (R.journal book) <> R.indexes book

-- | Read every projection from a single persistent version.
verify :: (J.Note n, Binary n, Mode h)
       => n
       -> Set.Set (Key h)
       -> R.Book n (Base h)
       -> Ledger n (Base h)
       -> Check
verify missing seen book ledger = do
    indexReads missing seen book ledger
    journalReads book (L.journal ledger)
    wire book ledger

-- * Persistent histories

-- | Each fork runs two independent continuations and resumes the original version.
data Action h
    = Post Int [Input h]
    | Groups Int Int [[Input h]]
    | Clear
    | Carry Bool Int Int
    | Close Int Int [Key h]
    | Restore
    | Fork [Step h] [Step h]
    deriving stock (Show)

-- | True requests an immediate read in addition to the final replay of every version.
data Step h = Step Bool (Action h)
    deriving stock (Show)

-- | The integer-note reference for a generated trace.
type Book h = R.Book Int (Base h)

-- | The corresponding public ledger.
type LedgerAt h = Ledger Int (Base h)

-- | Interpret one update using the laws. A fork leaves its starting book untouched.
reference :: Mode h => Action h -> Book h -> Book h
reference (Post n xs)       = R.post n (posting xs)
reference (Groups g n xs)   = R.postGroups g n (map posting xs)
reference Clear             = R.clear
reference (Carry end t n)   = R.carry end (< t) n
reference (Close t n keys)  = R.settle (< t) (Set.fromList keys) n
reference Restore           = id
reference (Fork _ _)        = id

-- | Apply the corresponding public operation. All generated amounts are in range.
apply :: forall h. Mode h => Action h -> LedgerAt h -> Either String (LedgerAt h)
apply action ledger = case action of
    Post n xs      -> Right $ L.post n (posting xs) ledger
    Groups g n xs  -> Right $ L.postGroups g n (map posting xs) ledger
    Clear          -> Right (L.clearFlows ledger)
    Carry end t n  -> either (Left . show) Right (carry end (< t) n ledger)
    Close t n keys -> either (Left . show) Right
                    $ L.settle retainedEarningsRule (< t) (HashSet.fromList keys) n ledger
    Restore        -> Right
                    $ decode
                    $ encode ledger
    Fork _ _       -> Right ledger
  where
    carry :: Bool
          -> (Int -> Bool)
          -> Int
          -> LedgerAt h
          -> Either (L.LedgerError (Base h)) (LedgerAt h)
    carry False = L.carryBefore
    carry True  = L.carryBeforeClosing

-- | Name the prefix that failed, including deferred reads.
atStep :: Int -> Check -> Check
atStep number = either (Left . ((show number ++ ": ") ++)) Right

-- | Force each update before continuing. Retain all old versions for reads after the last one.
walk :: forall h. Mode h => Book h -> LedgerAt h -> [Step h] -> Check
walk = go 0 Set.empty
  where
    go :: Int
       -> Set.Set (Key h)
       -> Book h
       -> LedgerAt h
       -> [Step h]
       -> Check
    go i seen book ledger steps = case steps of
        [] -> readVersion
        Step now action : rest -> do
            case action of
                Fork left right -> do
                    go i seen book ledger left
                    go i seen book ledger right
                    readVersion
                _ -> pure ()
            next <- apply action ledger
            let updated   = reference action book
                current   = Map.keysSet (R.balances updated)
                keys      = Set.union seen current
                immediate = verify (-1) keys updated next
            next `seq` when now (atStep (i + 1) immediate)
            go (i + 1) keys updated next rest
            readVersion
      where
        readVersion = atStep i (verify (-1) seen book ledger)

-- | Drop whole steps, shorten posting lists, and shrink either branch independently.
shrinkTrace :: forall h. [Step h] -> [[Step h]]
shrinkTrace = Q.shrinkList smaller
  where
    shrinkBatch :: [Input h] -> [[Input h]]
    shrinkBatch = Q.shrinkList (const [])

    noKey :: Key h -> [Key h]
    noKey _ = []

    smaller :: Step h -> [Step h]
    smaller (Step now action) = map (Step now) $ case action of
        Post n xs      -> map (Post n) (shrinkBatch xs)
        Groups g n xs  -> map (Groups g n) (Q.shrinkList shrinkBatch xs)
        Close t n keys -> map (Close t n) (Q.shrinkList noKey keys)
        Fork a b       -> [Fork x b | x <- shrinkTrace a] ++ [Fork a y | y <- shrinkTrace b]
        _              -> []

-- | Powers at the limit of consecutive integers and the checked upper bound.
large :: Double
large = 2 ^ (53 :: Int)

-- | Prefer repeated small values, with rare extremes including the least subnormal.
amount :: Q.Gen Double
amount = Q.frequency
    [ (50, Q.elements [0, 0.1, 0.2, 0.3, 0.5, 1, 1.25, 2.5, 1e15, large, encodeFloat 1 (-1074)])
    , (1, pure (2 ^ (900 :: Int))) ]

-- | Reuse components and allow the stored wildcard at every position.
randomKey :: Q.Gen (Key h)
randomKey = key <$> Q.elements [Cash, Sales, Products, AccountTitle]
                <*> place <*> place <*> place
  where
    place :: Q.Gen Int
    place = Q.elements [1, 2, 3, maxBound]

-- | A random short batch, including mixed sides, missing keys and zeros.
batch :: Q.Gen [Input h]
batch = do
    width <- Q.chooseInt (0, 8)
    value <- amount
    Q.vectorOf width $ (,,) <$> Q.elements [NotSide, HatSide]
                            <*> Q.frequency [(3, pure value), (2, amount)]
                            <*> randomKey

-- | Choose updates independently for the tail of each scenario.
update :: Q.Gen (Action h)
update = do
    n <- Q.chooseInt (0, 5)
    t <- Q.chooseInt (0, 7)
    Q.frequency
        [ (5, Post n <$> batch)
        , (2, Groups <$> Q.chooseInt (-1, 9) <*> pure n <*> Q.vectorOf t batch)
        , (2, Carry <$> Q.arbitrary <*> pure t <*> pure n)
        , (2, Close t n <$> Q.vectorOf 5 randomKey)
        , (1, pure Clear)
        , (1, pure Restore) ]

-- | Spread a large posting over components ordered differently from their groups.
wide :: Int -> Double -> [Input h]
wide count v =
    [(NotSide, v, key Sales i (1 + i `mod` 4) (1 + i `mod` 3)) | i <- [1 .. count]]

-- | An exact cancellation, a retained window entry and a carry into an existing note.
cancellations :: Double -> [Action h]
cancellations v =
    [ Post 0 [(NotSide, v, a), (HatSide, v, a)]
    , Carry False 1 2
    , Post 1 [(NotSide, v, a), (NotSide, v, b)]
    , Post 2 [(HatSide, v, b)]
    , Carry True 2 2
    , Post 2 [(NotSide, v, key Cash 0 0 0)]
    , Close 3 2 [absent, b, a] ]
  where
    a = key Sales 1 2 3
    b = key Sales 2 3 2

-- | Empty postings take turns. The last base is new and has an exactly zero group net.
grouped :: Int -> [Action h]
grouped g =
    [ Post 0 [(NotSide, large, a)]
    , Groups g 0 [[(NotSide, 1, a)], [], [(NotSide, 1, a)], [(NotSide, 1, b)], [(HatSide, 1, b)]]
    , Post 0 [(NotSide, 1, a), (NotSide, 1, a)]
    , Close 1 0 [a, b, absent] ]
  where
    a = key Sales 1 1 1
    b = key Cash 2 2 2

-- | Mix short updates with four distinct operations at random interior positions.
-- Seed both the sales base and its destination so settlement stays within the population.
shortUpdates :: forall h. Q.Gen [Action h]
shortUpdates = do
    size      <- Q.chooseInt (11, 188)
    count     <- Q.chooseInt (105, 125)
    positions <- Q.shuffle [1 .. count - 1]
    closing   <- Q.arbitrary
    let sale        = key Sales 1 1 1
        destination = key RetainedEarnings 1 1 1
        keys :: [Key h]
        keys = sale : destination : [key Cash i 1 1 | i <- [3 .. size]]
        changes :: [Action h]
        changes = [Clear, Close 2 2 [sale], Carry closing 2 3, Restore]
        events :: Map.Map Int [Action h]
        events = Map.fromList [(i, [op]) | (i, op) <- zip positions changes]

        smallPost :: Int -> Q.Gen [Action h]
        smallPost i = do
            width <- Q.chooseInt (1, 3)
            items <- Q.vectorOf width (Q.elements keys)
            value <- Q.elements [0.1, 1, 1.25]
            let terms = [(NotSide, value, k) | k <- items]
            pure (Post 1 terms : Map.findWithDefault [] i events)
    updates <- traverse smallPost [1 .. count]
    pure (Post 1 [(NotSide, 1, k) | k <- keys] : concat updates)

-- | Keep an empty posting between nonempty ones and share a sales base across groups.
treeUpdates :: forall h. Q.Gen [Action h]
treeUpdates = do
    medium <- Q.oneof [Q.chooseInt (64, 68), Q.chooseInt (69, 299)]
    big    <- Q.chooseInt (300, 340)
    groups <- Q.chooseInt (3, 8)
    let sale = key Sales 1 1 1
        tree :: Int -> Action h
        tree count = Groups groups 4 (first : [] : rest)
          where
            first = [(NotSide, large, sale)]
            rest  = [[(NotSide, 1, sale), (HatSide, 0.1, key Cash (i `mod` 9) 1 1)]
                    | i <- [1 .. (count - 1) `div` 2]]
                 ++ [[(NotSide, 1, sale)] | even count]

        branch :: Action h
        branch = Fork [Step False Clear, Step True (Post 4 (wide big 1))]
                      [Step True (Close 5 5 [sale])]
    -- Fork after the smaller tree while the large tree already contributes to its flows.
    pure [Clear, Clear, tree big, tree medium, branch, Post 4 (wide 305 1)]

-- | Extend a history with short updates and trees or choose random updates for the tail.
traceGen :: forall h. Bool -> Q.Gen [Step h]
traceGen extended = do
    v      <- Q.elements [0.1, 0.5, 1, 1.25, 2.5]
    g      <- Q.chooseInt (3, 7)
    size   <- Q.chooseInt (301, 325)
    count  <- Q.chooseInt (40, 48)
    extra  <- Q.chooseInt (3, 9)
    suffix <- Q.vectorOf extra update
    side   <- Q.elements [NotSide, HatSide]
    let a :: Key h
        a = key Sales 1 1 1
        one :: Int -> Action h
        one n    = Post n [(side, v, a)]
        long     = Post 1 (wide size v)
        switched = [one 1, Clear, one 1, Clear, one 1, Clear, one 1]
        rounding :: [Action h]
        rounding = [Post 4 [(NotSide, x, a)] | x <- [large, 1, 2]]
        fork     = Fork [Step False long] [Step True (one 1)]
    start <- Q.elements
        [ cancellations v ++ grouped g ++ [Restore, one 1, Carry True 3 0]
        , switched ++ [long, Restore, one 1, Carry False 2 1]
        , [one 1, Clear, fork, long]
        , map one [1 .. count]
        , replicate count (one 1) ++ grouped g
        , cancellations v ++ switched ++ [fork]
        , grouped g ++ [Restore, one 1, Carry True 3 1] ]
    let warmup :: [Action h]
        warmup = cancellations v ++ grouped g ++ rounding ++ map one [1 .. count]
              ++ [Carry False (count + 1) 0, Clear]
    actions <- if extended
        then do
            updates <- shortUpdates
            trees   <- treeUpdates
            pure (warmup ++ updates ++ trees)
        else pure (start ++ rounding ++ suffix)
    readsNow <- Q.frequency
        [ (1, pure (repeat True))
        , (1, pure (repeat False))
        , (3, Q.vectorOf (length actions) Q.arbitrary) ]
    pure (zipWith Step readsNow actions)

-- * Coverage of actual inputs

-- | Positive scalar entries in the order the public posting exposes.
termsOf :: Mode h => Action h -> [R.Row Int (Base h)]
termsOf (Post n xs)     = R.rows n
                        $ postingAlg
                        $ posting xs
termsOf (Groups _ n ps) = concatMap (termsOf . Post n) ps
termsOf _               = []

-- | These observations count actual generated actions, without relying on scenario labels.
features :: [Step Plain] -> [Bool]
features steps =
    [ any ((>= 40) . length) (runs single actions)
    , any ((>= 300) . length) postings
    , any ((> 300) . Map.size . R.balances) books
    , or [a > 0 && b >= 2 * a | (a, b) <- zip sizes (drop 1 sizes)]
    , or [newSmall old next | (_, _, _, old, _, next) <- carries]
    , or [any (reposted dropped) next | (_, _, _, _, dropped, next) <- carries]
    , or [any (inWindow t dropped) (R.history old) | (t, _, old, _, dropped, _) <- carries]
    , any ((>= 300) . sum . map (length . termsOf) . snd) clears
    , or [shared before after | (before, after) <- clears]
    , any mixed postings
    , or [a == b | (xs, ys) <- adjacent, (_, _, _, a) : _ <- [reverse xs], (_, _, _, b) : _ <- [ys]]
    , or [sensitive old xs ys | (old, (xs, ys)) <- zip books adjacent]
    , or [n >= t && hasNote n old | (t, n, old, _, _, _) <- carries]
    , or [allZero t old && not (hasNote n new) | (t, n, old, new, _, _) <- carries]
    , or [lost old new | (_, _, old, new, _, _) <- carries]
    , or [nonempty g ps >= 3 | (g, ps) <- groups]
    , or [gap ps | (_, ps) <- groups]
    , or [newZero old p new | (old, p@Groups {}, new) <- transitions]
    , Set.size (notes actions) >= 40
    , any ((>= 3) . length . filter isClear) (runs small actions)
    , or [afterRestore rest | Restore : rest <- tails actions]
    , or [zeroRequest t keys old | (old, Close t _ keys, _) <- transitions]
    , or [width left >= 300 && width right == 1 | Fork left right <- actions]
    , any interrupted (runs shortOrEvent transitions)
    , or [largeTree g ps | (g, ps) <- groups]
    , or [size >= 64 && size < 300 | a@Groups {} <- actions, let size = length (termsOf a)]
    , or [treeFork n ps l r | (Groups _ n ps, Fork l r) <- zip actions (drop 1 actions)]
    , any (uncurry consecutive) (zip actions (drop 1 actions)) ]
  where
    consecutive :: Action Plain -> Action Plain -> Bool
    consecutive a b = isClear a && isClear b

    shortOrEvent :: (Book Plain, Action Plain, Book Plain) -> Bool
    shortOrEvent (_, a, new) = valid && size >= 10 && size <= 200
      where
        size = Map.size (R.balances new)
        valid :: Bool
        valid = case a of
            Post {} -> let n = length (termsOf a) in n >= 1 && n <= 3
            Clear    -> True
            Close {} -> True
            Carry {} -> True
            Restore  -> True
            _        -> False

    interrupted :: [(Book Plain, Action Plain, Book Plain)] -> Bool
    interrupted run = length posts >= 100 && any isClear inside && any isCarry inside
                   && any isClose inside && restoreSeen
      where
        posts = [a | (_, a@Post {}, _) <- run]
        inside = dropWhileEnd between
               $ dropWhile between [a | (_, a, _) <- run]
        restoreSeen = any isRestore inside

        isRestore :: Action Plain -> Bool
        isRestore Restore = True
        isRestore _       = False

        between :: Action Plain -> Bool
        between Post {} = False
        between _       = True

        isClose :: Action Plain -> Bool
        isClose Close {} = True
        isClose _        = False

    largeTree :: Int -> [[Input Plain]] -> Bool
    largeTree g ps = length rows >= 300 && length ps > g && gap ps
                  && sum (map Set.size sets) > Set.size (Set.unions sets)
      where
        batchesOfTerms = [termsOf (Post 0 xs) | xs <- ps]
        rows = concat batchesOfTerms
        sets = [Set.fromList [k | (_, _, k, _) <- xs] | xs <- batchesOfTerms]

    treeFork :: Int -> [[Input Plain]] -> [Step Plain] -> [Step Plain] -> Bool
    treeFork n ps [Step _ Clear, Step _ p@Post {}] [Step _ (Close t _ keys)] =
        n < t && length (termsOf p) >= 300 && or
            [v > 0 && k `elem` keys | xs <- ps, (_, v, k) <- xs]
    treeFork _ _ _ _ = False

    actions :: [Action Plain]
    actions = [a | Step _ a <- steps]
    books :: [Book Plain]
    books   = scanl (flip reference) R.empty actions
    sizes   = map (Map.size . R.balances) books
    postings :: [[R.Row Int (Base Plain)]]
    postings = [termsOf p | p@Post {} <- actions]
            ++ [termsOf (Post n xs) | Groups _ n ps <- actions, xs <- ps]
    batches = map termsOf actions
    adjacent = zip batches (drop 1 batches)
    transitions = zip3 books actions (drop 1 books)
    carries :: [(Int, Int, Book Plain, Book Plain, Set.Set (Key Plain), [Action Plain])]
    carries =
        [ (t, n, old, new, dropped, rest)
        | ((old, Carry _ t n, new), _ : rest) <- zip transitions (tails actions)
        , let dropped = Map.keysSet (R.balances old) Set.\\ Map.keysSet (R.balances new) ]
    clears :: [([Action Plain], [Action Plain])]
    clears =
        [ (takeWhile (not . isClear) (reverse before), takeWhile (not . isClear) after)
        | (before, Clear : after) <- zip (inits actions) (tails actions) ]
    groups :: [(Int, [[Input Plain]])]
    groups = [(max 1 (min g size), ps) | Groups g _ ps <- actions, let size = length ps]

    shared :: [Action Plain] -> [Action Plain] -> Bool
    shared before after = not $ Set.disjoint (notes before) (notes after)

    nonempty :: Int -> [[Input Plain]] -> Int
    nonempty g ps = length
                  $ filter (any positive)
                  $ roundRobin g ps

    single :: Action Plain -> Bool
    single p@Post {} = length (termsOf p) == 1
    single _         = False

    small :: Action Plain -> Bool
    small a = single a || isClear a

    isClear :: Action Plain -> Bool
    isClear Clear = True
    isClear _     = False

    runs :: (a -> Bool) -> [a] -> [[a]]
    runs predicate = groupBy (\a b -> predicate a && predicate b)

    notes :: [Action Plain] -> Set.Set Int
    notes xs = Set.fromList [n | a <- xs, (n, _, _, _) <- termsOf a]

    width :: [Step Plain] -> Int
    width xs = sum [length (termsOf a) | Step _ a <- xs]

    newSmall :: Book Plain -> [Action Plain] -> Bool
    newSmall book next = or
        [ part < first && Map.notMember (snd part) (R.groupsOf book)
        | Just first <- [Set.lookupMin (R.members book)]
        , a <- next
        , (_, _, k, _) <- termsOf a
        , let part = partKey (Proxy @(Base Plain)) k ]

    reposted :: Set.Set (Key Plain) -> Action Plain -> Bool
    reposted dropped a = or [Set.member k dropped | (_, _, k, _) <- termsOf a]

    inWindow :: Int -> Set.Set (Key Plain) -> R.Row Int (Base Plain) -> Bool
    inWindow t dropped (n, _, k, _) = n >= t && Set.member k dropped

    mixed :: [R.Row Int (Base Plain)] -> Bool
    mixed xs = not (Set.disjoint nots hats)
      where
        nots = Set.fromList [k | (_, NotSide, k, _) <- xs]
        hats = Set.fromList [k | (_, HatSide, k, _) <- xs]

    sensitive :: Book Plain
              -> [R.Row Int (Base Plain)]
              -> [R.Row Int (Base Plain)]
              -> Bool
    sensitive book [(_, s, k, a)] [(_, t, l, b)] =
        k == l && bits (start + x + y) /= bits (start + y + x)
      where
        start = Map.findWithDefault 0 k (R.balances book)
        x     = R.delta s a
        y     = R.delta t b
    sensitive _ _ _ = False

    hasNote :: Int -> Book Plain -> Bool
    hasNote n book = any (\(m, _, _, _) -> n == m) (R.history book)

    allZero :: Int -> Book Plain -> Bool
    allZero t book = not (Map.null sums) && all (== 0) sums
      where
        sums = Map.fromListWith (+)
            [(k, R.delta s (toRational v)) | (n, s, k, v) <- R.history book, n < t]

    lost :: Book Plain -> Book Plain -> Bool
    lost old new = 4 * Set.size (Set.difference before after) > Set.size before
      where
        before = present old
        after  = present new

    present :: Book Plain -> Set.Set (Key Plain)
    present book = Set.union indexed recorded
      where
        indexed  = Map.keysSet (R.balances book)
        recorded = Set.fromList [k | (_, _, k, _) <- R.history book]

    positive :: [Input Plain] -> Bool
    positive = any (\(_, v, _) -> v > 0)

    gap :: [[Input Plain]] -> Bool
    gap ps = or [null a && positive b && positive c | a : b : c : _ <- tails (drop 1 ps)]

    newZero :: Book Plain -> Action Plain -> Book Plain -> Bool
    newZero old action new = or
        [ Set.notMember k (present old) && Map.lookup k (R.balances new) == Just 0
        | (k, 0) <- Map.toList exact ]
      where
        exact :: Map.Map (Key Plain) Rational
        exact = Map.fromListWith (+)
            [(k, R.delta s (toRational v)) | (_, s, k, v) <- termsOf action]

    afterRestore :: [Action Plain] -> Bool
    afterRestore rest = or [any isCarry more | Post {} : more <- tails rest]

    isCarry :: Action Plain -> Bool
    isCarry Carry {} = True
    isCarry _        = False

    zeroRequest :: Int -> [Key Plain] -> Book Plain -> Bool
    zeroRequest t keys book = absent `elem` keys && any cancels keys
      where
        cancels :: Key Plain -> Bool
        cancels k = not (null values) && sum values == 0
          where
            values = [R.delta s v | ((n, s, l), v) <- Map.toList (R.flows book), n < t, l == k]

-- | Use the same seeds for coverage and both hashes. The last eight runs exercise long
-- sequences of small postings and forks after grouped updates.
samples :: Mode h => [[Step h]]
samples = [unGen (traceGen (seed > 32)) (mkQCGen seed) 30 | seed <- [1 .. 40]]

-- | Pin the fraction of histories with each feature in declaration order.
coverage :: IO ()
coverage = do
    let counts :: [Int]
        counts = map (length . filter id)
               $ transpose
               $ map features samples
        size = length (samples @Plain)
        limits :: [(String, Int)]
        limits =
            [ ("forty single postings", 30)
            , ("one large posting", 20)
            , ("over three hundred indexed bases", 20)
            , ("doubling", 90)
            , ("new minimum component and group", 20)
            , ("reposted dropped base", 25)
            , ("dropped base in window", 20)
            , ("large flow after clear", 20)
            , ("note across clear", 40)
            , ("both sides in one posting", 30)
            , ("equal adjacent amounts", 90)
            , ("order-sensitive additions", 75)
            , ("existing carry destination", 25)
            , ("empty carry result", 20)
            , ("over a quarter removed", 40)
            , ("three nonempty groups", 55)
            , ("empty posting between others", 55)
            , ("new zero in tree", 45)
            , ("forty notes", 20)
            , ("repeated small clears", 15)
            , ("post and carry after decoding", 50)
            , ("absent and zero settlement bases", 50)
            , ("unequal forks", 12)
            , ("interrupted short postings", 17)
            , ("large tree with shared bases", 15)
            , ("medium tree", 15)
            , ("fork after tree", 15)
            , ("successive clears", 15) ]
    putStrLn ("ledger coverage /" ++ show size ++ " " ++ show counts)
    length counts `shouldBe` length limits
    forM_ (zip counts limits) $ \(count, (name, limit)) ->
        unless (count * 100 >= limit * size) $
            expectationFailure (name ++ ": " ++ show count ++ " of " ++ show size)

-- | Shrink failing examples while preserving the chosen hash distribution.
checkTraces :: forall h. Mode h => Proxy h -> IO ()
checkTraces _ = forM_ (samples @h) $ \steps -> do
    result <- Q.quickCheckWithResult Q.stdArgs { Q.maxSuccess = 1, Q.chatty = False }
            $ Q.forAllShrink (pure steps) shrinkTrace
            $ \xs -> case walk R.empty L.emptyLedger xs of
                Left message -> Q.counterexample message False
                Right ()     -> Q.property True
    unless (Q.isSuccess result) $ expectationFailure (Q.output result)

-- * Fixed boundaries

-- | Turn a pure first difference into an Hspec failure.
assertReads :: Check -> IO ()
assertReads = either expectationFailure pure

-- | Compare the chosen versions after one new term at a time.
prefixes :: Int
         -> (Int -> [Action Plain])
         -> (Int -> Bool)
         -> (Book Plain -> LedgerAt Plain -> Check)
         -> IO ()
prefixes count actions readAt compareVersion = go 1 R.empty L.emptyLedger
  where
    go :: Int -> Book Plain -> LedgerAt Plain -> IO ()
    go i book ledger
        | i > count = pure ()
        | otherwise = do
            let changes = actions i
                next    = foldl' (flip reference) book changes
            actual <- requireRight
                    $ foldM (flip apply) ledger changes
            when (readAt i) $
                assertReads
                    $ atStep i
                    $ compareVersion next actual
            go (i + 1) next actual

-- | Change the read interval, interleave another component, and cross a carry boundary.
singleEntries :: IO ()
singleEntries = forM_ [(1, False, False), (7, False, False), (100, False, False),
                       (1, True, False), (1, False, True)] $ \(interval, mix, reset) ->
    prefixes 600 (actions mix reset) (due interval) componentReads
  where
    due :: Int -> Int -> Bool
    due interval i = i == 600 || i `mod` interval == 0

    actions :: Bool -> Bool -> Int -> [Action Plain]
    actions mix reset i =
        [Post 0 [(NotSide, 0.1, key Cash (i `mod` 13) 1 1)]]
        ++ [Post 1 [(HatSide, 0.5, key Sales i 2 2)] | mix, even i]
        ++ [Clear | reset, i == 200]
        ++ [Carry False 1 2 | reset, i == 400]

-- | Release four readers together after forcing only the indexes. Each thread obtains
-- the ledger from the gate, so they share the ledger but evaluate their own reads.
parallelReads :: IO ()
parallelReads = forM_ [1 .. 50] $ \note -> do
    let batchTerms :: [Input Plain]
        batchTerms = wide 300 (fromIntegral note)
        extraTerm  = (HatSide, 0.1, key Sales 12 1 1)
    race [Post note batchTerms]
    race [Post note batchTerms, Post note [extraTerm]]
  where
    race :: [Action Plain] -> IO ()
    race actions = do
        let book = foldl' (flip reference) R.empty actions
            keys = Map.keysSet (R.balances book)
        ledger <- requireRight
                $ foldM (flip apply) L.emptyLedger actions
        _ <- evaluate (Set.size keys)
        evaluate (L.forceIndexes ledger)
        ready <- newEmptyMVar
        gate  <- newEmptyMVar
        done  <- newEmptyMVar
        let reader :: IO ()
            reader = do
                putMVar ready ()
                shared <- readMVar gate
                assertReads (indexReads (-1) keys book shared)
        replicateM_ 4 (forkFinally reader (putMVar done))
        replicateM_ 4 (takeMVar ready)
        putMVar gate ledger
        results <- replicateM 4 (takeMVar done)
        mapM_ (either throwIO pure) results

-- | Empty and zero-only batches preserve even the encoded note and membership sets.
noEntries :: IO ()
noEntries = forM_ [L.emptyLedger, populated] $ \ledger -> do
    let zeros :: Posting Double (Base Plain)
        zeros = posting [(NotSide, 0, absent), (HatSide, -0.0, absent)]
    forM_ [L.post 1 mempty, L.post 1 zeros, L.postGroups 3 1 [mempty, zeros]] $ \change ->
        encode (change ledger) `shouldBe` encode ledger
  where
    populated :: LedgerAt Plain
    populated = L.post 0 initial L.emptyLedger
      where
        initial :: Posting Double (Base Plain)
        initial = posting [(NotSide, 1, key Cash 1 1 1)]

-- | A posting evaluates its note, so a buffered entry does not keep the caller's data alive. A
-- settlement applies the selection to every note with flows, even when no requested base has one.
evaluationDepth :: IO ()
evaluationDepth = forM_ [ledger, decode (encode ledger)] $ \version -> do
    evaluate (L.post (error "forced note") sale version)
        `shouldThrow` errorCall "forced note"
    evaluate (L.settle retainedEarningsRule unread requested 1 version)
        `shouldThrow` errorCall "forced selection"
  where
    ledger :: LedgerAt Plain
    ledger = L.post 0 sale L.emptyLedger

    sale :: Posting Double (Base Plain)
    sale = posting [(NotSide, 1, key Sales 1 1 1)]

    unread :: Int -> Bool
    unread _ = error "forced selection"

    requested :: HashSet.HashSet (Key Plain)
    requested = HashSet.singleton (key Sales 2 2 2)

-- | Probe both neighbors of every power of two reached during growth.
growth :: IO ()
growth = prefixes 1100 actions (`Set.member` checkpoints) compareVersion
  where
    actions :: Int -> [Action Plain]
    actions i = [Post 0 [(NotSide, 1, key Cash i 1 1)]]

    checkpoints :: Set.Set Int
    checkpoints = Set.fromList
        (1100 : [2 ^ k + d | k <- [0 .. 10 :: Int], d <- [-1 .. 1]])

    compareVersion :: Book Plain -> LedgerAt Plain -> Check
    compareVersion book = verify (-1) seen book
      where
        seen = Map.keysSet (R.balances book)

-- | Distinguish a rounded index from exact carry and from regrouping before addition. Settlement
-- adds the notes in ascending order; the last three notes have the opposite order by hash.
roundingOrder :: IO ()
roundingOrder = assertReads $ walk R.empty L.emptyLedger (map (Step True) actions)
  where
    a = key Sales 1 2 3
    b = key Cash maxBound 2 3
    actions :: [Action Plain]
    actions =
        [ Post 0 [(NotSide, large, a)]
        , Post 0 [(NotSide, 1, a), (NotSide, 1, a)]
        , Post 0 [(HatSide, large, a), (NotSide, 0.5, b)]
        , Restore
        , Carry False 1 1
        , Post 1 [(NotSide, 0.3, a), (NotSide, 0.1, a)]
        , Carry True 2 2
        , Post 3 [(NotSide, encodeFloat 1 (-1074), b), (NotSide, 2 ^ (900 :: Int), b)]
        , Carry False 4 5
        , Clear
        , Post 10 [(NotSide, large, a)]
        , Post 40 [(NotSide, 1, a)]
        , Post 70 [(NotSide, 1, a)]
        , Close 71 71 [a] ]

-- | Carry away bases on both sides of the terms that stay. Those terms keep their equal amounts
-- when the ledger numbers the remaining bases again, and no closed base leaves a term behind.
renumbering :: IO ()
renumbering = assertReads $ walk R.empty L.emptyLedger (map (Step True) actions)
  where
    closed :: [Int] -> [Input Plain]
    closed items = [(side, 1, key Cash i 1 1) | side <- [NotSide, HatSide], i <- items]
    actions :: [Action Plain]
    actions =
        [ Post 0 (closed [1 .. 40])
        , Post 5 [(NotSide, v, key Sales i 1 1) | (i, v) <- zip [1 ..] [2, 2, 2, 2, 2, 0.1]]
        , Post 0 (closed [41 .. 80])
        , Clear
        , Carry False 5 1
        , Post 5 [(HatSide, 2, key Sales 2 1 1), (HatSide, 2, key Cash 1 1 1)] ]

-- * Stored indexes

-- | Flows by note, component, side and base.
type Flows = [(Int, [(Component Plain, [(PostSide, [(Key Plain, Double)])])])]

-- | The four maps after the journal, as pairs in written order. Pairs in a list and in a map have
-- the same encoding, so a test can also write what no ledger writes.
data Indexes = Indexes
    { storedNets   :: [(Component Plain, [(Key Plain, Double)])]
    , storedSides  :: [(Component Plain, [(Key Plain, (Double, Double))])]
    , storedFlows  :: Flows
    , storedGroups :: [(Label Plain Int, [Component Plain])] }

-- | Encode terms of note 0 and the indexes in the order of the ledger format.
storedForm :: [Input Plain] -> Indexes -> Bytes.ByteString
storedForm terms (Indexes nets sides flows groups) =
    encode (R.journal book) <> encode (nets, sides, flows, groups)
  where
    book :: Book Plain
    book = R.post 0 (posting terms) R.empty

-- | The base of the stored posting.
cash :: Key Plain
cash = key Cash 1 1 1

-- | Another base of the same component.
revenue :: Key Plain
revenue = key Sales 1 1 1

-- | A base of another component in the same group.
distant :: Key Plain
distant = key Cash 1 2 1

-- | The component of 'cash' and 'revenue'.
near :: Component Plain
near = partKey (Proxy @(Base Plain)) cash

-- | The component of 'distant'.
far :: Component Plain
far = partKey (Proxy @(Base Plain)) distant

-- | One flow of note 0 on the Not side.
flowOf :: Key Plain -> Double -> Flows
flowOf k value = [(0, [(near, [(NotSide, [(k, value)])])])]

-- | The indexes of a single posting of 2 to 'cash'.
onePosting :: Indexes
onePosting = Indexes
    { storedNets   = [(near, [(cash, 2)])]
    , storedSides  = [(near, [(cash, (2, 0))])]
    , storedFlows  = flowOf cash 2
    , storedGroups = [(snd near, [near])] }

-- | Decoding keeps every index as written, even where the side totals or the groups lack the
-- components of the journal. A posting then adds its own component to them, and no other.
partialIndexes :: IO ()
partialIndexes = forM_ [(a, b) | a <- [False, True], b <- [False, True]] $ \(sided, listed) -> do
    let terms = [(NotSide, 2, cash), (NotSide, 3, distant)]
        added = [(HatSide, 1, revenue)]
        others = [(far, [(distant, (3, 0))]) | sided]
        before = storedForm terms Indexes
            { storedNets   = [(near, [(cash, 5)])]
            , storedSides  = [(near, [(cash, (2, 0))]) | sided] ++ others
            , storedFlows  = []
            , storedGroups = [(snd near, [near, far]) | listed] }
        after = storedForm (terms ++ added) Indexes
            { storedNets   = [(near, [(cash, 5), (revenue, -1)])]
            , storedSides  = (near, [(cash, (2, 0)) | sided] ++ [(revenue, (0, 1))]) : others
            , storedFlows  = [(0, [(near, [(HatSide, [(revenue, 1)])])])]
            , storedGroups = [(snd near, near : [far | listed])] }
        ledger = decode before :: LedgerAt Plain
    encode ledger `shouldBe` before
    L.componentsOf ledger (snd near) `shouldBe` concat [[near, far] | listed]
    encode (L.post 0 (posting added) ledger) `shouldBe` after

-- | A stored total or flow of zero reads as one that was never written.
zeroIndexes :: IO ()
zeroIndexes = encode (decode zeros :: LedgerAt Plain) `shouldBe` storedForm terms onePosting
  where
    terms = [(NotSide, 2, cash)]
    zeros = storedForm terms onePosting
        { storedSides = [(near, [(cash, (2, 0)), (revenue, (0, 0))])]
        , storedFlows = [(0, [(near, [(HatSide, [(cash, 0)]), (NotSide, [(cash, 2)])])])] }

-- | Reject maps out of order, maps that disagree with the partition, and totals and flows that no
-- posting can produce.
invalidIndexes :: IO ()
invalidIndexes = forM_ cases $ \(name, indexes) -> do
    let result :: Either (Bytes.ByteString, Int64, String)
                         (Bytes.ByteString, Int64, LedgerAt Plain)
        result = decodeOrFail (storedForm [(NotSide, 2, cash)] indexes)
    case result of
        Left (_, _, message)
            | "Ledger Binary" `isInfixOf` message -> pure ()
            | otherwise -> expectationFailure (name ++ ": " ++ message)
        Right _ -> expectationFailure (name ++ " was accepted")
  where
    notNumber :: Double
    notNumber = 0 / 0
    cases :: [(String, Indexes)]
    cases =
        [ ("repeated base", onePosting { storedNets = [(near, [(cash, 2), (cash, 2)])] })
        , ("bases in descending order",
           onePosting { storedSides = [(near, [(revenue, (1, 0)), (cash, (2, 0))])] })
        , ("balance in another component", onePosting { storedNets = [(near, [(distant, 2)])] })
        , ("side total in another component",
           onePosting { storedSides = [(near, [(distant, (2, 0))])] })
        , ("flow in another component", onePosting { storedFlows = flowOf distant 2 })
        , ("component in another group", onePosting { storedGroups = [(Label 2 0, [near])] })
        , ("negative Not total", onePosting { storedSides = [(near, [(cash, (-2, 0))])] })
        , ("Hat total that is not a number",
           onePosting { storedSides = [(near, [(cash, (2, notNumber))])] })
        , ("negative flow", onePosting { storedFlows = flowOf cash (-2) })
        , ("flow that is not a number", onePosting { storedFlows = flowOf cash notNumber }) ]

-- * Evaluator observations

-- | The table supplies both books for each actor at each event.
type Batches = ([Input Crowded], [Input Crowded])

-- | Each simultaneous stage has one output per actor, even when it is empty.
type Table = Map.Map (Term, Event, Int) Batches

-- | Two rejected actions, alone or with an exception in a value that no action reads: a posting,
-- the message of a failure, or the write of a third agent, or the shared state of the model.
data Failure
    = Success
    | Rejected
    | Exceptional
    | Unreadable
    | Unwritten
    | Unshared
    deriving stock (Eq)

-- | Each agent records the number of its postings in its last stage.
newtype Tally f = Tally { calls :: HK f (Maybe Int) }
    deriving stock (Generic)

deriving anyclass instance Binary (Tally Val)

deriving anyclass instance NFData (Tally Val)

-- | Every stage writes the record.
newtype Write = Write { calls :: Maybe Int }
    deriving stock (Generic)
    deriving anyclass (NFData)

-- | The account and contract ledgers share the collision-heavy partition.
data Actors

instance ModelSig Actors where
    type EventT Actors = Event
    type KeyT Actors = Int
    type BaseT Actors = Base Crowded
    type ParamsT Actors = (Failure, Table)
    type CommonT Actors = Maybe Int
    type RecordT Actors = Tally

    initialState = pure (Tally Nothing)
    records      = C.RecordRules Tally { calls = C.stageWritten Keep }

    stageOf _ Turn  = C.stageInTurn turns (act Turn)
      where
        turns :: C.Turns Actors
        turns = C.turnsBy (Map.keys <$> C.population)
    stageOf _ event = C.stage (act event)
    settlement = Eval.SettlementSpec retainedEarningsRule select
      where
        select :: (Failure, Table) -> Int -> () -> [(Component Crowded, [Base Crowded])]
        select _ _ _ = [(partKey (Proxy @(Base Crowded)) sales, [HatNot :< sales])]

-- | The common source for terminal settlement.
sales :: Key Crowded
sales = key Sales 1 1 1

-- | A small population with several chunk boundaries and a short final chunk.
agents :: [Int]
agents = [1 .. 37]

-- | Later periods introduce new items. Shared items carry distinct writer annotations.
inputs :: Term -> Event -> Int -> Batches
inputs term event agent = (map account positions, map contract positions)
  where
    positions :: [Int]
    positions = case agent `mod` 5 of
        0 -> []
        1 -> [1]
        2 -> [1 .. 5]
        3 | agent == 3 -> [1 .. 60]
          | otherwise  -> [1 .. 5]
        _ -> [1, 2]

    value :: Int -> Double
    value i
        | agent `mod` 5 == 4               = 0
        | agent == 1 && event == Collect = large
        | i == 1 || i == 5 || i == 60    = 1
        | otherwise                      = 0.1

    side :: Int -> PostSide
    side i
        | i `mod` 4 == 0 = HatSide
        | otherwise      = NotSide

    item :: Int -> Int
    item i
        | i `mod` 3 /= 0   = 1
        | term == toTerm 3 = i + 100
        | otherwise        = i

    account :: Int -> Input Crowded
    account i = (side i, value i, (Label Sales 0, Label (item i) agent, Label 1 0, Label 1 0))

    contract :: Int -> Input Crowded
    contract i = (side (i + 1), value i, key Cash (item i) 3 2)

-- | The only exogenous actions, in absolute terms.
actionTable :: Table
actionTable = Map.fromList
    [ ((term, event, agent), inputs term event agent)
    | term <- map toTerm [1 .. 3]
    , event <- [Collect, Respond, Turn]
    , agent <- agents ]

-- | Translate each input to one separate call in the action.
asEntry :: Input Crowded -> C.Entries (Base Crowded)
asEntry (NotSide, v, k) = v C..@ (C.Not C.:< k)
asEntry (HatSide, v, k) = v C..@ (C.Hat C.:< k)

-- | The exceptional actor follows both failing actors in key order.
act :: Event -> C.Act Actors Write
act event = do
    agent            <- C.me
    term             <- C.now
    (failure, plans) <- C.param id
    case Map.lookup (term, event, agent) plans of
        Nothing -> C.failWith "missing input"
        Just (accounts, contracts)
            | failure /= Success && agent == 4  -> C.failWith "first rejection"
            | failure /= Success && agent == 21 -> C.failWith "second rejection"
            | failure == Exceptional && agent == 37 -> do
                C.post (error "forced posting value" C..@ (C.Not C.:< sales))
                pure (Write Nothing)
            | failure == Unreadable && agent == 37 -> C.failWith (error "forced message")
            | failure == Unwritten && agent == 37 -> pure (Write (Just (error "forced write")))
            | otherwise -> do
                mapM_ (C.post . asEntry) accounts
                mapM_ (C.postContract . asEntry) contracts
                pure (Write (Just (length accounts + length contracts)))

-- | How a run evaluates the agents of a stage: as its user chose, or in groups that the library
-- chooses.
data Workers
    = Chosen Eval.Par
    | Automatic
    deriving stock (Show)

-- | Execution choices for a single run.
data Settings = Settings
    { useTree :: Bool
    , window  :: LedgerPolicy
    , workers :: Workers
    }
    deriving stock (Show)

-- | Run the same table under each choice of grouping, retention and parallelism.
settings :: IO [[Settings]]
settings = do
    windows <- requireRight (traverse mkWindowLength [1, 2])
    pure [ [Settings tree policy division | division <- divisions]
         | tree <- [False, True]
         , policy <- KeepAll : map CarryoverAfter windows ]
  where
    divisions :: [Workers]
    divisions = Chosen Eval.Sequential
              : Automatic
              : map (Chosen . Eval.ParChunk) [1, 4, 16, 100]

-- | Keep only the ordered snapshots, including settlement and retention.
execute :: Settings -> Failure -> IO (Either EvalError [M.Snapshot Actors])
execute config failure = do
    run  <- runOf 1 3
    spec <- specification config failure agents actionTable
    pure (reverse . fst <$> Eval.runAll spec run (flip (:)) [])

-- | A model whose agents take their actions from a table.
specification :: Settings
              -> Failure
              -> [Int]
              -> Table
              -> IO (Eval.Spec Actors)
specification config failure population plans = do
    model <- requireRight (M.mkModel @Actors setupInput)
    requireRight
        $ M.specOf
        $ divide
        $ M.withRetention (window config)
        $ commit model
  where
    divide :: M.Model Actors -> M.Model Actors
    divide = case workers config of
        Chosen par -> M.withParallel par
        Automatic  -> M.withParallelAgents

    commit :: M.Model Actors -> M.Model Actors
    commit
        | useTree config = M.withTreeCommit
        | otherwise      = id

    setupInput :: Eval.Setup Actors
    setupInput = Eval.Setup
        { Eval.setupParams    = (failure, plans)
        , Eval.setupAgents    = Map.fromList [(a, ()) | a <- reverse population]
        , Eval.setupShared    = shared
        , Eval.setupAccounts  = C.atStart []
        , Eval.setupContracts = C.atStart [] }

    shared :: Maybe Int
    shared
        | failure == Unshared = Just (error "forced shared state")
        | otherwise           = Nothing

-- | Evaluator note at one observation.
type Note = (KitEvent Event, Term)

-- | Expected values and the preceding observed ledger, including its key annotations.
type Prior = (R.Book Note (Base Crowded), Ledger Note (Base Crowded), Set.Set (Key Crowded))

-- | Read the table in actor order. Turns commit each call immediately.
stageBatches :: Bool -> Term -> Event -> [Posting Double (Base Crowded)]
stageBatches accounts term event = concatMap perAgent agents
  where
    perAgent :: Int -> [Posting Double (Base Crowded)]
    perAgent agent = case Map.lookup (term, event, agent) actionTable of
        Nothing   -> error "incomplete stage table"
        Just pair -> case event of
            Turn -> map (posting . pure) (choose pair)
            _    -> [posting (choose pair)]

    choose :: Batches -> [Input Crowded]
    choose
        | accounts  = fst
        | otherwise = snd

-- | Check the order-sensitive wire image against public commits on the preceding snapshot.
-- Check numeric indexes and journal sequences separately against the flat reference.
observe :: Settings
        -> Bool
        -> Prior
        -> M.Snapshot Actors
        -> IO Prior
observe config accounts (old, previous, seen) point = do
    let phase = M.snapWhen point
        term  = M.snapTerm point
        pair  = Internal.snapshotLedgers point
        label :: String
        label = show (config, term, phase, accounts)
    book <- case phase of
        M.After event -> do
            let ps :: [Posting Double (Base Crowded)]
                ps      = stageBatches accounts term event
                note    = (Model event, term)
                start   = reset event L.clearFlows previous
                initial = reset event R.clear old
                commitOne :: Posting Double (Base Crowded)
                          -> Ledger Note (Base Crowded)
                          -> Ledger Note (Base Crowded)
                commitOne = L.post note
                addOne :: Posting Double (Base Crowded)
                       -> R.Book Note (Base Crowded)
                       -> R.Book Note (Base Crowded)
                addOne = R.post note
                tree    = useTree config && event /= Turn
                public :: Ledger Note (Base Crowded)
                public
                    | tree      = L.postGroups 61 note ps start
                    | otherwise = foldl' (flip commitOne) start ps
                expected :: R.Book Note (Base Crowded)
                expected
                    | tree      = R.postGroups 61 note ps initial
                    | otherwise = foldl' (flip addOne) initial ps
            let recorded = pick pair
            assertReads $ same ("stage bytes " ++ label) (encode public) (encode recorded)
            pure expected
        M.TermEnd
            | accounts -> pure $ R.settle selected (Set.singleton sales) (Settlement, term) old
            | otherwise -> pure old
        M.NextBoundary -> pure (retained term)
    let actual  = pick pair
        current = Map.keysSet (R.balances book)
        known   = Set.union seen current
    assertReads $ do
        indexReads (Init, toTerm 0) known book actual
        journalReads book (L.journal actual)
    pure (book, actual, known)
  where
    pick :: Eval.Ledgers Actors -> Ledger Note (Base Crowded)
    pick
        | accounts  = Eval.accountLedger
        | otherwise = Eval.contractLedger

    reset :: Event -> (a -> a) -> a -> a
    reset Collect f = f
    reset _       _ = id

    selected :: Note -> Bool
    selected (Model _, t) = t == M.snapTerm point
    selected _            = False

    retained :: Term -> R.Book Note (Base Crowded)
    retained next = case window config of
        KeepAll -> old
        CarryoverAfter width ->
            let cutoff :: Term
                cutoff = foldr (const prevTerm) next [1 .. unWindowLength width]
            in R.carry (not accounts) ((< cutoff) . snd) (Carryover, cutoff) old
        CarryoverEvery {} -> error "unexpected periodic policy"

-- | Compare all fifteen observations, retaining the entire encoding including ignored marks.
observations :: Settings -> IO [(Bytes.ByteString, Bytes.ByteString)]
observations config = do
    points <- execute config Success >>= requireRight
    map (\p -> (M.snapTerm p, M.snapWhen p)) points `shouldBe` schedule
    forM_ [True, False] $ \accounts -> do
        _ <- foldM (observe config accounts) (R.empty, L.emptyLedger, Set.empty) points
        pure ()
    pure [ (encode a, encode b) | p <- points, let Eval.Ledgers a b = Internal.snapshotLedgers p ]
  where
    schedule :: [(Term, M.When Event)]
    schedule = concat
        [ [(t, M.After Collect), (t, M.After Respond), (t, M.After Turn),
           (t, M.TermEnd), (nextTerm t, M.NextBoundary)]
        | t <- map toTerm [1 .. 3] ]

-- | Parallel chunks must not change any representative or amount bit.
compareStrategies :: IO ()
compareStrategies = settings >>= mapM_ compareGroup
  where
    compareGroup :: [Settings] -> IO ()
    compareGroup [] = expectationFailure "empty strategy set"
    compareGroup (first : rest) = do
        baseline <- observations first
        forM_ rest $ \config -> do
            actual <- observations config
            assertReads $ same ("parallel bytes " ++ show config) baseline actual

-- | The shared state and all results are forced before selecting the first located failure.
failures :: IO ()
failures = do
    groups <- settings
    forM_ (concat groups) $ \config -> do
        rejected <- execute config Rejected
        (() <$ rejected) `shouldBe` Left expected
        forM_ exceptions $ \(failure, message) -> do
            result <- execute config failure
            evaluate (() <$ result) `shouldThrow` errorCall message
  where
    exceptions :: [(Failure, String)]
    exceptions =
        [ (Exceptional, "forced posting value")
        , (Unreadable, "forced message")
        , (Unwritten, "forced write")
        , (Unshared, "forced shared state") ]

    expected :: EvalError
    expected = EvalInvariant location

    location :: Located Text
    location = Located (Just "Term 1") firstStage (Just "4") Nothing "first rejection"
    firstStage = Just (StageIx 1)

-- | Enough agents for several rounds of the groups of 'M.withParallelAgents'.
crowd :: [Int]
crowd = [1 .. 1100]

-- | Agents far apart post to the same bases, and each writes its own mark on them, so the mark that
-- the ledger keeps shows which agent it took to be the first. Every fifth agent posts nothing, and
-- the last hundred agents post to a component of their own. The second stage repeats half of the
-- bases of the first. 'crowdCases' checks the cases that matter when agents are divided into
-- groups.
crowdTable :: Table
crowdTable = Map.fromList
    [ ((toTerm 1, event, agent), batches event agent)
    | event <- [Collect, Respond, Turn]
    , agent <- crowd ]
  where
    batches :: Event -> Int -> Batches
    batches event agent
        | event == Turn || agent `mod` 5 == 0 = ([], [])
        | agent == 501                        = (map account [1 .. 1500], contracts)
        | otherwise                           = (map account [1 .. agent `mod` 4], contracts)
      where
        account :: Int -> Input Crowded
        account i =
            ( side i
            , amountAt i
            , (Label Sales 0, Label (item i) agent, Label 1 0, Label region agent) )

        region :: Int
        region
            | agent > 1000 = 3
            | otherwise    = agent `mod` 3

        contracts :: [Input Crowded]
        contracts
            | agent `mod` 3 == 1 = [(NotSide, 0.7, contract)]
            | otherwise          = []

        contract :: Key Crowded
        contract = (Label Cash 0, Label (item 0) agent, Label 2 agent, Label 1 0)

        side :: Int -> PostSide
        side i
            | (agent + i) `mod` 4 == 0 = HatSide
            | otherwise                = NotSide

        amountAt :: Int -> Double
        amountAt i
            | i == 2 && even agent = 0.3
            | otherwise            = 0.1

        item :: Int -> Int
        item i = offset + (agent * 37 + i * 11) `mod` 400

        offset :: Int
        offset
            | event == Respond = 200
            | otherwise        = 0

-- | Two more account ledgers from which the large stages start: one with so many bases that it
-- keeps the entries of the first stage apart from its indexes, and that ledger with the first stage
-- already posted, read from a file without indexes, so that a posting has to add its component to
-- them again.
crowdStarts :: [(String, Ledger Note (Base Crowded))]
crowdStarts = [("many bases", crowded), ("without indexes", bare)]
  where
    opening :: Note
    opening = (Init, toTerm 0)

    crowded, repeated, bare :: Ledger Note (Base Crowded)
    crowded  = L.post opening (posting [(NotSide, 0.1, k) | k <- otherKeys]) L.emptyLedger
    repeated = foldl' (flip (L.post opening)) crowded (crowdPostings True Collect)
    bare     = decode (encode (L.journal repeated) <> encode (none, none, none, none))

    -- An empty map has the encoding of an empty list.
    none :: [()]
    none = []

-- | More bases than four times the entries of a large stage, in components that no agent posts to.
otherKeys :: [Key Crowded]
otherKeys =
    [ key title item owner region
    | title <- [Cash, Sales], owner <- [7, 8], region <- [7, 8], item <- [1 .. 1500] ]

-- | The postings of the crowd to one ledger in a stage, in agent order.
crowdPostings :: Bool -> Event -> [Posting Double (Base Crowded)]
crowdPostings accounts event =
    [posting (choose (crowdTable Map.! (toTerm 1, event, agent))) | agent <- crowd]
  where
    choose :: Batches -> [Input Crowded]
    choose
        | accounts  = fst
        | otherwise = snd

-- | One agent and the entries of its account posting, in the order in which a ledger takes them.
type Written = (Int, [(Double, Base Crowded)])

-- | The account postings of the crowd in a stage, in agent order.
written :: Event -> [Written]
written event = [(agent, entriesOf (crowdTable Map.! (toTerm 1, event, agent))) | agent <- crowd]
  where
    entriesOf :: Batches -> [(Double, Base Crowded)]
    entriesOf = reverse
              . A.foldEntries (\found value b -> (value, b) : found) []
              . postingAlg
              . posting
              . fst

-- | The large stage has the cases in which a wrong division of the agents, or a wrong way to put
-- their postings back in order, changes the ledger.
crowdCases :: IO ()
crowdCases = do
    let first, second, regrouped :: [Written]
        first     = written Collect
        second    = written Respond
        regrouped = concat groups

        groups :: [[Written]]
        groups = roundRobin 244 first

        known, used :: Set.Set (Key Crowded)
        known = Map.keysSet (firstUsers first)
        used  = Map.keysSet (firstUsers second)

        repeats, wrong :: Set.Set Int
        repeats = Set.unions (map startsWithLast groups)
        wrong   = Set.difference repeats (startsWithLast first)

        early, late :: [Written]
        (early, late) = span ((< 1024) . length . snd) first

    -- Both stages have more than two thousand entries, most of them in the posting of one agent.
    map (sum . sizes) [first, second] `shouldSatisfy` all (> 2 * 1024)
    maximum (sizes first) `shouldSatisfy` (> 1024)

    -- One of the starting ledgers has more bases than four times the entries of the first stage.
    length otherKeys `shouldSatisfy` (> 4 * sum (sizes first))

    -- Some component receives its first entry only after a posting that fills a chunk.
    Set.null (Set.difference (components (drop 1 late)) (components (early ++ take 1 late)))
        `shouldBe` False

    -- For some base, the first agent in agent order is not the first in the order of the groups.
    (firstUsers first == firstUsers regrouped) `shouldBe` False

    -- The second stage uses bases of the first and new ones.
    Set.null (Set.intersection used known) `shouldBe` False
    Set.null (Set.difference used known) `shouldBe` False

    -- Some agent starts with the last amount of the agent before it in its group, which is not the
    -- last amount of the agent before it in the stage.
    Set.null wrong `shouldBe` False
  where
    sizes :: [Written] -> [Int]
    sizes = map (length . snd)

    components :: [Written] -> Set.Set (Component Crowded)
    components agentsEntries = Set.fromList
        [partKey (Proxy @(Base Crowded)) k | (_, entries) <- agentsEntries, (_, _ :< k) <- entries]

    -- The first agent of a list that posts to each base.
    firstUsers :: [Written] -> Map.Map (Key Crowded) Int
    firstUsers agentsEntries = Map.fromListWith
        (\_ earlier -> earlier)
        [(k, agent) | (agent, entries) <- agentsEntries, (_, _ :< k) <- entries]

    -- The agents of a list whose first amount is the last amount before it.
    startsWithLast :: [Written] -> Set.Set Int
    startsWithLast agentsEntries = Set.fromList
        [ agent
        | ((_, before), (agent, (start, _) : _)) <- zip writers (drop 1 writers)
        , (end, _) : _ <- [reverse before]
        , end == start ]
      where
        writers :: [Written]
        writers = filter (not . null . snd) agentsEntries

-- | The division of a large stage does not show in the bytes of its ledgers, which are those of the
-- public commits in agent order. The ledger takes the postings already in that order, so one
-- division is enough for the other starting ledgers.
manyAgents :: IO ()
manyAgents = forM_ cases $ \(config, (name, start)) -> do
    points <- specification config Success crowd crowdTable >>= firstTermFrom start
    let stages :: [(Event, M.Snapshot Actors)]
        stages = zip [Collect, Respond] points

        compareBook :: Bool -> Ledger Note (Base Crowded) -> IO ()
        compareBook accounts opening =
            foldM_ (compareStage (name, config) (useTree config) accounts) opening stages

    map (M.snapWhen . snd) stages `shouldBe` map M.After [Collect, Respond]
    compareBook True start
    compareBook False L.emptyLedger
  where
    -- The snapshots of the first term, which starts from these accounts.
    firstTermFrom :: Ledger Note (Base Crowded) -> Eval.Spec Actors -> IO [M.Snapshot Actors]
    firstTermFrom start input = do
        run <- runOf 1 1
        Eval.Boundary spec range term index (Eval.Ledgers _ contracts) common states observed
            <- requireRight (Eval.initialWorld input run)
        let ledgers = Eval.Ledgers start contracts
            world   = Eval.Boundary spec range term index ledgers common states observed
        result <- requireRight (Eval.runTerm (flip (:)) [] world)
        case result of
            Nothing          -> fail "the run has no term"
            Just (points, _) -> pure (reverse points)

    cases :: [(Settings, (String, Ledger Note (Base Crowded)))]
    cases =
        [ (Settings tree KeepAll division, start)
        | tree <- [False, True]
        , (division, start) <- [(chosen, ("empty", L.emptyLedger)) | chosen <- divisions]
                            ++ [(Automatic, start) | start <- crowdStarts] ]

    divisions :: [Workers]
    divisions = Automatic : map Chosen [Eval.Sequential, Eval.ParChunk 7, Eval.ParChunk 600]

    compareStage :: Show name
                 => name
                 -> Bool
                 -> Bool
                 -> Ledger Note (Base Crowded)
                 -> (Event, M.Snapshot Actors)
                 -> IO (Ledger Note (Base Crowded))
    compareStage name tree accounts previous (event, point) = do
        assertReads $ same (show (name, accounts, event)) (encode expected) (encode actual)
        pure actual
      where
        note :: Note
        note = (Model event, toTerm 1)

        postings :: [Posting Double (Base Crowded)]
        postings = crowdPostings accounts event

        -- The flows of the opening entries end with the term before.
        entrance :: Ledger Note (Base Crowded)
        entrance
            | event == Collect = L.clearFlows previous
            | otherwise        = previous

        expected :: Ledger Note (Base Crowded)
        expected
            | tree      = L.postGroups 61 note postings entrance
            | otherwise = foldl' (flip (L.post note)) entrance postings

        actual :: Ledger Note (Base Crowded)
        actual
            | accounts  = Eval.accountLedger (Internal.snapshotLedgers point)
            | otherwise = Eval.contractLedger (Internal.snapshotLedgers point)

-- | Register reference comparisons with the model suite.
ledgerReferenceSpec :: Spec
ledgerReferenceSpec = describe "ledger reference" $ do
    it "covers the generated histories" coverage
    it "matches histories with ordinary hashes" $ checkTraces (Proxy @Plain)
    it "matches histories with colliding hashes" $ checkTraces (Proxy @Crowded)
    it "reads component and side prefixes at different intervals" singleEntries
    it "shares the first index reads across threads" parallelReads
    it "keeps empty and zero postings invisible" noEntries
    it "evaluates the note of a posting and the selection of a settlement" evaluationDepth
    it "reads across powers of two" growth
    it "separates sequential rounding from exact carry" roundingOrder
    it "renumbers the terms that carryover keeps" renumbering
    it "restores indexes that lack a component" partialIndexes
    it "reads stored zero totals and flows as absent" zeroIndexes
    it "rejects indexes that no ledger writes" invalidIndexes
    it "commits both books in actor order under every strategy" compareStrategies
    it "forces every result before choosing the least failing key" failures
    it "has a large stage whose division could show" crowdCases
    it "commits a large stage in agent order under every strategy" manyAgents
