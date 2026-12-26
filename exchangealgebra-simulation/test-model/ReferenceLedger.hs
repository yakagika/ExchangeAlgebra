{-# LANGUAGE CPP #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Compute the indexed ledger laws from an ordered journal and four flat collections.
-- Read checked postings with 'rows', choose 'post' or 'postGroups' for index rounding,
-- and use 'carry' to replace expired entries. No update reads the evaluator's ledger.
module ReferenceLedger where

import Data.Binary (Binary, encode)
import Data.ByteString.Lazy (ByteString)
#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.List (partition)
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import qualified Data.Set as Set

import qualified ExchangeAlgebra.Accounting.Closing as Closing
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass)
import qualified ExchangeAlgebra.Algebra as A
import ExchangeAlgebra.Algebra.Base (Hat(..), HatBaseClass(..))
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , Posting
                                       , postingAlg
                                       , sideHat )
import qualified ExchangeAlgebra.Journal as J
import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import TreeCommitModel (roundRobin, treeSum)

-- * Entries and index updates

-- | A nonzero term, with its note and magnitude in posting order.
type Row n b = (n, PostSide, BasePart b, Double)

-- | The balance follows the addition history, even after the journal is rounded.
data Book n b = Book
    { history  :: [Row n b]
    , balances :: Map.Map (BasePart b) Double
    , sides    :: Map.Map (BasePart b) (Double, Double)
    , flows    :: Map.Map (n, PostSide, BasePart b) Double
    , members  :: Set.Set (PartKey b)
    }

-- | No base has ever received an entry.
empty :: Book n b
empty = Book [] Map.empty Map.empty Map.empty Set.empty

-- | Read terms in the public fold order. Checked and settlement entries have concrete sides.
rows :: forall n b. Partition b => n -> A.Alg Double b -> [Row n b]
rows note = reverse . A.foldEntries collect []
  where
    collect :: [Row n b] -> Double -> b -> [Row n b]
    collect result 0 _ = result
    collect result value term = (note, side, base term, value) : result
      where
        side = case hat term of
            Not    -> NotSide
            Hat    -> HatSide
            HatNot -> error "wildcard side in a checked entry"

-- | Apply a side only when computing a signed balance.
delta :: Num a => PostSide -> a -> a
delta NotSide = id
delta HatSide = negate

-- | Split a magnitude into its Not and Hat contributions.
split :: Num a => PostSide -> a -> (a, a)
split NotSide value = (value, 0)
split HatSide value = (0, value)

-- | Add the two sides independently.
plus :: Num a => (a, a) -> (a, a) -> (a, a)
plus (a, b) (c, d) = (a + c, b + d)

-- | Append once and update the three numeric maps one scalar at a time.
append :: forall n b. (Ord n, Partition b)
       => [Row n b] -> Book n b -> Book n b
append terms book = foldl' add book { history = history book ++ terms } terms
  where
    proxy = Proxy @b

    add :: Book n b -> Row n b -> Book n b
    add old (note, side, key, value) = old
        { balances = Map.insertWith (+) key (delta side value) (balances old)
        , sides    = Map.insertWith plus key (split side value) (sides old)
        , flows    = Map.insertWith (+) (note, side, key) value (flows old)
        , members  = Set.insert (partKey proxy key) (members old)
        }

-- | Post one checked batch in fold order.
post :: (Ord n, Partition b)
     => n
     -> Posting Double b
     -> Book n b
     -> Book n b
post note = append . rows note . postingAlg

-- | IX-12 keeps empty groups in the tree for each key. Each leaf sums its own sequence.
totals :: forall k. Ord k => [[(k, Double)]] -> Map.Map k Double
totals groups = Map.fromSet sumKey keys
  where
    tables :: [Map.Map k [Double]]
    tables = map groupTable groups
    keys   = Set.unions (map Map.keysSet tables)

    groupTable :: [(k, Double)] -> Map.Map k [Double]
    groupTable = Map.fromListWith (flip (++)) . map (fmap pure)

    sumKey :: k -> Double
    sumKey key = treeSum [Map.findWithDefault [] key table | table <- tables]

-- | Commit the three tree sums once to the old indexes. Keep the original journal order.
postGroups :: forall n b. (Ord n, Partition b)
           => Int
           -> n
           -> [Posting Double b]
           -> Book n b
           -> Book n b
postGroups count note postings old = Book
    { history  = history old ++ concat batches
    , balances = Map.unionWith (+) (balances old) changes
    , sides    = Map.unionWith plus (sides old) bySide
    , flows    = Map.unionWith (+) (flows old) amounts
    , members  = Set.union (members old) added
    }
  where
    batches :: [[Row n b]]
    batches = map (rows note . postingAlg) postings
    size    = length batches
    width   = max 1 (min count size)
    groups  = map concat (roundRobin width batches)
    changes :: Map.Map (BasePart b) Double
    changes = totals [[(k, delta s v) | (_, s, k, v) <- group] | group <- groups]
    amounts :: Map.Map (n, PostSide, BasePart b) Double
    amounts = totals [[((n, s, k), v) | (n, s, k, v) <- group] | group <- groups]
    bySide :: Map.Map (BasePart b) (Double, Double)
    bySide  = Map.fromListWith plus [(k, split s v) | ((_, s, k), v) <- Map.toList amounts]
    added :: Set.Set (PartKey b)
    added = Set.map (partKey proxy) (Map.keysSet changes)
    proxy = Proxy @b

-- | Start a new flow interval without changing any other observation.
clear :: Book n b -> Book n b
clear book = book { flows = Map.empty }

-- * Carryover and settlement

-- | Rebuild each side from the final journal with one rounding.
rebuild :: forall n k. Ord k => [(n, PostSide, k, Double)] -> Map.Map k (Double, Double)
rebuild terms = Map.map rounded exact
  where
    exact :: Map.Map k (Rational, Rational)
    exact = Map.fromListWith plus [(k, split s (toRational v)) | (_, s, k, v) <- terms]

    rounded :: (Rational, Rational) -> (Double, Double)
    rounded (a, b) = (fromRational a, fromRational b)

-- | Replace selected terms by exact nets rounded once. Closing also omits closed bases.
carry :: forall n b. Partition b
      => Bool
      -> (n -> Bool)
      -> n
      -> Book n b
      -> Book n b
carry closing selected note book = book
    { history  = result
    , balances = live
    , sides    = rebuild result
    }
  where
    (expired, kept) = partition (\(n, _, _, _) -> selected n) (history book)
    live   = Map.filter (/= 0) (balances book)
    window = Set.fromList [k | (_, _, k, _) <- kept]
    exact :: Map.Map (BasePart b) Rational
    exact  = Map.fromListWith (+) [(k, delta s (toRational v)) | (_, s, k, v) <- expired]
    result :: [Row n b]
    result = kept ++
        [ (note, direction v, k, fromRational (abs v))
        | (k, v) <- Map.toAscList exact
        , v /= 0
        , not closing || Map.member k live || Set.member k window ]

    direction :: Rational -> PostSide
    direction v
        | v < 0     = HatSide
        | otherwise = NotSide

-- | Close only the supplied bases, reading all flows from the same pre-call snapshot.
settle :: forall n b. (Ord n, Partition b, ExBaseClass b)
       => (n -> Bool)
       -> Set.Set (BasePart b)
       -> n
       -> Book n b
       -> Book n b
settle selected keys note book = case Closing.settleEntries @b rule amounts of
    Left _      -> error "finite flows and a valid settlement target required"
    Right batch -> foldl' record book (Closing.settlementSteps batch)
  where
    rule    = Closing.retainedEarningsRule
    amounts :: Map.Map (BasePart b) Double
    amounts = Map.fromSet net keys
    notes   = Set.fromList [n | (n, _, _) <- Map.keys (flows book), selected n]

    net :: BasePart b -> Double
    net key = foldl' (+) 0 [amount n NotSide - amount n HatSide | n <- Set.toAscList notes]
      where
        amount :: n -> PostSide -> Double
        amount n side = Map.findWithDefault 0 (n, side, key) (flows book)

    record :: Book n b -> (BasePart b, A.Alg Double b) -> Book n b
    record old (_, algebra) = append (rows note algebra) old

-- * Readouts and wire format

-- | Reconstruct the public journal by appending individual terms in their original order.
journal :: forall n b. (J.Note n, Partition b) => Book n b -> J.Journal n Double b
journal book = mconcat [algebra J..| note | (note, algebra) <- Map.toAscList (algebras book)]

-- | Preserve the relative order of terms within each note, including repeated amounts.
algebras :: (Ord n, Partition b) => Book n b -> Map.Map n (A.Alg Double b)
algebras book = Map.fromListWith (flip (A..+))
        [(n, v A..@ merge (sideHat s) k) | (n, s, k, v) <- history book]

-- | Collect a flat table under its partition keys.
byPart :: forall b v. Partition b
       => Proxy b -> Map.Map (BasePart b) v -> Map.Map (PartKey b) (Map.Map (BasePart b) v)
byPart proxy table = Map.fromListWith Map.union
    [(partKey proxy key, Map.singleton key value) | (key, value) <- Map.toList table]

-- | Group every component ever used, including those left empty after carryover.
groupsOf :: forall n b. Partition b => Book n b -> Map.Map (Group b) (Map.Map (PartKey b) ())
groupsOf book = Map.fromListWith Map.union
    [(groupOf (Proxy @b) k, Map.singleton k ()) | k <- Set.toList (members book)]

-- | Group flows by note, component and side for ascending wire order.
flowMaps :: forall n b. (Ord n, Partition b)
         => Book n b
         -> Map.Map n (Map.Map (PartKey b) (Map.Map PostSide (Map.Map (BasePart b) Double)))
flowMaps book = Map.fromListWith mergeParts
    [ (n, Map.singleton component bySide)
    | ((n, s, k), v) <- Map.toList (flows book)
    , let component = partKey (Proxy @b) k
    , let bySide = Map.singleton s (Map.singleton k v) ]
  where
    mergeParts :: Map.Map (PartKey b) (Map.Map PostSide (Map.Map (BasePart b) Double))
               -> Map.Map (PartKey b) (Map.Map PostSide (Map.Map (BasePart b) Double))
               -> Map.Map (PartKey b) (Map.Map PostSide (Map.Map (BasePart b) Double))
    mergeParts = Map.unionWith (Map.unionWith Map.union)

-- | Binary writes each ordered map as its size followed by ascending pairs.
indexes :: forall n b. ( Ord n, Partition b, Binary n, Binary (BasePart b)
                       , Binary (PartKey b), Binary (Group b) )
        => Book n b -> ByteString
indexes book = encode (nets, totalsByPart, flowMaps book, groupsOf book)
  where
    nets         = byPart (Proxy @b) (balances book)
    emptyParts   = Map.fromSet (const Map.empty) (members book)
    grouped      = byPart (Proxy @b) (sides book)
    totalsByPart = Map.union grouped emptyParts
