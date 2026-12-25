{-# LANGUAGE CPP #-}
{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}
{-# LANGUAGE UndecidableSuperClasses #-}

-- | Index checked postings by component while retaining their journal as the
-- source of truth. This layer builds on "ExchangeAlgebra.Algebra.Posting",
-- "ExchangeAlgebra.Accounting.Closing" and "ExchangeAlgebra.Journal" for evaluators
-- that read one component at a time.
-- Define a 'Partition', start with 'emptyLedger', and append with 'post', or with 'postGroups' to
-- append many postings in parallel.
-- Read balances and flows through the indexes, or inspect 'journal' for its
-- current entries and notes, including explicit carryover and settlement.
--
-- == Numeric contract and laws
--
-- Indexes use 'Double' difference updates, a separate layer from
-- exact journal readouts. For each base, the E1 absolute error bound is
-- @n * u * sum (abs x)@, where @u = 2 ** (-53)@ and @n@ counts the nonzero
-- scalar entries for that base. The sums and exact readouts must remain finite.
-- 'post' adds the entries one at a time, in posting order and, within each
-- posting, 'foldEntries' order. 'postGroups' adds them in the order of IX-12.
-- E1 holds for both, because the error of @n - 1@ rounded additions is at most
-- @(n - 1) * u * sum (abs x)@ in any order (Lange and Rump, BIT Numerical
-- Mathematics 57, 2017, pp. 927-941, <https://doi.org/10.1007/s10543-017-0658-9>).
-- No cancellation or compression is implicit. List readouts sort their keys;
-- callers folding a 'component' or 'sidesIn' map must likewise sort its keys
-- when floating-point reproducibility matters.
--
-- These laws apply to every lawful 'Partition' and 'Note' instance. Let
-- @b(p, beta)@ be the Not-minus-Hat amount of base @beta@ in @p@.
--
-- * IX-1: @netAt (post note p l) beta == netAt l beta + Signed (b(p, beta))@
--   holds exactly for integer inputs with total absolute magnitude below @2^53@.
-- * IX-2: 'netAt' differs by at most E1 from
--   @ExchangeAlgebra.Algebra.balanceMapBy Just (Journal.toAlg original)@.
--   @original@ contains all postings before carryover.
-- * IX-3: components are disjoint, cover all indexed bases, and agree with
--   'netAt' exactly. The net index holds bases posted since the last carryover
--   and bases with nonzero balances at carryover. Carryover drops zero-balance
--   bases; 'netAt' returns zero for these absent bases.
-- * IX-4: 'flowIn' is the sum for its note and side since the last 'clearFlows',
--   in the order of the additions above. Clearing flows empties that index and
--   preserves all other indexes and the journal exactly.
-- * IX-5 and IX-9: 'carryBefore' preserves 'netAt' and flow bits, drops
--   zero-balance net bases, and rebuilds every component's side totals with one
--   rounding per base and side.
-- * IX-6: 'Binary' restores stored indexes without recalculating them.
-- * IX-8b: 'queryIn' agrees within E1 + E2 with the exact balance map of the same
--   component's journal projected by @projWithBase [merge HatNot (base q)]@.
--   E2 is the sum of carry-entry rounding errors for that base, zero before
--   the first carryover. Bases dropped by carryover are absent from 'queryIn',
--   and their exact journal balances have absolute magnitude at most E1 + E2.
-- * IX-10: 'componentsOf' lists exactly the components ever posted to in its
--   group, in ascending order. Cancellation and carryover never remove one.
-- * IX-11: 'settle' cancels selected source flows and transfers their signed
--   nets to retained earnings; its integer-input law is stated at 'settle'.
-- * IX-12: @postGroups k note ps l@ has the journal of
--   @foldl' (flip (post note)) l ps@, with the entries in the same order, and its
--   indexes hold the same components and bases. Each net, side total, and flow
--   that the postings add to becomes @e + t@. Here @e@ is the value in @l@, zero
--   if absent, and @t@ is the sum of the group sums @g0, ..., g(k-1)@ along a
--   fixed binary tree: each level adds neighbors in pairs, @(g0 + g1)@,
--   @(g2 + g3)@, and so on, and an unpaired last value moves up unchanged. Group
--   @j@ holds the postings at positions @j@, @j + k@, @j + 2k@, and so on in
--   @ps@, counted from zero; a @k@ below one counts as one. A group sum starts
--   from zero and follows the order of 'post'. A group without an entry for the
--   base keeps its place in the tree and adds nothing. The amounts equal those of
--   'post' when every partial sum is exact, for example under the condition of
--   IX-1. Otherwise they depend on @k@ and on the positions of the postings, which
--   the journal does not record. When equal bases differ in a field that @(==)@
--   ignores, the indexes can keep a different one than 'post' keeps.
--
-- 'journal' preserves posted entries until explicit carryover replaces them;
-- compare each note's algebra with @toASCList@, rather than structural equality.
module ExchangeAlgebra.Simulation.Ledger.Indexed ( -- * Partition and ledger
                             Signed(..)
                             , Partition(..)
                             , Ledger
                             , emptyLedger
                             , forceIndexes
                             -- * Indexed readouts
                             , netAt
                             , component
                             , componentsOf
                             , queryIn
                             , sidesIn
                             , flowIn
                             -- * Journal and updates
                             , journal
                             , clearFlows
                             , post
                             , postGroups
                             , carryBefore
                             , carryBeforeClosing
                             , settle
                             , LedgerError(..)
                             ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Control.DeepSeq (NFData(..))
import Control.Monad (replicateM)
import Control.Parallel.Strategies (rpar, rseq, runEval)
import Data.Array (Array, listArray, (!))
import Data.Binary (Binary(..), Get, Put)
import Data.Coerce (coerce)
import Data.Hashable (Hashable)
import Data.HashMap.Strict (HashMap)
import qualified Data.HashMap.Strict as HashMap
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import Data.Maybe (fromMaybe)
import Data.Proxy (Proxy(..))
import GHC.Exts (inline)
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra (Alg, foldEntries)
import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (Element, Hat(..), HatBaseClass(..))
import ExchangeAlgebra.Algebra.Element (haveWildcard, matchesQuery)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Journal (Journal, Note)
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Journal.Transfer.Rule as Carry
import ExchangeAlgebra.Accounting.Closing (SettleError, SettleRule, SignedNet)
import qualified ExchangeAlgebra.Accounting.Closing as Settle
import ExchangeAlgebra.Algebra.Posting (PostSide(..), Posting)
import qualified ExchangeAlgebra.Algebra.Posting as Posting

-- | A signed Not-minus-Hat balance in the net index.
newtype Signed = Signed { getSigned :: Double }
    deriving stock (Eq, Ord, Show, Generic)
    deriving newtype (Num, Fractional, Real, Binary, Hashable, NFData)

------------------------------------------------------------------
-- * Partition and ledger
------------------------------------------------------------------

-- | Carry and settlement failures retain their exact core causes.
-- The evaluator avoids both failures under its settlement conditions if the run has at most
-- @2^50@ external scalar entries, including opening entries,
-- @2^52@ entries per base including internal entries, and @2^31@ periods.
data LedgerError b
    = CarryFailed Carry.CarryError
    | SettleFailed (SettleError b)

deriving instance (Eq (BasePart b), Eq (TitleOf b)) => Eq (LedgerError b)

-- Written by hand so that showing requires only Show (BasePart b): a derived instance would also
-- need Show (TitleOf b), which does not reduce for bases without an ExBaseClass instance. The
-- settlement target of InvalidSettleTarget is therefore shown as _; only its violation is shown.
instance Show (BasePart b) => Show (LedgerError b) where
    showsPrec d (CarryFailed problem) =
        showParen (d >= 11) (showString "CarryFailed " . showsPrec 11 problem)
    showsPrec d (SettleFailed (Settle.NonFiniteNet item)) =
        showParen (d >= 11) $ showString "SettleFailed (NonFiniteNet "
                            . showsPrec 11 item
                            . showString ")"
    showsPrec d (SettleFailed (Settle.InvalidSettleTarget _ violation)) =
        showParen (d >= 11) $ showString "SettleFailed (InvalidSettleTarget _ "
                            . showsPrec 11 violation
                            . showString ")"

-- | Choose a component from base coordinates and a group from a component.
-- The type fixes both mappings; no mapping function is stored in a ledger.
--
-- Invariant: each base has one stable component and each component has one
-- stable group. Equal inputs must produce equal keys, with lawful 'Eq', 'Ord',
-- and 'Hashable' instances. These requirements give the disjoint partition and
-- group membership laws IX-3 and IX-10. Complexity claims assume constant-cost
-- mappings, hashing, comparisons, and a fixed number of base axes.
class ( HatBaseClass b
      , Hashable (BasePart b), Ord (BasePart b)
      , Hashable (PartKey b), Ord (PartKey b)
      , Hashable (Group b), Ord (Group b)
      ) => Partition b where
    -- | Key identifying one component.
    type PartKey b
    -- | Select the unique component for these coordinates.
    partKey :: Proxy b -> BasePart b -> PartKey b
    -- | Key identifying a group of components.
    type Group b
    -- | Select the unique group for this component.
    groupOf :: Proxy b -> PartKey b -> Group b

-- | Pending postings in reverse posting order. Strict fields keep appending
-- from retaining a chain of unevaluated ledger updates.
data PendingPostings n b
    = NoPendingPostings                              -- ^ No unmerged entries.
    | PendingPosting !n !(Alg Double b) !(PendingPostings n b)
      -- ^ One nonzero posting and the previously recorded postings.

-- | A merged journal, pending postings, and component, side, flow, and
-- membership indexes. The journal and pending postings together are the
-- source of truth; 'journal' materializes their combined entries.
--
-- Invariant: 'post' and 'settle' add entries and update all indexes together.
-- 'carryBefore' replaces expired entries and rebuilds every side total.
-- 'clearFlows' resets only the flow index. Zero-valued input entries are absent;
-- net-index bases remain until the next carryover drops zero balances.
-- Group-index component memberships remain after cancellation and carryover (IX-10).
-- Rebuilt side maps contain only bases with current journal entries.
-- After carryover, 'sidesIn' may contain bases absent from 'component' because of
-- retained entries in windows of two or more periods or carry-entry rounding residuals.
data Ledger n b = Ledger
    { ledgerJournal :: !(Journal n Double b)
    , ledgerPending :: !(PendingPostings n b)
    , netIndex      :: !(HashMap (PartKey b) (HashMap (BasePart b) Double))
    , sideIndex     :: !(HashMap (PartKey b) (HashMap (BasePart b) (Double, Double)))
    , flowIndex     :: !(HashMap n
                            (HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double))))
    , groupIndex    :: !(HashMap (Group b) (HashMap (PartKey b) ()))
    }

-- | Force every index, including keys and both side totals, the pending spine
-- and notes, and all stored journals and algebras through their existing
-- 'NFData' instances. Derived caches and reserved algebra fields are not
-- forced. Complexity: linear in the stored structures.
instance ( NFData n
         , NFData (BasePart b)
         , NFData (PartKey b)
         , NFData (Group b)
         ) => NFData (Ledger n b) where
    rnf (Ledger recorded pending nets sides flows groups) =
        rnf recorded `seq` forcePending pending `seq`
        rnf nets `seq` rnf sides `seq` rnf flows `seq` rnf groups
      where
        forcePending NoPendingPostings = ()
        forcePending (PendingPosting note algebra previous) =
            rnf note `seq` rnf algebra `seq` forcePending previous

-- | Force the net, side, flow, and group indexes, keys and values included, and nothing else.
-- The recorded journal and the pending postings are left unevaluated, so the cost is linear in
-- the index sizes and does not grow with retained history. Every readout returns the same value
-- before and after forcing. The evaluator applies it before callbacks read the ledger through
-- its index readouts. Complexity: linear in the four indexes.
forceIndexes :: ( NFData n
                , NFData (BasePart b)
                , NFData (PartKey b)
                , NFData (Group b)
                ) => Ledger n b -> ()
forceIndexes (Ledger _ _ nets sides flows groups) =
    rnf nets `seq` rnf sides `seq` rnf flows `seq` rnf groups

-- | Write a map as a length-prefixed list in ascending key order.
-- Nested maps use this same encoding at every level.
putMapWith :: (Ord key, Binary key)
           => (value -> Put) -> HashMap key value -> Put
putMapWith putValue values = do
    put (HashMap.size values :: Int)
    mapM_ (\(key, value) -> put key >> putValue value) (sortOn fst (HashMap.toList values))

-- | Read a map without recalculating values; reject negative lengths and
-- keys that are duplicated or out of ascending order.
getMapWith :: (Ord key, Hashable key, Binary key)
           => Get value -> Get (HashMap key value)
getMapWith getValue = do
    count <- get
    readPairs count
  where
    readPairs count
        | count < (0 :: Int) = fail "Ledger Binary: negative map length"
        | otherwise = do
            pairs <- replicateM count ((,) <$> get <*> getValue)
            validate pairs
    validate pairs
        | and (zipWith (<) keys (drop 1 keys)) = pure (HashMap.fromList pairs)
        | otherwise = fail "Ledger Binary: map keys are not strictly ascending"
      where
        keys = map fst pairs

-- | Merge pending postings and store the existing journal encoding, then net, side, flow, and group
-- indexes. Every index map is a length-prefixed ascending list, recursively.
-- Decoding restores the stored floating-point values without recalculating
-- indexes (IX-6); the journal decoder rebuilds only its own note-axis cache.
-- Index maps are written in ascending key order. The journal uses its existing
-- 'Journal' and 'Alg' encoding, whose bytes are deterministic within one build;
-- byte equality across hashable versions is not guaranteed.
instance ( Note n, Partition b
         , Binary n, Binary b, Binary (BasePart b)
         , Binary (PartKey b), Binary (Group b)
         ) => Binary (Ledger n b) where
    put ledger@(Ledger _ _ nets sides flows groups) = do
        put (journal ledger)
        putMapWith (putMapWith put) nets
        putMapWith (putMapWith put) sides
        putMapWith (putMapWith (putMapWith (putMapWith put))) flows
        putMapWith (putMapWith put) groups
    get = Ledger <$> get
                 <*> pure NoPendingPostings
                 <*> getMapWith (getMapWith get)
                 <*> getMapWith (getMapWith get)
                 <*> getMapWith (getMapWith (getMapWith (getMapWith get)))
                 <*> getMapWith (getMapWith get)

-- | Construct an empty journal with empty indexes. Every 'netAt' readout is
-- zero and every collection readout is empty (IX-3, IX-4, IX-10). Complexity: O(1).
emptyLedger :: (Note n, Partition b) => Ledger n b
emptyLedger = Ledger mempty
                     NoPendingPostings
                     HashMap.empty
                     HashMap.empty
                     HashMap.empty
                     HashMap.empty

------------------------------------------------------------------
-- * Indexed readouts
------------------------------------------------------------------

-- | Read Not minus Hat for one base, returning zero if it is absent from the net index.
-- Laws: IX-1, IX-2, IX-3, IX-5. Complexity: expected O(1), using the
-- base's component and base key.
netAt :: forall n b. (Note n, Partition b) => Ledger n b -> BasePart b -> Signed
netAt ledger coordinates = Signed $
    HashMap.lookupDefault 0 coordinates
        (HashMap.lookupDefault HashMap.empty key (netIndex ledger))
  where
    key = partKey (Proxy :: Proxy b) coordinates

-- | Read all indexed balances of a component, including bases whose balances
-- reached zero after the last carryover. Carryover drops those zero-balance bases.
-- An absent component returns an empty map. Map order is unspecified.
-- The expected O(1) lookup returns the existing map with balances typed as v'Signed'.
-- Law: IX-3.
component :: (Note n, Partition b) => Ledger n b -> PartKey b -> HashMap (BasePart b) Signed
component ledger key = coerce $
    HashMap.lookupDefault HashMap.empty key (netIndex ledger)

-- | List the components ever posted to in a group, in ascending key order.
-- Zero-only postings introduce no components. An absent group returns @[]@.
-- Law: IX-10. Complexity: expected O(1) lookup plus O(c log c) for c component keys.
componentsOf :: (Note n, Partition b) => Ledger n b -> Group b -> [PartKey b]
componentsOf ledger group = sort $ HashMap.keys $
    HashMap.lookupDefault HashMap.empty group (groupIndex ledger)

-- | Select matching bases in ascending order. Only query wildcards act as patterns.
-- A query without wildcards returns the query base on a match. It equals
-- the stored base under @(==)@, but fields ignored by @(==)@ come from
-- the query. A wildcard query returns the matching stored bases.
-- An exact lookup takes expected O(1) time independent of the number m
-- of bases in the component. Wildcard queries take O(m + r log r) for r matches.
selectAscending :: Element a => a -> HashMap a value -> [(a, value)]
selectAscending query totals
    -- An empty component needs no evaluation of the query base.
    | HashMap.null totals = []
    | haveWildcard query  = sortOn fst (filter (matchesQuery query . fst) (HashMap.toList totals))
    | otherwise = case HashMap.lookup query totals of
        Just value -> [(query, value)]
        Nothing    -> []

-- | Resolve a query within one component's net index, in ascending base order.
-- Only wildcards in @base q@ match arbitrary coordinates; stored wildcards are
-- literal values. The hat of @q@ is ignored because net amounts combine sides.
-- Missing components and queries with no matches return @[]@. Matched bases
-- whose balances reached zero after the last carryover remain in the result;
-- bases dropped by carryover are absent.
--
-- A query without wildcards returns the query base on a match. It equals
-- the stored base under @(==)@, but fields ignored by @(==)@ come from
-- the query. A wildcard query returns the matching stored bases.
-- An exact lookup takes expected O(1) time independent of the number m
-- of bases in the component. Wildcard queries take O(m + r log r) for r matches.
-- Law: IX-8b.
queryIn :: (Note n, Partition b) => Ledger n b -> PartKey b -> b -> [(BasePart b, Signed)]
queryIn ledger key query =
    [(coordinates, Signed value) | (coordinates, value) <- selectAscending (base query) totals]
  where
    totals = HashMap.lookupDefault HashMap.empty key (netIndex ledger)

-- | Read the (Not, Hat) totals of current journal entries in one
-- component. An absent component returns an empty map. Complexity: expected
-- O(1) lookup; consuming the result takes O(m) for m bases. Map order is unspecified.
-- Between carryovers, 'post' and 'postGroups' add to the totals in 'Double'.
-- 'carryBefore' rebuilds every component from exact side sums, rounded once per
-- side and base (IX-9).
sidesIn :: (Note n, Partition b)
        => Ledger n b -> PartKey b -> HashMap (BasePart b) (Double, Double)
sidesIn ledger key = HashMap.lookupDefault HashMap.empty key (sideIndex ledger)

-- | Read a note's flow on one side since the last 'clearFlows', restricted to
-- one component and sorted by base. Matching is one-way as in 'queryIn'; the
-- query's hat is ignored and the 'PostSide' argument selects the side.
-- An absent note, component, side, or match returns @[]@.
--
-- A query without wildcards returns the query base on a match. It equals
-- the stored base under @(==)@, but fields ignored by @(==)@ come from
-- the query. A wildcard query returns the matching stored bases.
-- An exact lookup takes expected O(1) time independent of the number m
-- of bases in the component. Wildcard queries take O(m + r log r) for r matches.
-- Law: IX-4.
flowIn :: (Note n, Partition b)
       => Ledger n b
       -> n
       -> PartKey b
       -> PostSide
       -> b
       -> [(BasePart b, Double)]
flowIn ledger note key side query = selectAscending (base query) totals
  where
    byComponent = HashMap.lookupDefault HashMap.empty note (flowIndex ledger)
    bySide      = HashMap.lookupDefault HashMap.empty key byComponent
    totals      = HashMap.lookupDefault HashMap.empty side bySide

------------------------------------------------------------------
-- * Journal and updates
------------------------------------------------------------------

-- | Group pending algebras in posting order without repeatedly merging them.
-- Complexity: expected O(k) for k pending postings.
pendingByNote :: Note n => PendingPostings n b -> HashMap n [Alg Double b]
pendingByNote = collect HashMap.empty
  where
    collect !grouped NoPendingPostings = grouped
    collect !grouped (PendingPosting note algebra previous) =
        collect (HashMap.alter (Just . (algebra :) . fromMaybe []) note grouped) previous

-- | Read current entries and notes, including carryover and settlement.
-- The merged journal and pending postings together are the source of truth.
-- Pending postings are grouped by note and merged, without cancellation
-- or compression. For each note, base, and side, the stored terms come first,
-- followed by pending terms in the order they were added.
--
-- Laws: IX-2, IX-5, IX-6, IX-11. Complexity: O(1) with no pending postings;
-- otherwise the cost of grouping and merging the pending entries with the stored journal.
-- This pure accessor does not update the ledger, so each call can pay that merge cost again.
journal :: (Note n, Partition b) => Ledger n b -> Journal n Double b
journal ledger = case ledgerPending ledger of
    NoPendingPostings -> ledgerJournal ledger
    -- Merge whole postings to avoid rebuilding their maps one term at a time.
    pending -> Journal.fromMap $ HashMap.unionWith (<>)
        (Journal.toMap (ledgerJournal ledger))
        (HashMap.map Algebra.unionsMerge (pendingByNote pending))

-- | Empty the flow index, leaving the journal and all other indexes unchanged.
-- Subsequent 'post' calls accumulate new flows from zero (IX-4). Complexity: O(1).
clearFlows :: (Note n, Partition b) => Ledger n b -> Ledger n b
clearFlows ledger = ledger { flowIndex = HashMap.empty }

-- | Update one nested strict map, starting from an empty map when absent.
-- Complexity: expected O(1) plus the supplied update.
updateNested :: (Eq key, Hashable key)
             => key
             -> (HashMap inner value -> HashMap inner value)
             -> HashMap key (HashMap inner value)
             -> HashMap key (HashMap inner value)
updateNested key update = HashMap.alter (Just . update . fromMaybe HashMap.empty) key

-- | Add one positive magnitude to a (Not, Hat) pair, forcing both fields.
-- Complexity: O(1).
addSide :: PostSide -> Double -> (Double, Double) -> (Double, Double)
addSide NotSide value (!nots, !hats) = let !total = nots + value in (total, hats)
addSide HatSide value (!nots, !hats) = let !total = hats + value in (nots, total)

-- | Append a checked posting under its note and update all four indexes.
-- The posting is retained until 'journal', 'carryBefore', or serialization
-- merges it with the recorded journal.
-- Each nonzero scalar updates the indexes sequentially in 'foldEntries' order;
-- no implicit @bar@ or @compress@ is applied.
--
-- Laws: IX-1, IX-2, IX-3, IX-4, IX-10. Complexity: index updates take expected O(s),
-- where s is the posting's scalar entry count. Retaining the posting takes O(1),
-- independently of the stored journal's size. Reading 'journal' separately pays the
-- merge cost.
post :: forall n b. (Note n, Partition b) => n -> Posting Double b -> Ledger n b -> Ledger n b
post note posting = postAlgebra note (Posting.postingAlg posting)

-- | Append internally constructed finite, non-negative concrete-side entries
-- through the same journal and index update path as checked external postings.
-- Invariant: entries have only v'Hat' or 'Not', never 'HatNot'.
postAlgebra :: forall n b. (Note n, Partition b)
            => n -> Alg Double b -> Ledger n b -> Ledger n b
postAlgebra note algebra ledger
    | Algebra.isZero algebra = ledger
    | otherwise = indexed
        { ledgerPending = PendingPosting note algebra (ledgerPending ledger)
        , flowIndex     = postedFlows
        }
  where
    proxy = Proxy :: Proxy b

    -- Prepending reverses each component's subsequence; reverse it before adding.
    -- Keep scalars, not partial sums, so each existing balance sees the same additions.
    grouped :: HashMap (PartKey b) [(Double, b)]
    grouped = foldEntries collect HashMap.empty algebra

    collect :: HashMap (PartKey b) [(Double, b)]
            -> Double
            -> b
            -> HashMap (PartKey b) [(Double, b)]
    collect entries value postingBase =
        HashMap.alter (Just . ((value, postingBase) :) . fromMaybe []) key entries
      where
        coordinates = base postingBase
        key         = partKey proxy coordinates

    -- The note map is read and written once; component maps once per touched component.
    (indexed, flows) = HashMap.foldlWithKey' indexComponent
        (ledger, HashMap.lookupDefault HashMap.empty note (flowIndex ledger)) grouped

    -- A fold with no nonzero scalars must not introduce an empty note map.
    postedFlows :: HashMap n
                      (HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double)))
    postedFlows
        | HashMap.null grouped = flowIndex ledger
        | otherwise = HashMap.insert note flows (flowIndex ledger)

    indexComponent :: ( Ledger n b
                      , HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double)) )
                   -> PartKey b
                   -> [(Double, b)]
                   -> ( Ledger n b
                      , HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double)) )
    indexComponent (!current, !byComponent) key entries =
        ( current { netIndex   = HashMap.insert key nets (netIndex current)
                  , sideIndex  = HashMap.insert key sides (sideIndex current)
                  , groupIndex = updateNested (groupOf proxy key)
                      (HashMap.insert key ()) (groupIndex current)
                  }
        , HashMap.insert key bySide byComponent
        )
      where
        (!nets, !sides, !bySide) = foldl' indexEntry
            ( HashMap.lookupDefault HashMap.empty key (netIndex current)
            , HashMap.lookupDefault HashMap.empty key (sideIndex current)
            , HashMap.lookupDefault HashMap.empty key byComponent
            ) (reverse entries)

    -- Only inner maps change during this fold. Force all three maps at every step.
    indexEntry :: ( HashMap (BasePart b) Double
                  , HashMap (BasePart b) (Double, Double)
                  , HashMap PostSide (HashMap (BasePart b) Double) )
               -> (Double, b)
               -> ( HashMap (BasePart b) Double
                  , HashMap (BasePart b) (Double, Double)
                  , HashMap PostSide (HashMap (BasePart b) Double) )
    indexEntry (!nets, !sides, !bySide) (value, postingBase) = case hat postingBase of
        Not    -> add NotSide value
        Hat    -> add HatSide (negate value)
        HatNot -> error "Ledger.indexEntry: Posting concrete-side invariant violated"
      where
        coordinates = base postingBase

        add :: PostSide
            -> Double
            -> ( HashMap (BasePart b) Double
               , HashMap (BasePart b) (Double, Double)
               , HashMap PostSide (HashMap (BasePart b) Double) )
        add side delta = (updatedNets, updatedSides, updatedFlows)
          where
            -- Inlining lets GHC hash the base once for all three updates.
            -- The results are the same if GHC computes each hash separately.
            !updatedNets = inline HashMap.insertWith (flip (+))
                                              coordinates
                                              delta
                                              nets

            !updatedSides = inline HashMap.alter
                (Just . addSide side value . fromMaybe (0, 0)) coordinates sides

            !updatedFlows = inline HashMap.alter
                (Just . inline HashMap.insertWith (flip (+)) coordinates value
                      . fromMaybe HashMap.empty)
                side bySide

-- | What some entries add to one base: the net and the total of each side.
data Added = Added
    { addedNet  :: !Double -- ^ Not minus Hat.
    , addedNots :: !Double -- ^ Total of the 'NotSide' entries.
    , addedHats :: !Double -- ^ Total of the 'HatSide' entries.
    }

-- | What some entries add to each base, by component.
type Additions b = HashMap (PartKey b) (HashMap (BasePart b) Added)

-- | Add field by field, the earlier entries on the left.
plusAdded :: Added -> Added -> Added
plusAdded (Added net nots hats) (Added laterNet laterNots laterHats) =
    Added (net + laterNet) (nots + laterNots) (hats + laterHats)

-- | Combine two maps of components base by base. A component or base on one side keeps its value.
unionBases :: (Hashable key, Hashable coordinates)
           => (value -> value -> value)
           -> HashMap key (HashMap coordinates value)
           -> HashMap key (HashMap coordinates value)
           -> HashMap key (HashMap coordinates value)
unionBases = HashMap.unionWith . HashMap.unionWith

-- | Sum the entries of a group of postings from zero, in posting order and, within each posting,
-- 'foldEntries' order. For each base, the additions equal those of 'post' on an empty ledger.
-- Complexity: expected O(p + s) for s entries in p algebras.
-- Invariant: entries have only v'Hat' or 'Not', never 'HatNot'.
sumEntries :: forall b. Partition b => [Alg Double b] -> Additions b
sumEntries algebras = HashMap.map (HashMap.fromListWith (flip plusAdded))
                                  (HashMap.fromListWith (++) lastToFirst)
  where
    -- The list runs from the last entry to the first, so prepending restores posting order.
    lastToFirst :: [(PartKey b, [(BasePart b, Added)])]
    lastToFirst = foldl' (foldEntries collect) [] algebras

    collect :: [(PartKey b, [(BasePart b, Added)])]
            -> Double
            -> b
            -> [(PartKey b, [(BasePart b, Added)])]
    collect later !value postingBase = (key, [(coordinates, added)]) : later
      where
        coordinates :: BasePart b
        !coordinates = base postingBase

        key :: PartKey b
        !key = partKey (Proxy :: Proxy b) coordinates

        added :: Added
        !added = case hat postingBase of
            Not    -> Added value value 0
            Hat    -> Added (negate value) 0 value
            HatNot -> error "Ledger.sumEntries: Posting concrete-side invariant violated"

-- | Apply a function to every value of a list and combine the results along a fixed tree. Each step
-- splits the list after the largest power of two below its length. The tree therefore adds
-- neighbors in pairs, level by level, and moves an unpaired last result up unchanged. A step
-- evaluates its two parts, which can run in parallel, and then combines their results, so the
-- results of all values need not be in memory at the same time.
combineTree :: forall value result. (result -> result -> result)
            -> result
            -> (value -> result)
            -> [value]
            -> result
combineTree combine none apply values = tree (length values) values
  where
    -- Invariant: the number is the length of the list.
    tree :: Int -> [value] -> result
    tree _ []      = none
    tree _ [value] = apply value
    tree size rest = runEval $ do
        left  <- rpar (tree width front)
        right <- rseq (tree (size - width) back)
        _     <- rseq left
        pure (combine left right)
      where
        -- The largest power of two below the size.
        width :: Int
        width = until ((>= size) . (* 2)) (* 2) 1

        (front, back) = splitAt width rest

-- | Assign the values of a list round-robin to this many groups: the first value to the first
-- group, the second to the second, and, after the last group, the next value to the first again. A
-- number below one counts as one. A number above the length of the list is lowered to it, because
-- the groups beyond it would be empty and add nothing in 'combineTree'.
-- Invariant: positions run from zero to the length minus one, the bounds of the table.
roundRobin :: forall value. Int -> [value] -> [[value]]
roundRobin count values = table `seq`
    [ [table ! position | position <- [first, first + groups .. size - 1]]
    | first <- [0 .. groups - 1] ]
  where
    size :: Int
    size = length values

    groups :: Int
    groups = max 1 (min count size)

    -- Forced before the groups, so that sparks do not compete to build it.
    table :: Array Int value
    table = listArray (0, size - 1) values

-- | Append postings under one note, computing the index updates in parallel. The postings are
-- assigned round-robin to the given number of groups; an empty posting takes its turn like any
-- other. Each group is summed from zero, the group sums are added along a fixed tree, and the total
-- is added once to the stored indexes. With two or more groups, neighboring postings go to
-- different groups, which can spread the work more evenly when a few neighbors hold most of the
-- entries. The entries of one posting are never divided. The result depends on the number of
-- groups, but not on the number of cores; a number below one counts as one. The journal receives
-- the entries in the order of formal Definition 3.3; only the order in which the indexes add them
-- differs from 'post'.
--
-- Laws: IX-2, IX-3, IX-4, IX-10, IX-12. Complexity: for s entries in p postings and g groups, with
-- g at most p, expected O(p + s) work to sum the groups and update the stored indexes, plus
-- O(g + t) for each of the O(log g) levels of the tree. Here t is the number of components and
-- bases that a group touches, added over the groups. Separate subtrees can run in parallel, and so
-- can the updates of the stored indexes.
postGroups :: forall n b. (Note n, Partition b)
           => Int
           -> n
           -> [Posting Double b]
           -> Ledger n b
           -> Ledger n b
postGroups count note postings ledger
    | all Algebra.isZero algebras = ledger
    | otherwise = runEval $ do
        total   <- rseq $ combineTree (unionBases plusAdded)
                                      HashMap.empty
                                      sumEntries
                                      (roundRobin count algebras)
        nets    <- rpar $ unionBases (+) (netIndex ledger) (HashMap.map netsOf total)
        sides   <- rpar $ unionBases plusSides (sideIndex ledger) (HashMap.map sidesOf total)
        flows   <- rpar $ HashMap.insertWith (flip plusFlows)
                                             note
                                             (HashMap.map flowsOf total)
                                             (flowIndex ledger)
        members <- rseq $ foldl' addMember (groupIndex ledger) (HashMap.keys total)
        pure Ledger
            { ledgerJournal = ledgerJournal ledger
            , ledgerPending = foldl' retain (ledgerPending ledger) algebras
            , netIndex      = nets
            , sideIndex     = sides
            , flowIndex     = flows
            , groupIndex    = members
            }
  where
    algebras :: [Alg Double b]
    algebras = map Posting.postingAlg postings

    retain :: PendingPostings n b -> Alg Double b -> PendingPostings n b
    retain previous algebra
        | Algebra.isZero algebra = previous
        | otherwise              = PendingPosting note algebra previous

    netsOf :: HashMap (BasePart b) Added -> HashMap (BasePart b) Double
    netsOf = HashMap.map addedNet

    sidesOf :: HashMap (BasePart b) Added -> HashMap (BasePart b) (Double, Double)
    sidesOf = HashMap.map (\(Added _ nots hats) -> (nots, hats))

    plusSides :: (Double, Double) -> (Double, Double) -> (Double, Double)
    plusSides (!nots, !hats) (!laterNots, !laterHats) =
        let !allNots = nots + laterNots
            !allHats = hats + laterHats
        in (allNots, allHats)

    -- Summed from zero, the flow of a side equals its total. Entries are positive, so a base has
    -- a flow on exactly the sides whose total is positive.
    flowsOf :: HashMap (BasePart b) Added -> HashMap PostSide (HashMap (BasePart b) Double)
    flowsOf added = HashMap.filter (not . HashMap.null) $ HashMap.fromList
        [ (NotSide, HashMap.mapMaybe (positive . addedNots) added)
        , (HatSide, HashMap.mapMaybe (positive . addedHats) added) ]

    positive :: Double -> Maybe Double
    positive total
        | total > 0 = Just total
        | otherwise = Nothing

    plusFlows :: HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double))
              -> HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double))
              -> HashMap (PartKey b) (HashMap PostSide (HashMap (BasePart b) Double))
    plusFlows = HashMap.unionWith (unionBases (+))

    addMember :: HashMap (Group b) (HashMap (PartKey b) ())
              -> PartKey b
              -> HashMap (Group b) (HashMap (PartKey b) ())
    addMember members key
        | maybe False (HashMap.member key) (HashMap.lookup group members) = members
        | otherwise = updateNested group (HashMap.insert key ()) members
      where
        group :: Group b
        group = groupOf (Proxy :: Proxy b) key

-- | Preserve concrete-side invariant failures while retaining ExchangeAlgebra carry diagnostics.
-- Invariant: checked postings never contain a wildcard side.
carryFailure :: Carry.CarryError -> Carry.CarryError
carryFailure Carry.WildcardSide = error "Ledger.carryBefore: concrete-side invariant violated"
carryFailure failure = failure

-- | Recompute side totals for every component from all current entries,
-- with one rounding per base and side. Empty components retain empty maps.
rebuildSides :: forall n b. (Note n, Partition b)
             => Journal n Double b
             -> HashMap (PartKey b) (HashMap (BasePart b) (Double, Double))
             -> Either Carry.CarryError
                  (HashMap (PartKey b) (HashMap (BasePart b) (Double, Double)))
rebuildSides recorded previous = do
    totals <- either (Left . carryFailure) Right (Carry.sideTotalsBy id recorded)
    pure (regroup totals)
  where
    proxy = Proxy :: Proxy b

    -- Keep components even when carry removes all their journal entries.
    regroup :: Map.Map (BasePart b) Carry.SideTotals
            -> HashMap (PartKey b) (HashMap (BasePart b) (Double, Double))
    regroup = Map.foldlWithKey' insertBase (HashMap.map (const HashMap.empty) previous)

    insertBase :: HashMap (PartKey b) (HashMap (BasePart b) (Double, Double))
               -> BasePart b
               -> Carry.SideTotals
               -> HashMap (PartKey b) (HashMap (BasePart b) (Double, Double))
    insertBase totals coordinates (Carry.SideTotals notTotal hatTotal) =
        updateNested (partKey proxy coordinates)
            (HashMap.insert coordinates (notTotal, hatTotal)) totals

-- | Replace expired entries, selected by the predicate, with one entry per
-- base under the supplied note. Each Not-minus-Hat sum is exact and rounded
-- once; an exactly zero sum produces no entry. Entries inside the window stay
-- unchanged. This is explicit carryover, with no implicit @bar@ or @compress@.
--
-- Net readouts, flows, and group membership retain their bits (IX-5, IX-10).
-- Zero-balance bases are removed from the net index, along with empty net
-- components (IX-3); nonzero stored net values retain their bits.
-- Every component's side totals are rebuilt from retained and carried
-- entries using 'ExchangeAlgebra.Journal.Transfer.Rule.sideTotalsBy', rounding each exact side sum
-- once (IX-9).
-- An exact side sum above maximum finite Double succeeds when its rounded
-- value is finite; a rounded infinite result returns @CarryFailed ResultOutOfRange@.
-- Within side aggregation, failures have the priority of
-- 'ExchangeAlgebra.Journal.Transfer.Rule.sideTotalsBy';
-- a failure of the earlier net carry always takes precedence.
-- The exact journal balance
-- can change by one carry-entry rounding per base (E2); repeated carryovers
-- accumulate those errors. Compare the net index with the original postings
-- using E1, and with the current journal using E1 + E2 (IX-2 and IX-8b).
--
-- Invariant: external values satisfy the 'Posting' contract, with at most
-- @2^50@ external scalar entries in the run, @2^52@ entries per base including
-- internal entries, and @2^31@ periods. Settlement uses current-period flows
-- once per base per period. Net carry preserves its exact-sum failure contract;
-- side aggregation maps non-finite and negative input failures to 'CarryFailed'
-- while a wildcard side raises the concrete-side invariant error.
-- No evaluator count checks are run.
-- Complexity: net carry plus O(e log(k + 1)) side aggregation for e entries
-- and k bases, then expected O(k + c) regrouping for c previous side components,
-- plus O(z + d) filtering for z net bases and d net components.
-- ExchangeAlgebra accumulates each side exactly before rounding its total once.
carryBefore :: forall n b. (Note n, Partition b)
            => (n -> Bool) -> n -> Ledger n b -> Either (LedgerError b) (Ledger n b)
carryBefore expired carryNote ledger = do
    recorded <- either (Left . CarryFailed) Right $
        Carry.carryBefore expired carryNote (journal ledger)
    sides <- either (Left . CarryFailed) Right $
        rebuildSides recorded (sideIndex ledger)
    pure ledger
        { ledgerJournal = recorded
        , ledgerPending = NoPendingPostings
        , sideIndex = sides
        , netIndex = zeroDropped (netIndex ledger)
        }
  where
    -- Drop zero-balance net bases without recomputing any surviving balance.
    -- Posting normalizes signed zero; nearest rounding gives x + (-x) = +0.0, so no net is -0.0.
    zeroDropped :: HashMap (PartKey b) (HashMap (BasePart b) Double)
                -> HashMap (PartKey b) (HashMap (BasePart b) Double)
    zeroDropped = HashMap.filter (not . HashMap.null)
                . HashMap.map (HashMap.filter (/= 0))

-- | 'carryBefore' for a ledger whose readers read only the net index (the contract ledger;
-- formal Definition 3.2, closed bases): a base whose net index is zero and that keeps no entry
-- inside the window gets no carry entry, even when its exact journal sum is nonzero. Every other
-- base is carried as by 'carryBefore'. The side index is rebuilt from the final journal; the net
-- index and the flow bits are unchanged.
--
-- The dropped exact sum @z@ of a closed base is the closing error E3: the journal moves by
-- @|z|@, which is at most that base's E1 + E2 before the call. A base with a zero net index but
-- an entry inside the window keeps its carry entry, so carry entry plus window entries still
-- give the base's journal balance.
carryBeforeClosing :: forall n b. (Note n, Partition b)
                   => (n -> Bool) -> n -> Ledger n b -> Either (LedgerError b) (Ledger n b)
carryBeforeClosing expired carryNote ledger = do
    carried <- either (Left . CarryFailed) Right $
        Carry.carryBefore expired carryNote currentJournal

    let recorded = Journal.fromMap $ HashMap.mapWithKey retainNote (Journal.toMap carried)

    sides <- either (Left . CarryFailed) Right $
        rebuildSides recorded (sideIndex ledger)

    pure ledger
        { ledgerJournal = recorded
        , ledgerPending = NoPendingPostings
        , sideIndex = sides
        , netIndex = survivingNets
        }
  where
    -- Share the pre-carry merge with the retained-window membership scan.
    currentJournal :: Journal n Double b
    currentJournal = journal ledger

    survivingNets :: HashMap (PartKey b) (HashMap (BasePart b) Double)
    survivingNets = HashMap.filter (not . HashMap.null)
                  $ HashMap.map (HashMap.filter (/= 0)) (netIndex ledger)

    -- Window membership is taken before carry, even if carryNote lies in the window.
    windowBases :: HashSet (BasePart b)
    windowBases = HashMap.foldlWithKey' addNote HashSet.empty (Journal.toMap currentJournal)

    addNote :: HashSet (BasePart b) -> n -> Alg Double b -> HashSet (BasePart b)
    addNote entries note algebra
        | expired note = entries
        | otherwise = foldEntries (\seen _ term -> HashSet.insert (base term) seen) entries algebra

    -- Only the destination can contain new terms. Filter it after the merge,
    -- including any terms already present under the same note.
    retainNote :: n -> Alg Double b -> Alg Double b
    retainNote note algebra
        | note == carryNote = foldEntries retainEntry Algebra.Zero algebra
        | otherwise = shareWindow algebra

    -- A decoded one-term map has Binary tag 2. The old fold wrote tag 1.
    -- Inspect the map shape with unionsMerge and share all multi-term values.
    shareWindow :: Alg Double b -> Alg Double b
    shareWindow algebra@(_ Algebra.:@ _) = algebra
    shareWindow algebra = case Algebra.unionsMerge [algebra] of
        value Algebra.:@ term -> value Algebra..@ term
        _ -> algebra

    retainEntry :: Alg Double b -> Double -> b -> Alg Double b
    retainEntry retained value postingBase
        | HashSet.member coordinates windowBases
          || HashMap.member coordinates
               (fromMaybe HashMap.empty (HashMap.lookup key survivingNets)) =
            retained Algebra..+ (value Algebra..@ postingBase)
        | otherwise = retained
      where
        coordinates = base postingBase
        key = partKey (Proxy :: Proxy b) coordinates

-- | Close selected bases using the pre-call flow index and append both the
-- reversal and destination entries under the supplied note. Bases whose
-- account has no closing direction, destination bases, and zero nets are
-- skipped. Every generated magnitude is non-negative. No @bar@ or @compress@
-- is applied, and all journal and index updates use the 'post' update path.
--
-- Bases are processed in ascending order. For each base, selected notes are
-- read in ascending order, sequentially adding each note's Not-minus-Hat
-- flow. Generated entries never feed back into those pre-call inputs.
-- Generated entries also enter the flow index under the settlement note;
-- exclude that note when observing pre-settlement flows afterward.
-- For integer inputs with total selected absolute flow below @2^53@, each
-- selected source flow plus its reversal is exactly zero; target entries sum
-- to the source nets with the closing direction's sign (IX-11).
--
-- One call increases the journal's sum of absolute entry values by at most
-- @2 * (1 + u)^k@ times the sum of absolute current-period flows of the closed
-- bases, where @u = 2^-53@ and @k@ counts additions along a value's history.
-- The finite-input and evaluator count assumptions of 'carryBefore' apply.
-- This operation returns 'SettleFailed' if the core rejects a non-finite net.
-- Every requested base is passed to the core, including ineligible and destination
-- bases. Their non-finite nets therefore also return 'SettleFailed'.
-- Complexity: O(b log b + t log t + b*t) lookups for b bases and t notes,
-- plus the ordinary journal and index cost of generated postings.
settle :: forall n b. (Note n, Partition b, ExBaseClass b)
       => SettleRule
       -> (n -> Bool)
       -> HashSet (BasePart b)
       -> n
       -> Ledger n b
       -> Either (LedgerError b) (Ledger n b)
settle rule selected requested settlementNote ledger = do
    batch <- either (Left . SettleFailed) Right $
        Settle.settleEntries rule amounts
    pure $ foldl' record ledger (Settle.settlementSteps batch)
  where
    proxy = Proxy :: Proxy b
    -- Snapshot selected notes in ascending order before generated entries exist.
    notes = sortOn fst (filter (selected . fst) (HashMap.toList (flowIndex ledger)))
    -- Add each selected note's Not-minus-Hat flow in that order.
    net coordinates = foldl' (addNote coordinates) 0 notes
    addNote coordinates total (_, byComponent) = total + (side NotSide - side HatSide)
      where
        bySide = HashMap.lookupDefault HashMap.empty (partKey proxy coordinates) byComponent
        side postingSide = HashMap.lookupDefault 0 coordinates
            (HashMap.lookupDefault HashMap.empty postingSide bySide)
    amounts :: Map.Map (BasePart b) SignedNet
    -- Include every requested base so core validation can report excluded keys.
    amounts = Map.fromList
        [(coordinates, net coordinates) | coordinates <- HashSet.toList requested]
    -- Post each settlement pair separately to retain floating-point addition order.
    record current (_, algebra) = postAlgebra settlementNote algebra current
