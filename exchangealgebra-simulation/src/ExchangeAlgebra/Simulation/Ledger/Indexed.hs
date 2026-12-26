{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Index checked postings by component while retaining their journal as the
-- source of truth. This layer builds on "ExchangeAlgebra.Algebra.Posting",
-- "ExchangeAlgebra.Accounting.Closing" and "ExchangeAlgebra.Journal" for evaluators
-- that read one component at a time.
-- Define a 'Partition', start with 'emptyLedger', and append with 'post', or with 'postGroups' to
-- append many postings with a fixed addition tree.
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
-- posting, @foldEntries@ order. 'postGroups' adds them in the order of IX-12.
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
--   ignores, the ledger uses one representative across all notes and indexes.
--   The choice of representative is unspecified, also for equal notes and equal
--   component keys.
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

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Coerce (coerce)
import Data.Hashable (Hashable)
import Data.HashMap.Strict (HashMap)
import Data.HashSet (HashSet)
import qualified Data.HashSet as HashSet
import qualified Data.Map.Strict as Map
import Data.Proxy (Proxy(..))
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra.Base (HatBaseClass(..))
import ExchangeAlgebra.Algebra.Element (haveWildcard, matchesQuery)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Journal (Journal, Note)
import qualified ExchangeAlgebra.Journal.Transfer.Rule as Carry
import ExchangeAlgebra.Accounting.Closing (SettleError, SettleRule, SignedNet)
import qualified ExchangeAlgebra.Accounting.Closing as Settle
import ExchangeAlgebra.Algebra.Posting (PostSide(..), Posting)
import qualified ExchangeAlgebra.Algebra.Posting as Posting
import ExchangeAlgebra.Simulation.Ledger.Columns (Totals(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Columns as C
import ExchangeAlgebra.Simulation.Ledger.Dictionary (Partition(..))
import qualified ExchangeAlgebra.Simulation.Ledger.Entries as E
import ExchangeAlgebra.Simulation.Ledger.Stored (Ledger(..), forceIndexes)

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

-- | Construct an empty journal with empty indexes. Every 'netAt' readout is
-- zero and every collection readout is empty (IX-3, IX-4, IX-10). Complexity: O(1).
emptyLedger :: (Note n, Partition b) => Ledger n b
emptyLedger = Ledger C.emptyColumns

-- * Indexed readouts

-- | Read Not minus Hat for one base, returning zero if it is absent from the net index.
-- After pending updates, looking up the base number takes expected O(1) time.
-- Laws IX-1, IX-2, IX-3, and IX-5.
netAt :: forall n b. (Note n, Partition b) => Ledger n b -> BasePart b -> Signed
netAt (Ledger ledger) coordinates = Signed
                                  $ C.unmarked
                                  $ C.netOf ledger (C.idOf ledger coordinates)

-- | Read all indexed balances of a component, including bases whose balances
-- reached zero after the last carryover. Carryover drops those zero-balance bases.
-- An absent component returns an empty map. Map order is unspecified.
-- The first read builds a map in expected time linear in the component size. The
-- first read of any component after a rebuild also visits every component once.
-- Buffered postings update just the affected bases in the previous map.
-- Repeated reads of the same version take expected O(1) time.
-- Law: IX-3.
component :: (Note n, Partition b) => Ledger n b -> PartKey b -> HashMap (BasePart b) Signed
component (Ledger ledger) key = coerce (C.viewIn C.netView C.netMaps ledger key)

-- | List the components ever posted to in a group, in ascending key order.
-- Zero-only postings introduce no components. An absent group returns @[]@.
-- Law IX-10. Searching c components and returning r members takes O(log(c + 1) + r).
componentsOf :: (Note n, Partition b) => Ledger n b -> Group b -> [PartKey b]
componentsOf (Ledger ledger) = C.membersIn ledger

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
-- The lookup evaluates the query base even for a missing component.
-- After pending updates, exact lookups take expected O(1) time. A wildcard
-- scans the component in ascending order, in time linear in its size (IX-8b).
queryIn :: forall n b. (Note n, Partition b)
        => Ledger n b
        -> PartKey b
        -> b
        -> [(BasePart b, Signed)]
queryIn (Ledger ledger) key query
    | haveWildcard wanted =
        [ (coordinates, Signed net)
        | (coordinates, Totals net _ _) <- C.totalsIn (matchesQuery wanted) ledger key
        , C.present net ]
    | partKey (Proxy :: Proxy b) wanted == key, C.present value = [(wanted, Signed value)]
    | otherwise = []
  where
    wanted = base query
    value  = C.netOf ledger (C.idOf ledger wanted)

-- | Read the (Not, Hat) totals of current journal entries in one
-- component. An absent component returns an empty map. Map order is unspecified.
-- The first read builds the map in expected time linear in the component size. The
-- first read of any component after a rebuild also visits every component once.
-- Pending updates replace only affected bases in the previous map. Further reads
-- of the same version take expected O(1) time.
-- Between carryovers, 'post' and 'postGroups' add to the totals in 'Double'.
-- 'carryBefore' rebuilds every component from exact side sums, rounded once per
-- side and base (IX-9).
sidesIn :: (Note n, Partition b)
        => Ledger n b
        -> PartKey b
        -> HashMap (BasePart b) (Double, Double)
sidesIn (Ledger ledger) = C.viewIn C.sideView C.sideMaps ledger

-- | Read a note's flow on one side since the last 'clearFlows', restricted to
-- one component and sorted by base. Matching is one-way as in 'queryIn'; the
-- query's hat is ignored and the 'PostSide' argument selects the side.
-- An absent note, component, side, or match returns @[]@.
--
-- A query without wildcards returns the query base on a match. It equals
-- the stored base under @(==)@, but fields ignored by @(==)@ come from
-- the query. A wildcard query returns the matching stored bases.
-- The lookup evaluates the query base even for an empty index. After pending
-- updates, an exact lookup searches f flows on that side in O(log(f + 1)) time.
-- A wildcard also scans the component's flows and recently touched bases (IX-4).
flowIn :: forall n b. (Note n, Partition b)
       => Ledger n b
       -> n
       -> PartKey b
       -> PostSide
       -> b
       -> [(BasePart b, Double)]
flowIn (Ledger ledger) note key side query
    | haveWildcard wanted = C.flowsIn (matchesQuery wanted) ledger note onHat key
    | partKey (Proxy :: Proxy b) wanted == key, value > 0 = [(wanted, value)]
    | otherwise = []
  where
    wanted = base query
    onHat  = side == HatSide
    value  = case C.idOf ledger wanted of
        -1 -> 0
        i  -> C.flowOf ledger note onHat i

-- * Journal and updates

-- | Read all terms in order within each note, base, and side, including
-- carryover and settlement. No cancellation or compression occurs.
-- Without pending terms, all versions since a rebuild share one journal. Otherwise
-- each call costs expected O(n + p) for n notes and p pending chunks.
-- Each note's first expansion takes expected time linear in its terms.
-- A note with pending terms can pay this cost again on each call.
-- Storing 2^31 or more amounts in one note raises an error on expansion.
-- Laws IX-2, IX-5, IX-6, and IX-11.
journal :: (Note n, Partition b) => Ledger n b -> Journal n Double b
journal (Ledger ledger) = C.journalOf ledger

-- | Reset only the flows (IX-4). New postings start from zero. Pending terms are
-- indexed now rather than at the next read, which releases the earlier flows.
-- Without pending terms this takes O(1). A rebuild occurs when eight times the
-- pending term count reaches the total that 'post' compares, now without flows.
clearFlows :: (Note n, Partition b) => Ledger n b -> Ledger n b
clearFlows (Ledger ledger) = Ledger (C.forgetFlows ledger)

-- | Append a checked posting in @foldEntries@ order without applying @bar@ or
-- @compress@. Buffering s terms takes expected O(s) time. A rebuild occurs when
-- four times the pending term count reaches 256 plus the largest of three counts,
-- plus the note count if any new bases arrived. The three count the bases, the
-- components, and the flows of the notes with pending terms. Along one chain of
-- versions, and with few hash collisions, this amortizes the copies of a rebuild
-- over the buffered terms. Ordering new bases and flows also costs up to
-- O(log(b + 1)) per insertion for b bases. Repeated forks from one version can each
-- pay for the same rebuild. More than 2^30 bases raises an error.
-- Laws IX-1, IX-2, IX-3, IX-4, and IX-10.
post :: (Note n, Partition b) => n -> Posting Double b -> Ledger n b -> Ledger n b
post note posting (Ledger ledger) = Ledger (C.appendChunk note chunk new ledger)
  where
    E.OnePosting rows new = E.encodeOne (C.knownBases ledger) (C.idOf ledger)
                          $ Posting.postingAlg posting
    chunk = E.Sequential rows

-- | Append postings under one note. Assign them round-robin, including empty
-- postings, and add the group sums along the fixed tree of IX-12. The journal
-- receives the terms in the same order as 'post' (Definition 3.3). Only index
-- rounding depends on the grouping. A count below one selects one group.
-- For p postings, s terms, and g groups, allow O(p + s log(g + 1)) work in
-- addition to the rebuild costs of 'post'. Small batches group only touched bases.
-- More than 2^30 bases raises an error. Laws IX-2, IX-3, IX-4, IX-10, and IX-12.
postGroups :: forall n b. (Note n, Partition b)
           => Int
           -> n
           -> [Posting Double b]
           -> Ledger n b
           -> Ledger n b
postGroups count note postings (Ledger ledger) = Ledger (C.appendTree count note encoded ledger)
  where
    encoded = C.encode ledger (map Posting.postingAlg postings)

-- | Test the rounded expired totals before filtering closed bases.
carry :: (Note n, Partition b)
      => Bool
      -> (n -> Bool)
      -> n
      -> Ledger n b
      -> Either (LedgerError b) (Ledger n b)
carry closing expired note (Ledger ledger) =
    maybe (Left failure) (Right . Ledger) (C.carry closing expired note ledger)
  where
    failure = CarryFailed Carry.ResultOutOfRange

-- | Replace expired entries, selected by the predicate, with one entry per
-- base under the supplied note. The predicate must not distinguish equal notes.
-- Each Not-minus-Hat sum is exact and rounded once; an exactly zero sum produces
-- no entry. Entries inside the window stay unchanged. This is explicit carryover,
-- with no implicit @bar@ or @compress@.
--
-- Net readouts, flows, and group membership retain their bits (IX-5, IX-10).
-- Zero-balance bases are removed from the net index, along with empty net
-- components (IX-3); nonzero stored net values retain their bits.
-- Every component's side totals are rebuilt from retained and carried
-- entries, rounding each exact side sum once (IX-9).
-- A rounded infinite carry or side total returns @CarryFailed ResultOutOfRange@.
-- Checked postings and decoded terms already have finite, nonnegative values
-- and concrete sides.
-- The exact journal balance can change by one rounding per base (E2). Repeated carryovers
-- accumulate those errors. Compare the net index with the original postings
-- using E1, and with the current journal using E1 + E2 (IX-2 and IX-8b).
--
-- Invariant: external values satisfy the 'Posting' contract, with at most
-- @2^50@ external scalar entries in the run, @2^52@ entries per base including
-- internal entries, and @2^31@ periods. Settlement uses current-period flows
-- once per base per period. No evaluator count checks are run.
-- After the pending rebuild, carryover scans the bases, notes, and terms.
-- Compaction also visits the retained flows and components.
carryBefore :: forall n b. (Note n, Partition b)
            => (n -> Bool)
            -> n
            -> Ledger n b
            -> Either (LedgerError b) (Ledger n b)
carryBefore = carry False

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
                   => (n -> Bool)
                   -> n
                   -> Ledger n b
                   -> Either (LedgerError b) (Ledger n b)
carryBeforeClosing = carry True

-- | Close selected bases using the pre-call flow index and append both the
-- reversal and destination entries under the supplied note. Bases whose
-- account has no closing direction, destination bases, and zero nets are
-- skipped. Every generated magnitude is non-negative. No @bar@ or @compress@
-- is applied, and all journal and index updates use the 'post' update path.
--
-- Bases are processed in ascending order. For each base, selected notes are
-- read in ascending order, sequentially adding each note's Not-minus-Hat
-- flow. The selection must not distinguish equal notes. Generated entries never
-- feed back into those pre-call inputs.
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
-- Sorting b requested bases and t selected notes costs O(b log b + t log t)
-- after scanning the flow notes. Each of the b*t lookups has the search cost
-- of 'flowIn'. Generated terms follow 'post' with the threshold of 'clearFlows'.
-- More than 2^30 bases raises an error.
settle :: forall n b. (Note n, Partition b, ExBaseClass b)
       => SettleRule
       -> (n -> Bool)
       -> HashSet (BasePart b)
       -> n
       -> Ledger n b
       -> Either (LedgerError b) (Ledger n b)
settle rule selected requested settlementNote (Ledger ledger) = do
    batch <- either (Left . SettleFailed) Right $ Settle.settleEntries rule amounts
    let steps = map snd (Settle.settlementSteps batch)
        encoded = C.encode ledger steps
    pure
        $ Ledger
        $ C.tidied
        $ C.append settlementNote encoded ledger
  where
    net :: BasePart b -> SignedNet
    net = C.netFlow selected ledger
    amounts :: Map.Map (BasePart b) SignedNet
    amounts = Map.fromList [(key, net key) | key <- HashSet.toList requested]
