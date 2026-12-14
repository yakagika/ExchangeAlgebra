-- | Experimental one-pass reductions. This module is outside the PVP contract.
--
-- Use qualified imports. For example, with one note per input row:
--
-- @
-- Q.run rows make (Q.pair Q.norm (Q.pair Q.bar (Q.collect (Q.withNote ["A"]))))
-- @
--
-- The result contains the gross amount, the net algebra across notes, and
-- the selected original journal. Nothing is written automatically. Use the
-- ordinary 'J.sigma' when future queries need arbitrary access to the history.
-- Use one invocation per period when whole period journals are required.
-- Storage is proportional to the distinct bases for bar and the entries
-- collected, plus the active input row and anything retained by the caller.
module ExchangeAlgebra.Journal.Internal
    ( Query, Selection
    , run, runAlg, runJournal, runWith
    , norm, normOf, bar, pair, collect, collectAlg
    , everything, withNote, withBase, withNoteBase
    ) where

import qualified Data.HashMap.Strict as Map
import qualified Data.Set as Set
import ExchangeAlgebra.Algebra.Base.Representation (HatBaseClass)
import ExchangeAlgebra.Algebra.Stream.Fold
import ExchangeAlgebra.Algebra.Value.Class (HatVal)
import qualified ExchangeAlgebra.Journal.Core.Representation as J

-- | As in 'J.projWithNote', the empty list selects nothing and a blank
-- note selects everything.
withNote :: J.Note n => [n] -> Selection n b
withNote ns
    | any J.isPlank ns = everything
    | otherwise = let keys = Set.fromList ns in Selection (\n _ -> Set.member n keys)

-- | As in 'J.projWithNoteBase', no notes means no note restriction.
withNoteBase :: (J.Note n, HatBaseClass b) => [n] -> [b] -> Selection n b
withNoteBase [] bs = withBase bs
withNoteBase ns bs = Selection (\n b -> notes n b && bases n b)
  where
    Selection notes = withNote ns
    Selection bases = withBase bs

-- | Collect the selected original entries as an ordinary journal, keeping
-- per-note, per-base, per-side sequences. Cross-key order is unspecified.
{-# INLINE collect #-}
collect :: (J.Note n, HatVal v, HatBaseClass b)
        => Selection n b -> Query n v b (J.Journal n v b)
collect selection = J.fromMap <$> collectByLabel selection

-- | Accept an existing journal generator. Traverse one input journal at a
-- time. An already cancelled or compressed row cannot recover lost terms.
-- As with 'runAlg', an invalid amount, including overflow from an earlier
-- computation, is rejected even when its note is not selected.
{-# INLINE runJournal #-}
runJournal :: (J.Note n, HatVal v, HatBaseClass b)
           => [a] -> (a -> J.Journal n v b) -> Query n v b r -> r
runJournal xs make = runLabeled xs (Map.toList . J.toMap . make)
