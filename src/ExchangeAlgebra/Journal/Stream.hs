{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Compute a journal's total and balances together with selected original
-- entries (Definitions 10-12). Import this module qualified as @JStream@
-- alongside @ExchangeAlgebra.Journal@.
--
-- Enable @ApplicativeDo@ to bind independent results to variables.
-- A pattern match, an intermediate @let@, or a dependent request can require
-- 'Monad'. Use @(,) <$> JStream.norm <*> JStream.bar@ for a pair, or
-- select the candidates first and choose among them in the final @pure@.
-- If you need the entire history or later queries, keep the result of
-- the ordinary @J.sigma@. A full projection also retains every term.
module ExchangeAlgebra.Journal.Stream
    ( Query, sigma, norm, bar, projWithNote, projWithBase, projWithNoteBase
    ) where

import qualified ExchangeAlgebra.Algebra.Stream.Fold as F
import ExchangeAlgebra.Journal (HatBaseClass, HatVal, Journal, Note(plank), (.|), fromMap)
import qualified ExchangeAlgebra.Journal.Internal as Q

-- | A request for a result of type @r@ from a @Journal n v b@.
-- Independent requests share a single traversal through 'Applicative'.
-- There is no 'Monad' instance.
type role Query nominal nominal nominal representational
newtype Query n v b r = Query (F.Query n v b r)
    deriving (Functor, Applicative)

-- | Apply the generator to each input and return the requested results.
-- Supply the same list and generator as for @J.sigma@. Each generated
-- journal is temporary. No files are written. Unselected entries cannot
-- be recovered from the results.
--
-- Use finite inputs constructed with the public operations. Evaluation
-- checks even unselected terms and updates each requested accumulator,
-- including when only part of the result is used. Zero contributes no
-- terms. A negative or nonfinite amount or a wildcard side raises an error.
-- A lazy result can retain the accumulators until you evaluate it.
--
-- >>> :set -XApplicativeDo
-- >>> import qualified ExchangeAlgebra.Journal.Stream as JStream
-- >>> import ExchangeAlgebra.Journal (Hat(..), HatBase(..), CountUnit(..), (.@), (.|))
-- >>> let make (n,x) = (x .@ (Not :< Yen)) .| n
-- >>> let rows = [(1,2), (2,3)] :: [(Int,Double)]
-- >>> :{
-- let (total, selected) = JStream.sigma rows make $ do
--       gross <- JStream.norm
--       part  <- JStream.projWithNote [1]
--       pure (gross, part)
-- :}
--
-- >>> import qualified ExchangeAlgebra.Journal as J
-- >>> (total, J.norm selected)
-- (5.0,2.0)
{-# INLINE sigma #-}
sigma :: (Note n, HatVal v, HatBaseClass b)
      => [a] -> (a -> Journal n v b) -> Query n v b r -> r
sigma xs make (Query q) = Q.runJournal xs make q

-- | Return @J.norm (J.sigma xs make)@, counting both Hat and Not terms
-- across all notes before cancellation. The empty input gives zero.
{-# INLINE norm #-}
norm :: HatVal v => Query n v b v
norm = Query Q.norm

-- | Return the journal balances of @J.bar (J.sigma xs make)@. Cancel
-- terms across notes once per base and attach the blank note 'plank'
-- to the result. Complete cancellation gives the empty journal.
-- Equal keys can have different labels. The stream uses the first one.
{-# INLINE bar #-}
bar :: (Note n, HatVal v, HatBaseClass b) => Query n v b (Journal n v b)
bar = Query ((.| plank) <$> Q.bar)

-- | Return the original entries of @J.projWithNote notes (J.sigma xs make)@.
-- An empty list selects nothing. A blank note selects every note.
-- Duplicate notes in the query select each term only once. Repeated
-- terms keep their order within each note, base, and side.
{-# INLINE projWithNote #-}
projWithNote :: (Note n, HatVal v, HatBaseClass b) => [n] -> Query n v b (Journal n v b)
projWithNote ns = Query (Q.collect (Q.withNote ns))

-- | Select the original terms of @J.projWithBase bases (J.sigma xs make)@.
-- A wildcard in a pattern matches any stored value in that position.
-- An empty list selects nothing. Overlaps select each term only once.
-- The fold keeps candidate terms and one record per distinct requested
-- note encountered, even if none of its terms match a base.
--
-- Equal stored keys must agree on the components used for matching.
-- Otherwise use @J.projWithBase@ on the completed journal. Display labels
-- of equal keys and order across distinct bases or notes can differ.
{-# INLINE projWithBase #-}
projWithBase :: (Note n, HatVal v, HatBaseClass b) => [b] -> Query n v b (Journal n v b)
projWithBase = projWithNoteBase []

-- | Select the original terms of @J.projWithNoteBase ns bs (J.sigma xs make)@.
-- An empty note list or a blank note allows all notes. An empty base
-- list selects nothing. The matching rules of 'projWithBase' apply.
{-# INLINE projWithNoteBase #-}
projWithNoteBase :: (Note n, HatVal v, HatBaseClass b)
                 => [n] -> [b] -> Query n v b (Journal n v b)
projWithNoteBase ns bs = Query (fromMap <$> F.project notes bs)
  where
    notes = case ns of
        [] -> Q.everything
        _  -> Q.withNote ns
