{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE TypeFamilies #-}

-- | Shared folds for terms of the redundant algebra (Definitions 4-6).
-- The label is opaque here. The algebra stream uses () for every term.
module ExchangeAlgebra.Algebra.Stream.Fold
    ( Query, Selection(..)
    , run, runAlg, runWith, runLabeled, collectByLabel
    , norm, normOf, bar, pair, collectAlg
    , everything, withBase, project
    ) where

import Control.Monad (when)
import Control.Monad.ST (ST, runST, stToIO)
import qualified Data.Vector.Strict as V
import qualified ExchangeAlgebra.Algebra.Core.Columnar as C
import Data.Hashable (Hashable)
import qualified Data.HashMap.Strict as Map
import qualified Data.HashSet as Set
import ExchangeAlgebra.Algebra.Base.Representation (HatBaseClass(..), Hat(..))
import qualified ExchangeAlgebra.Algebra.Core.Representation as A
import ExchangeAlgebra.Algebra.Element.Representation (Element(..), matchesQuery)
import ExchangeAlgebra.Algebra.Value.Class (HatVal(..))
import GHC.IO (ioToST)

-- Ordinary algebra sigma normalizes one term to a singleton. Journal
-- sigma can retain an indexed algebra with one term after cancellation.
-- That distinction determines which projection a custom base uses.
data Shape = Term | Indexed

-- | A closed set of consumers. The flag requests one shared residual table.
-- The last argument of the finalizer is the completed residual algebra.
data Query n v b r = forall a. Query !Bool a (a -> Shape -> n -> v -> b -> a) (a -> A.Alg v b -> r)

-- | A per-posting predicate. Multiple matching patterns never duplicate a term.
newtype Selection n b = Selection (n -> b -> Bool)

-- | Select all nonzero terms, including terms that subsequently cancel.
everything :: Selection n b
everything = Selection (\_ _ -> True)

-- | Match the pattern against each individual posting, as for @proj@
-- on a singleton. Empty patterns select nothing. This uses the same one-way
-- 'matchesQuery' as singleton projection. For custom, ragged element indexes
-- that use different lookup semantics, project the completed journal instead.
withBase :: HatBaseClass b => [b] -> Selection n b
withBase bs = Selection (\_ b -> any (\q -> matchesQuery q b) bs)

-- | Accumulate both sides before cancellation and round the total once.
{-# INLINE norm #-}
norm :: HatVal v => Query n v b v
norm = normOf everything

-- | Gross norm of a selection, without retaining the selected postings.
-- Both sides contribute, even if the corresponding net amount is zero.
{-# INLINE normOf #-}
normOf :: HatVal v => Selection n b -> Query n v b v
normOf (Selection matches) = Query False Nothing step finish
  where
    step acc _ n v b
        | matches n b = let !next = addAccum v (maybe emptyAccum id acc)
                        in Just next
        | otherwise   = acc
    finish acc _ = maybe 0 roundAccum acc

-- | Explicit global cancellation, equivalent in amounts to @bar@ on
-- the combined algebra. Retain the first representative key.
{-# INLINE bar #-}
bar :: Query n v b (A.Alg v b)
bar = Query True () (\_ _ _ _ _ -> ()) (\_ net -> net)

data Both a b = Both !a !b

-- Transform only the result. Keep the strict update of each term intact.
instance Functor (Query n v b) where
    {-# INLINE fmap #-}
    fmap f (Query net initial step finish) =
        Query net initial step (\acc residual -> f (finish acc residual))

-- Every request sees the same input. Even a constant request leaves the
-- driver's validation, generation, and any output effects intact.
instance Applicative (Query n v b) where
    {-# INLINE pure #-}
    pure x = Query False () (\() _ _ _ _ -> ()) (\() _ -> x)
    {-# INLINE (<*>) #-}
    (<*>) = combine ($)

{-# INLINE combine #-}
combine :: (x -> y -> r) -> Query n v b x -> Query n v b y -> Query n v b r
combine f (Query left a stepA endA) (Query right b stepB endB) =
    Query (left || right) (Both a b) step finish
  where
    step (Both x y) sh n v k = Both (stepA x sh n v k) (stepB y sh n v k)
    finish (Both x y) net = f (endA x net) (endB y net)

-- | Update both requests on the very same terms. Only bar is shared if
-- repeated. All requested consumers run even if a result is later ignored.
{-# INLINE pair #-}
pair :: Query n v b x -> Query n v b y -> Query n v b (x,y)
pair = combine (,)

-- | Collect an ordinary algebra, dropping the notes. Each base and side
-- keeps its input order. No implicit compression or cancellation.
{-# INLINE collectAlg #-}
collectAlg :: (HatVal v, HatBaseClass b) => Selection n b -> Query n v b (A.Alg v b)
collectAlg (Selection matches) = Query False Map.empty step (\m _ -> A.mkAlgFromMap m)
  where
    step m _ n v k | matches n k = A.mergeAlgMap m (A.Single v k)
                 | otherwise = m

-- The shape is per label. In particular, one retained candidate does
-- not imply that the source was a singleton.
data Candidates v b
    = First !(A.Alg v b)
    | Multiple !(Map.HashMap (BasePart b) (A.Pair v))

-- | Keep the original sequence for each selected label.
{-# INLINE collectByLabel #-}
collectByLabel :: (Eq n, Hashable n, HatVal v, HatBaseClass b)
               => Selection n b -> Query n v b (Map.HashMap n (A.Alg v b))
collectByLabel selection = collectCandidates selection (const True) (const True) id

-- | Select bases within each requested label. The prefilter for indexed
-- inputs is necessary but not sufficient for a wildcard with concrete
-- components. Ordinary proj checks the components and resolves overlaps.
-- The label predicate sees only (). Filtering individual bases here
-- would discard information about the original number of terms.
{-# INLINE project #-}
project :: (Eq n, Hashable n, HatVal v, HatBaseClass b)
        => Selection n () -> [b] -> Query n v b (Map.HashMap n (A.Alg v b))
project _ [] = pure Map.empty
project (Selection include) queries =
    collectCandidates labels singleton candidate (A.proj queries)
  where
    labels = Selection (\n _ -> include n ())
    singleton b = any (\q -> matchesQuery q b) queries
    exact = Set.fromList [(hat q, base q) | q <- queries, not (haveWildcard (base q))]
    wild = [q | q <- queries, haveWildcard (base q)]
    candidate b =
        Set.member (hat b, base b) exact || Set.member (HatNot, base b) exact ||
        any (\q -> (hat q == HatNot || hat q == hat b) && matchesQuery (base q) (base b)) wild

{-# INLINE collectCandidates #-}
collectCandidates :: (Eq n, Hashable n, HatVal v, HatBaseClass b)
                  => Selection n b -> (b -> Bool) -> (b -> Bool)
                  -> (A.Alg v b -> A.Alg v b) -> Query n v b (Map.HashMap n (A.Alg v b))
collectCandidates (Selection include) singleton candidate select = Query False Map.empty step finish
  where
    step m sh n v b
        | include n b = Map.alter (Just . add sh v b) n m
        | otherwise   = m
    add Term v b Nothing
        | candidate b || singleton b = First (A.Single v b)
        | otherwise                  = First A.Zero
    add Indexed v b Nothing = append v b Map.empty
    add _ v b (Just (First a))    = append v b (A.mergeAlgMap Map.empty a)
    add _ v b (Just (Multiple m)) = append v b m
    append v b m
        | candidate b = Multiple (A.mergeAlgMap m (A.Single v b))
        | otherwise   = Multiple m
    finish m _ = Map.map complete m
    complete (First a) = select a
    complete (Multiple m)
        | Map.null m = A.Zero
        | otherwise  = select (A.linerFromMap m)

-- | One note and a finite list of amounts and bases per input. Use @()@
-- for the note if no journal or note predicates are needed. All postings,
-- even unselected ones, are checked as by the smart constructor. Zero amounts are skipped.
{-# INLINE run #-}
run :: (HatVal v, HatBaseClass b)
    => [a] -> (a -> (n,[(v,b)])) -> Query n v b r -> r
run xs make query = runST (drive xs (pure . row . make) query (\_ _ _ -> pure ()))

row :: (n, [(v,b)]) -> (n, Shape, [(v,b)])
row (n,ps) = (n,Term,ps)

-- | Keep the shape of the input algebra for each label. The generator
-- can supply several labels per input. Each input is evaluated once.
{-# INLINE runLabeled #-}
runLabeled :: (HatVal v, HatBaseClass b)
           => [a] -> (a -> [(n,A.Alg v b)]) -> Query n v b r -> r
runLabeled xs make query =
    runST (drive (concatMap make xs) expand query (\_ _ _ -> pure ()))
  where
    expand (n,a) = pure (n,shape a,terms a)
    shape (A.Single _ _) = Term
    shape _              = Indexed

-- | Accept an existing algebra generator. Each row is materialized, not
-- the full input. The generator's internal traversal order is used.
-- Like 'run', recheck every amount. In particular, an overflow rounded
-- to infinity by an earlier @bar@ is rejected as an input posting.
{-# INLINE runAlg #-}
runAlg :: (HatVal v, HatBaseClass b)
       => [a] -> (a -> A.Alg v b) -> Query () v b r -> r
runAlg xs make = run xs (\x -> ((), terms (make x)))

-- Small inputs already store terms in sequence order. Avoid building
-- a hash map for every generated row just to enumerate its terms.
{-# INLINE terms #-}
terms :: (HatVal v, HatBaseClass b) => A.Alg v b -> [(v,b)]
terms (A.Small _ items) = V.foldr (\(C.Term v b) rest -> (v,b) : rest) [] items
terms (A.Single v b) = [(v,b)]
terms a = reverse (A.foldEntries (\xs v b -> (v,b):xs) [] a)

-- | Like 'run', with a sequenced generator and a sink for selected original
-- postings in input order. No implicit storage or retry. Earlier effects
-- survive a failed validation or callback. The caller owns file lifetimes,
-- transactional publication, and any ordering required by a report.
{-# INLINE runWith #-}
runWith :: (HatVal v, HatBaseClass b)
        => [a] -> (a -> IO (n,[(v,b)])) -> Query n v b r
        -> Selection n b -> (n -> v -> b -> IO ()) -> IO r
runWith xs make query (Selection matches) sink =
    stToIO (drive xs (fmap row . ioToST . make) query output)
  where
    output n v b = when (matches n b) (ioToST (sink n v b))

{-# INLINE drive #-}
drive :: (HatVal v, HatBaseClass b)
      => [a] -> (a -> ST s (n,Shape,[(v,b)])) -> Query n v b r
      -> (n -> v -> b -> ST s ()) -> ST s r
drive xs make (Query net initial step finish) output
    | net = do
        (acc, residual) <- A.withPostingBar consume
        pure (finish acc residual)
    | otherwise = do
        acc <- consume (\_ _ -> pure ())
        pure (finish acc A.Zero)
  where
    consume push = rows initial xs
      where
        rows !acc [] = pure acc
        rows !acc (x:more) = do
            (n,sh,ps) <- make x
            let loop !z [] = rows z more
                loop !z ((v,b):rest)
                    | A.checkedNonzero v b = do
                        push v b
                        output n v b
                        loop (step z sh n v b) rest
                    | otherwise = loop z rest
            loop acc ps
