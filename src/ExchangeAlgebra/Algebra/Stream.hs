{-# LANGUAGE RoleAnnotations #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}

-- | Compute totals, balances, and selected terms while generating members
-- of the redundant algebra (Definitions 4-6). Import this module qualified
-- as @AStream@ alongside @ExchangeAlgebra.Algebra@.
--
-- With @ApplicativeDo@, bind independent results to variables. You can
-- also write @(,) <$> AStream.norm <*> AStream.bar@. If the choice of
-- terms depends on a result, select the candidates first and choose among
-- them in the final @pure@. For arbitrary later queries, keep the result
-- of the ordinary @A.sigma@. Pattern matching and intermediate @let@
-- bindings in @do@ can require 'Monad'.
module ExchangeAlgebra.Algebra.Stream
    ( Query, sigma, norm, bar, proj
    ) where

import qualified Data.HashMap.Strict as Map
import ExchangeAlgebra.Algebra (Alg, HatBaseClass, HatVal)
import qualified ExchangeAlgebra.Algebra.Stream.Fold as F

-- | A request for a result of type @r@ from terms of @Alg v b@.
-- Combine independent requests with 'Applicative'. Each request receives
-- the same terms in one pass. There is no 'Monad' instance.
type role Query nominal nominal representational
newtype Query v b r = Query (F.Query () v b r)
    deriving (Functor, Applicative)

-- | Apply the generator to each input and compute the requested results.
-- The first two arguments are those of @A.sigma@. The third specifies
-- what to keep. Each generated algebra is temporary. Space also depends
-- on the requested balances and candidate terms. No files are written.
--
-- Use finite inputs constructed with the public operations. Evaluation
-- checks even unselected terms and updates every requested accumulator,
-- including when only part of the result is used. Zero contributes no
-- terms. A negative or nonfinite amount or a wildcard side raises an error.
-- A lazy result can retain the accumulators until you evaluate it.
--
-- >>> import qualified ExchangeAlgebra.Algebra.Stream as AStream
-- >>> import ExchangeAlgebra.Algebra (Hat(..), HatBase(..), CountUnit(..), (.@))
-- >>> let make x = x .@ (Not :< Yen)
-- >>> AStream.sigma [2,3 :: Double] make AStream.norm
-- 5.0
{-# INLINE sigma #-}
sigma :: (HatVal v, HatBaseClass b)
      => [a] -> (a -> Alg v b) -> Query v b r -> r
sigma xs make (Query q) = F.runAlg xs make q

-- | Return @A.norm (A.sigma xs make)@, counting both Hat and Not terms
-- before cancellation. The empty input gives zero.
{-# INLINE norm #-}
norm :: HatVal v => Query v b v
norm = Query F.norm

-- | Return the balances of @A.bar (A.sigma xs make)@. Cancel Hat and Not
-- once per base across all inputs. Equal bases can have different display
-- labels. The stream uses the first label it encounters.
{-# INLINE bar #-}
bar :: Query v b (Alg v b)
bar = Query F.bar

-- | Select original terms as in @A.proj patterns (A.sigma xs make)@.
-- An empty list selects nothing. Overlapping patterns select each term
-- once. Repeated terms keep their order within each base and side.
-- A wildcard in a pattern matches any stored value in that position.
--
-- For custom bases, equal stored keys must agree on all components used
-- for matching. Otherwise use @A.proj@ on the completed algebra. Order
-- across bases and display labels of equal keys can differ.
{-# INLINE proj #-}
proj :: (HatVal v, HatBaseClass b) => [b] -> Query v b (Alg v b)
proj patterns = Query (Map.lookupDefault mempty () <$> F.project F.everything patterns)
