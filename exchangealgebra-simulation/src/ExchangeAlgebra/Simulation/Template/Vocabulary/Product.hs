{-# LANGUAGE DerivingStrategies #-}

-- | Validated sector-to-good mappings and producer queries for the fixed-price input-output
-- template. This template layer depends on "ExchangeAlgebra.Simulation.Template.Vocabulary.Axes"
-- and serves model construction, networks, and valuation. Read 'mkProductMap' first, then the total
-- projections and 'soleProducer'.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.Vocabulary.Product
  ( -- * Product mappings
    ProductMap
  , ProductError(..)
  , mkProductMap
  , identityProducts
    -- * Product queries
  , productOf
  , producersOf
  , soleProducer
  , producedGoods
  , productEntries
  , productSectors
  , ownerOf
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good(..)
                                , Owner(..)
                                , SectorId(..)
                                , isNegativeGood
                                , isNegativeSector)

------------------------------------------------------------------
-- * Product mappings
------------------------------------------------------------------

-- | A validated complete mapping from producing sectors to their single output goods.
-- The reverse index is stored with the forward map so producer queries do not rely on
-- sector and good numbers matching.
data ProductMap = ProductMap
  { productForward :: !(Map SectorId Good)
  , productInverse :: !(Map Good (Set SectorId)) }
  deriving stock (Eq, Show)

-- | Reports domain mismatches and producer-cardinality failures in product mappings.
data ProductError
  = ProductDomainMismatch (Set SectorId) (Set SectorId)
    -- ^ Expected producing sectors and the sectors supplied by the mapping.
  | NegativeSectorIdentifier SectorId
    -- ^ A producing-sector identifier is outside the model input domain.
  | NegativeGoodIdentifier Good
    -- ^ A product identifier is outside the model input domain.
  | NoProducer Good
    -- ^ The requested good has no producer in the mapping.
  | MultipleProducers Good (Set SectorId)
    -- ^ The requested good has more than one producer in the mapping.
  deriving stock (Eq, Show)

-- | Builds a product mapping whose sector keys exactly cover the expected producing sectors.
mkProductMap
  :: Set SectorId
  -> Map SectorId Good
  -> Either ProductError ProductMap
mkProductMap expected forward
  | Just sector <- firstNegativeSector expected        = Left (NegativeSectorIdentifier sector)
  | Just sector <- firstNegativeSector actual          = Left (NegativeSectorIdentifier sector)
  | Just good <- firstNegativeGood (Map.elems forward) = Left (NegativeGoodIdentifier good)
  | expected /= actual                                 =
      Left (ProductDomainMismatch expected actual)
  | otherwise                                          = Right (ProductMap forward inverse)
  where
    -- Compare the supplied keys against the complete expected sector domain.
    actual = Map.keysSet forward

    -- Retain every producer so cardinality errors remain observable at query time.
    inverse = Map.fromListWith Set.union
      [ (good, Set.singleton sector)
      | (sector, good) <- Map.toAscList forward ]

    -- Select the first negative sector in ascending order so validation order is deterministic.
    firstNegativeSector = Set.lookupMin . Set.filter isNegativeSector

    -- Select the first negative good in ascending order so validation order is deterministic.
    firstNegativeGood = Set.lookupMin . Set.filter isNegativeGood . Set.fromList

-- | Builds the conventional mapping from @SectorId n@ to @Good n@ for every sector, through
-- 'mkProductMap': a negative sector is rejected with 'NegativeSectorIdentifier' (the smallest
-- first), so every t'ProductMap' has passed the same checks.
identityProducts :: Set SectorId -> Either ProductError ProductMap
identityProducts sectors = mkProductMap sectors (Map.fromSet identityGood sectors)
  where
    -- Sector n produces good n.
    identityGood :: SectorId -> Good
    identityGood (SectorId sector) = Good sector

------------------------------------------------------------------
-- * Product queries
------------------------------------------------------------------

-- | Returns the output good of a producing sector, or 'Nothing' outside the validated domain.
productOf :: ProductMap -> SectorId -> Maybe Good
productOf products sector = Map.lookup sector (productForward products)

-- | Returns every sector producing a good; an unproduced good gives the empty set.
producersOf :: ProductMap -> Good -> Set SectorId
producersOf products good =
  Map.findWithDefault Set.empty good (productInverse products)

-- | Returns the unique producer of a good and reports zero or multiple producers explicitly.
soleProducer :: ProductMap -> Good -> Either ProductError SectorId
soleProducer products good = case Set.toAscList (producersOf products good) of
  []       -> Left (NoProducer good)
  [sector] -> Right sector
  _        -> Left (MultipleProducers good (producersOf products good))

-- | Returns the set of goods represented by the validated mapping.
producedGoods :: ProductMap -> Set Good
producedGoods = Map.keysSet . productInverse

-- | Enumerates the complete forward mapping in ascending sector order.
productEntries :: ProductMap -> [(SectorId, Good)]
productEntries = Map.toAscList . productForward

-- | Returns the complete validated domain of producing sectors.
productSectors :: ProductMap -> Set SectorId
productSectors = Map.keysSet . productForward

-- | Converts a sector to the account owner with the same agent number.
ownerOf :: SectorId -> Owner
ownerOf (SectorId sector) = Owner sector
