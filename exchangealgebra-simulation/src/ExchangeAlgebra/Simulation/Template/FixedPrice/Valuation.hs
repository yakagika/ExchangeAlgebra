{-# LANGUAGE DerivingStrategies #-}

-- | Validated price tables, unit conversion, and material cost tables. This fixed-price
-- input-output template layer uses template account axes and technology coefficients; model
-- assembly and readouts consume it. Read t'PriceTable' and its conversions first, then construct
-- t'CostTable' with 'mkCostTable'. Definitions 6.5.1--6.5.5 and Laws 6.5.1--6.5.2 state the
-- valuation contracts.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.FixedPrice.Valuation
  ( -- * Prices and unit conversion
    PriceTable
  , mkPriceTable
  , priceOf
  , toPriceTable
  , toAmountTable
    -- * Material costs
  , CostTable
  , mkCostTable
  , unitCost
  , costValue
    -- * Errors
  , ValuationError(..)
  ) where

import Control.DeepSeq (NFData(..))
import Data.Binary (Binary(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import ExchangeAlgebra.Algebra.Base (CountUnit(..))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))

import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients, coefficient
                                                                  , inputsOf )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys (AccountAxes(axes))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductMap
                                   , productEntries
                                   , producersOf )

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Reports a missing positive-price invariant by good (Definition 6.5.1).
data ValuationError
  = -- | Good price is non-positive or non-finite (Definition 6.5.1).
    NonPositivePrice Good Price
  | -- | The adopted model domain requires the diagonal coefficient below one (Definition 6.5.5).
    UnitCostUndefined SectorId InputCoefficient
  | -- | An input good has no purchase price (Definition 6.5.5).
    MissingPrice Good
  | -- | A unit cost cannot be represented as a finite Double (Definition 6.5.5).
    CostOverflow SectorId
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Prices and unit conversion
------------------------------------------------------------------

-- | Validated map from goods to strictly positive Dollar-per-Amount prices (Definition 6.5.1).
-- The constructor is not exported and the type has no t'GHC.Generics.Generic' instance, so every
-- value passed 'mkPriceTable'.
newtype PriceTable = PriceTable (Map Good Price)
  deriving stock (Eq, Show)

-- | Forces every price.
instance NFData PriceTable where
  rnf (PriceTable prices) = rnf prices

-- | Stores the price map and decodes through 'mkPriceTable'.
instance Binary PriceTable where
  put (PriceTable prices) = put prices
  get = get >>= either (fail . show) pure . mkPriceTable

-- | Rejects non-finite or non-positive prices before constructing a PriceTable (Definition 6.5.1).
mkPriceTable :: Map Good Price -> Either ValuationError PriceTable
mkPriceTable prices = case Map.lookupMin (Map.filter invalid prices) of
  Nothing            -> Right (PriceTable prices)
  Just (good, price) -> Left (NonPositivePrice good price)
  where
    invalid price = price <= 0 || isNaN price || isInfinite price

-- | Looks up the Dollar-per-Amount price of a good (Definition 6.5.1).
priceOf :: PriceTable -> Good -> Maybe Price
priceOf (PriceTable prices) good = Map.lookup good prices

-- | Converts an account balance to Dollar using its unit and good price (Definition 6.5.2).
-- The caller chooses the amount type, such as 'Double' for an indexed readout or 'Rational'
-- for an exact calculation. With 'Rational', the conversion multiplies by the exact price.
toPriceTable :: (AccountAxes a, Real v, Fractional v)
             => PriceTable
             -> a
             -> v
             -> Either NumericError v
toPriceTable table key quantity = case axes key of
  (Products, good, _, Amount) -> maybe
    (Left (Unrepresentable (toRational quantity)))
    (Right . (quantity *) . realToFrac)
    (priceOf table good)
  _                           -> Right quantity

-- | Converts an account balance to Amount using its unit and good price (Definition 6.5.3).
-- The amount type is the caller's, as in 'toPriceTable'.
toAmountTable :: (AccountAxes a, Real v, Fractional v)
              => PriceTable
              -> a
              -> v
              -> Either NumericError v
toAmountTable table key quantity = case axes key of
  (Products, good, _, Dollar) -> maybe
    (Left (Unrepresentable (toRational quantity)))
    (Right . (quantity /) . realToFrac)
    (priceOf table good)
  _                           -> Right quantity

------------------------------------------------------------------
-- * Material costs
------------------------------------------------------------------

-- | Fixed material unit costs by producing sector (Definition 6.5.5). The constructor is not
-- exported and the type has no t'GHC.Generics.Generic' instance: a table is built by 'mkCostTable',
-- or restored unchecked by the 'Binary' instance below.
newtype CostTable = CostTable (Map SectorId Price)
  deriving stock (Eq, Show)

-- | Forces every cost.
instance NFData CostTable where
  rnf (CostTable costs) = rnf costs

-- | Stores the cost map. Decoding restores the map unchecked.
-- 'mkCostTable' needs the coefficients and prices used to solve the table, which the map lacks.
instance Binary CostTable where
  put (CostTable costs) = put costs
  get = CostTable <$> get

-- | Solves each sector's own-product material cost in exact Rational arithmetic, rounding once
-- (Definition 6.5.5).
mkCostTable :: Coefficients -> ProductMap -> PriceTable -> Either ValuationError CostTable
mkCostTable coefficients goods prices =
  CostTable <$> Map.traverseWithKey costFor (Map.fromAscList (productEntries goods))
  where
    costFor sector ownGood
      | diagonal >= 1 = Left (UnitCostUndefined sector diagonal)
      | otherwise = do
          -- Value every non-self input exactly at its purchase price.
          numerator <- fmap sum (traverse pricedInput
            (Map.toAscList (Map.delete ownGood (inputsOf coefficients sector))))

          -- Solve the self-input cost equation exactly, then round once for storage.
          let exact = numerator / (1 - toRational diagonal)
              rounded = fromRational exact
          if isNaN rounded || isInfinite rounded
            then Left (CostOverflow sector)
            else Right rounded
      where
        diagonal = coefficient coefficients ownGood sector
        pricedInput (good, input) = case priceOf prices good of
          Nothing    -> Left (MissingPrice good)
          Just price -> Right (toRational input * toRational price)

-- | Looks up one sector's stored unit production cost (Definition 6.5.5).
unitCost :: CostTable -> SectorId -> Maybe Price
unitCost (CostTable costs) sector = Map.lookup sector costs

-- | Values Products, RawMaterials, and Machinery Amount entries; Dollar is unchanged
-- (Definitions 6.5.5, 6.13.3 and 6.17.2 (i)). The first argument identifies the producers whose
-- own goods a key holds. For these producers, the least sector is valued at its unit cost kappa_i.
-- Other goods are valued at their purchase price. The caller chooses the amount type, such as
-- 'Double' for an indexed side total in an observation or 'Rational' for an exact balance
-- calculation using the exact product with the stored cost or price.
costValue :: (AccountAxes a, Real v, Fractional v)
          => (a -> SectorId -> Bool)
          -> CostTable
          -> PriceTable
          -> ProductMap
          -> a
          -> v
          -> Either NumericError v
costValue isOwn costs prices goods key quantity = case unit of
  Dollar    -> Right quantity
  Amount -> case title of
    Products
      | Just sector <- ownSector -> scaled (unitCost costs sector)
      | otherwise                -> scaled (priceOf prices good)
    Machinery
      | Just sector <- ownSector -> scaled (unitCost costs sector)
      | otherwise                -> scaled (priceOf prices good)
    RawMaterials
      | Just sector <- ownSector -> scaled (unitCost costs sector)
      | otherwise                -> scaled (priceOf prices good)
    _            -> unvalued
  _      -> unvalued
  where
    (title, good, _, unit) = axes key

    -- The least producer of this good whose own inventory the key identifies.
    ownSector :: Maybe SectorId
    ownSector = Set.lookupMin (Set.filter (isOwn key) (producersOf goods good))

    -- The quantity times a stored unit value; an absent value leaves the entry unvalued.
    scaled = maybe unvalued (Right . (quantity *) . realToFrac)
    unvalued = Left (Unrepresentable (toRational quantity))
