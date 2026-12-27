{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Capital requirements, depreciation rates, investment policies, and the capacity that required
-- equipment allows. This fixed-price input-output template layer uses template axes and is
-- consumed by the capital stages and model setup. Read t'CapitalCoefficients' and
-- t'DepreciationRates' first, then t'CapitalPolicy', then t'EquipmentNeed'.
-- Definitions 6.13.1, 6.13.4--6.13.5 and 6.16.3 specify the contracts.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.InputOutput.Capital
  ( -- * Capital requirements and depreciation
    CapitalCoefficients
  , mkCapitalCoefficients
  , capitalCoefficient
  , capitalSupport
  , DepreciationRate
  , DepreciationRates
  , mkDepreciationRates
  , depreciationRate
    -- * Investment policies
  , AdjustmentSpeed
  , InvestInputs(..)
  , CapitalPolicy(..)
  , expectedStock
  , ownedStock
    -- * Required equipment
  , UtilizationRate
  , EquipmentNeed
  , mkEquipmentNeed
  , needSupplier
  , needPerUnit
  , EquipmentCapacity(..)
  , equipmentCapacity
    -- * Errors
  , CapitalError(..)
  ) where

import Control.DeepSeq (NFData(..))
import Control.Monad (foldM)
import Data.Binary (Binary(..))
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set

import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Reports invalid capital coefficients or depreciation rates (Definition 6.13.1).
data CapitalError
  = -- | A capital-good identifier is outside the model input domain (Definition 6.13.1).
    NegativeCapitalGood Good
  | -- | A capital user-sector identifier is outside the model input domain (Definition 6.13.1).
    NegativeCapitalSector SectorId
  | -- | Capital coefficient is below zero (Definition 6.13.1).
    NegativeCapitalCoefficient Good SectorId Double
  | -- | Sparse capital coefficient coordinates repeat (Definition 6.13.1).
    DuplicateCapitalCoefficient Good SectorId
  | -- | Capital coefficient is NaN or infinite (Definition 6.13.1).
    NotFiniteCapitalCoefficient Good SectorId
  | -- | Depreciation rate is non-finite or outside @[0, 1)@ (Definition 6.13.1).
    DepreciationOutOfRange Good Double
  | -- | Normal utilization of the using industry is non-finite or outside @(0, 1]@
    -- (Definition 6.16.1).
    UtilizationOutOfRange SectorId Double
  | -- | Equipment per unit of capacity u* b of the capital good and using industry is not
    -- positive and finite, for example after underflow (Definition 6.16.1).
    EquipmentNeedNotPositive Good SectorId Double
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Capital requirements and depreciation
------------------------------------------------------------------

-- | Dimensionless fraction of capital stock depreciated per term. The constructor
-- 'mkDepreciationRates' validates rates in @[0, 1)@. This 'Double' synonym aids
-- readability; it does not enforce the range at the type level.
type DepreciationRate = Double

-- | Validated stock per unit of user-sector output (Definition 6.13.1). The constructor is not
-- exported and the type has no t'GHC.Generics.Generic' instance, so every value passed
-- 'mkCapitalCoefficients'.
newtype CapitalCoefficients = CapitalCoefficients (Map (Good, SectorId) Double)
  deriving stock (Eq, Show)

-- | Forces every requirement.
instance NFData CapitalCoefficients where
  rnf (CapitalCoefficients table) = rnf table

-- | Stores the map of positive requirements and decodes through
-- 'mkCapitalCoefficients'.
instance Binary CapitalCoefficients where
  put (CapitalCoefficients table) = put table
  get = do
    table <- get
    either (fail . show) pure $ mkCapitalCoefficients
      [(good, sector, value) | ((good, sector), value) <- Map.toAscList table]

-- | Validates entries in input order, including duplicate zero entries (Definition 6.13.1).
mkCapitalCoefficients :: [(Good, SectorId, Double)] -> Either CapitalError CapitalCoefficients
mkCapitalCoefficients values = CapitalCoefficients . snd <$> foldM add (Set.empty, Map.empty) values
  where
    add (seen, table) (good, sector, value)
      | isNegativeGood good = Left (NegativeCapitalGood good)
      | isNegativeSector sector = Left (NegativeCapitalSector sector)
      | isNaN value || isInfinite value = Left (NotFiniteCapitalCoefficient good sector)
      | value < 0 = Left (NegativeCapitalCoefficient good sector value)
      | key `Set.member` seen = Left (DuplicateCapitalCoefficient good sector)
      | value == 0 = Right (Set.insert key seen, table)
      | otherwise = Right (Set.insert key seen, Map.insert key value table)
      where key = (good, sector)

-- | Returns zero for absent capital requirements (Definition 6.13.1).
capitalCoefficient :: CapitalCoefficients -> Good -> SectorId -> Double
capitalCoefficient (CapitalCoefficients table) good sector =
  Map.findWithDefault 0 (good, sector) table

-- | Lists positive requirements in ascending good/user order (Definition 6.13.1).
capitalSupport :: CapitalCoefficients -> [(Good, SectorId)]
capitalSupport (CapitalCoefficients table) = Map.keys table

-- | Validated depreciation fractions, indexed by capital good (Definition 6.13.1). The
-- constructor is not exported and the type has no t'GHC.Generics.Generic' instance, so every value
-- passed 'mkDepreciationRates'.
newtype DepreciationRates = DepreciationRates (Map Good DepreciationRate)
  deriving stock (Eq, Show)

-- | Forces every rate.
instance NFData DepreciationRates where
  rnf (DepreciationRates table) = rnf table

-- | Stores the rate map and decodes through
-- 'mkDepreciationRates'.
instance Binary DepreciationRates where
  put (DepreciationRates table) = put table
  get = get >>= either (fail . show) pure . mkDepreciationRates

-- | Rejects the first ascending entry outside the finite interval [0,1) (Definition 6.13.1).
mkDepreciationRates :: Map Good DepreciationRate -> Either CapitalError DepreciationRates
mkDepreciationRates table = DepreciationRates table <$ traverse validate (Map.toAscList table)
  where
    validate :: (Good, DepreciationRate) -> Either CapitalError ()
    validate (good, value)
      | isNegativeGood good                         = Left (NegativeCapitalGood good)
      | not (finiteNonNegative value) || value >= 1 =
          Left (DepreciationOutOfRange good value)
      | otherwise                                   = Right ()

-- | Looks up a good's depreciation fraction without supplying a default (Definition 6.13.1).
depreciationRate :: DepreciationRates -> Good -> Maybe DepreciationRate
depreciationRate (DepreciationRates table) good = Map.lookup good table

------------------------------------------------------------------
-- * Investment policies
------------------------------------------------------------------

-- | Dimensionless adjustment speed per term. The model construction boundary
-- validates that it is finite and non-negative. This 'Double' synonym aids
-- readability; it does not enforce the range at the type level.
type AdjustmentSpeed = Double

-- | Expected, owned, and target stocks and investment parameters (Definition 6.13.5).
data InvestInputs = InvestInputs
  { -- | Expected stock after depreciation and deliveries, including overdue undelivered B^K.
    ciExpected :: !Quantity
  , -- | Owned stock Ktilde = a K + J, excluding overdue capital (Definition 6.13.4).
    ciOwned    :: !Quantity
  , -- | Target stock K*: the fixed target from steady output, or b yhat under the forecast basis
    -- (Definitions 6.13.5 and 6.16.2).
    ciTarget   :: !Quantity
  , ciRate     :: !DepreciationRate -- ^ Per-term depreciation fraction.
  , ciSpeed    :: !AdjustmentSpeed  -- ^ Non-negative adjustment speed.
  }

-- | Investment rule (Definition 6.13.5). Whether a model has capital goods at
-- all is the model's configuration choice, not a constructor of this policy.
--
-- > U_i,s(t) = capInvest(Khat, Ktilde, K*, delta_s, lambda) >= 0
data CapitalPolicy = CapitalPolicy
  { -- | Investment order before runtime domain validation.
    capInvest  :: InvestInputs -> Quantity
  }

-- | Adds the depreciated opening stock, this term's deliveries, and the overdue capital, left to
-- right in 'Double', then checks that the sum is finite and inside the value domain of a posting
-- quantity (Definition 6.13.4). The legs are indexed readouts; the rate is validated in @[0, 1)@
-- at construction. A non-finite rate or an overflowing sum returns the cause.
--
-- > Khat_i,s(t) = (1 - delta_s) * K_i,s(t) + J_i,s(t) + BK_i,s(t)
expectedStock :: DepreciationRate
              -> Quantity
              -> Quantity
              -> Quantity
              -> Either ReadoutError Quantity
expectedStock rate opening delivered backlog =
  named "expectedStock" (toSigned total >>= fromSigned)
  where
    -- Khat before the domain check, one rounding per operation.
    total = (1 - rate) * opening + delivered + backlog

-- | Adds the depreciated opening stock and this term's deliveries, left to right in
-- 'Double', excluding undelivered capital (Definition 6.13.4). The legs are indexed readouts;
-- the rate is validated in @[0, 1)@ at construction. A non-finite or out-of-domain result
-- returns its cause under this function's name, using the same checks as 'expectedStock'.
--
-- > Ktilde_i,s(t) = (1 - delta_s) * K_i,s(t) + J_i,s(t)
ownedStock :: DepreciationRate -> Quantity -> Quantity -> Either ReadoutError Quantity
ownedStock rate opening delivered =
  named "ownedStock" (toSigned total >>= fromSigned)
  where
    -- Ktilde before the domain check, one rounding per operation.
    total :: Quantity
    total = (1 - rate) * opening + delivered

------------------------------------------------------------------
-- * Required equipment
------------------------------------------------------------------

-- | Dimensionless normal utilization u*_i of an industry's equipment. The constructor
-- 'mkEquipmentNeed' validates it in @(0, 1]@. This 'Double' synonym aids readability; it does
-- not enforce the range at the type level.
type UtilizationRate = Double

-- | Equipment of one capital good that one unit of an industry's capacity requires,
-- beta_{i,s} = u*_i b_{i,s}, with the supplier s of that good (Definition 6.16.3). The
-- constructor is not exported, so beta is positive and finite.
data EquipmentNeed = EquipmentNeed !SectorId !Double
  deriving stock (Eq, Show)

-- | Forces the supplier and the requirement.
instance NFData EquipmentNeed where
  rnf (EquipmentNeed supplier perUnit) = rnf supplier `seq` rnf perUnit

-- | Checks the utilization of the using industry, then the product beta = u* b in 'Double'
-- (Definition 6.16.1). The coefficient comes from t'CapitalCoefficients', so it is positive and
-- finite; the product can still underflow to zero, which is rejected because the capacity
-- divides by it.
--
-- > beta_{i,s} = u*_i * b_{i,s},   0 < u*_i <= 1,   beta_{i,s} > 0 and finite
mkEquipmentNeed :: Good              -- ^ Capital good g_s, for errors.
                -> SectorId          -- ^ Using industry i, for errors.
                -> SectorId          -- ^ Supplier s of the capital good.
                -> UtilizationRate   -- ^ u*_i.
                -> Double            -- ^ b_{i,s}.
                -> Either CapitalError EquipmentNeed
mkEquipmentNeed good customer supplier utilization coefficient
  | not (utilization > 0 && utilization <= 1) = Left (UtilizationOutOfRange customer utilization)
  | not (perUnit > 0) || isInfinite perUnit   = Left (EquipmentNeedNotPositive good
                                                                               customer
                                                                               perUnit)
  | otherwise                                 = Right (EquipmentNeed supplier perUnit)
  where
    -- beta = u* b, one rounding. The comparisons are false for NaN, so NaN fails both guards.
    perUnit :: Double
    perUnit = utilization * coefficient

-- | The supplier s of the capital good.
needSupplier :: EquipmentNeed -> SectorId
needSupplier (EquipmentNeed supplier _) = supplier

-- | beta_{i,s}: positive and finite.
needPerUnit :: EquipmentNeed -> Double
needPerUnit (EquipmentNeed _ perUnit) = perUnit

-- | Output an industry's opening equipment allows (Definition 6.16.3): a finite Amount together
-- with the supplier whose equipment sets it, or no bound at all.
data EquipmentCapacity
  = EquipmentBound !Quantity !SectorId -- ^ CAP_i and the supplier s of the binding equipment.
  | EquipmentUnbounded                 -- ^ No equipment candidate, or every quotient too large.
  deriving stock (Eq, Show)

-- | The capacity of required equipment: the minimum over the candidates of the opening stock
-- clipped at 0 over beta, with 'EquipmentUnbounded' as the identity, so an industry without
-- candidates is unbounded (Definition 6.16.3). A quotient too large to represent is
-- 'EquipmentUnbounded' instead of an infinite Amount. Among candidates with the same capacity the
-- binding one is the supplier with the lowest sector number (not the lowest good number). A
-- non-finite stock is a broken ledger and fails with its cause; nothing is added across
-- different capital goods.
--
-- > CAP_i = min_{s: b_{i,s} > 0} max(0, K_{i,s}(t)) / beta_{i,s}
equipmentCapacity :: [(EquipmentNeed, Quantity)] -> Either NumericError EquipmentCapacity
equipmentCapacity = foldM tighter EquipmentUnbounded
  where
    -- Keeps the smaller bound; a tie keeps the lower supplier number.
    tighter :: EquipmentCapacity
            -> (EquipmentNeed, Quantity)
            -> Either NumericError EquipmentCapacity
    tighter current (EquipmentNeed supplier perUnit, stock)
      | isNaN stock || isInfinite stock = Left NotFinite
      | isInfinite quotient             = Right current
      | otherwise                       = Right $ case current of
          EquipmentUnbounded -> EquipmentBound quotient supplier
          EquipmentBound bound bounding
            | quotient < bound
              || (quotient == bound && supplier < bounding) -> EquipmentBound quotient supplier
            | otherwise                                     -> current
      where
        -- max(0, K) / beta: finite over positive finite, never NaN.
        quotient :: Quantity
        quotient = max 0 stock / perUnit
