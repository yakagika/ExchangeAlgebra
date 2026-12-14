{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Demand history, estimators, forecast values, and inventory policies. This fixed-price
-- input-output template layer uses template quantities; model planning and order stages consume it.
-- Read t'DemandWindow' and t'SdEstimator', then t'ForecastValues', and finish
-- with t'InventoryPolicy'.
-- Definitions 6.4.1--6.4.8, 6.15.2--6.15.4, 6.15.7, and 6.17.2 and Laws 6.4.1--6.4.2 give the
-- contracts.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.Trade.Inventory
  ( -- * Demand history and estimation
    DemandWindow(..)
  , emptyWindow
  , pushDemand
  , withCurrent
  , Denominator(..)
  , PartialWindow(..)
  , SdEstimator(..)
  , demandSd
  , demandMean
    -- * Forecasts and plans
  , ForecastValues(..)
  , SafetyBasis(..)
  , safetyStock
  , targetStock
  , materialTarget
  , grossForecast
    -- * Inventory policies
  , PlanInputs(..)
  , OrderPosition(..)
  , RouteMaterial(..)
  , SelfOrder(..)
  , issuesSelfOrders
  , selfInputStock
  , DemandHistory(..)
  , InventoryPolicy(..)
  , OrderSupport(..)
  ) where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Foldable (toList)
import Data.Maybe (fromMaybe)
import Data.Sequence (Seq, (|>))
import qualified Data.Sequence as Seq
import GHC.Generics (Generic)

import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology (SelfInputStock(..))

------------------------------------------------------------------
-- * Demand history and estimation
------------------------------------------------------------------

-- | Bounded history of newest per-term order quantities in Amount (Definition 6.4.1).
data DemandWindow = DemandWindow
  { dwLength  :: !WindowLength -- ^ Maximum retained sample count (Definition 6.4.1).
  , dwSamples :: !(Seq Quantity) -- ^ Newest per-term order quantities (Definition 6.4.1).
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Creates a fixed-capacity demand window containing no observations (Definition 6.4.1).
emptyWindow :: WindowLength -> DemandWindow
emptyWindow length' = DemandWindow length' Seq.empty

-- | Appends one demand quantity and retains only the newest configured observations
-- (Definition 6.4.1).
pushDemand :: Quantity -> DemandWindow -> DemandWindow
pushDemand quantity (DemandWindow length' samples) =
  DemandWindow length' (Seq.drop excess (samples |> quantity))
  where excess = max 0 (Seq.length samples + 1 - unWindowLength length')

-- | Appends the current demand to the retained history and keeps the newest configured samples
-- (Definition 6.4.1).
withCurrent :: Quantity -> DemandWindow -> DemandWindow
withCurrent = pushDemand

-- | Selects population or sample variance normalization (Definition 6.4.2).
data Denominator
  = Population  -- ^ Divide variance by the available population size (Definition 6.4.2).
  | Sample      -- ^ Divide variance by one fewer than the available sample size (Definition 6.4.2).
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Selects whether incomplete demand windows are rejected or estimated from available samples
-- (Definition 6.4.2).
data PartialWindow
  = RequireFull   -- ^ Withhold an estimate until the demand window is full (Definition 6.4.2).
  | UseAvailable  -- ^ Estimate from all currently available observations (Definition 6.4.2).
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Combines variance denominator and incomplete-window policy for demand estimation
-- (Definition 6.4.2).
data SdEstimator = SdEstimator
  { sdDenominator :: !Denominator -- ^ Population or sample divisor (Definition 6.4.2).
  , sdPartial     :: !PartialWindow -- ^ Rule for incomplete demand windows (Definition 6.4.2).
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Returns demand standard deviation, or Nothing when the estimator lacks valid samples
-- (Definition 6.4.2).
demandSd :: SdEstimator -> DemandWindow -> Maybe Quantity
demandSd estimator window
  | null values = Nothing
  | sdPartial estimator == RequireFull && length values < unWindowLength (dwLength window) = Nothing
  | denominator <= 0 = Nothing
  | otherwise = Just (sqrt (sum [(x - mean) ^ (2 :: Int) | x <- values] / denominator))
  where
    -- Retained samples define both the current mean and variance window.
    values = toList (dwSamples window)
    count = fromIntegral (length values)
    mean = sum values / count

    -- The configured estimator determines whether variance uses n or n - 1.
    denominator = case sdDenominator estimator of Population -> count; Sample -> count - 1

-- | Returns mean demand, or Nothing when the configured partial-window policy lacks samples
-- (Definition 6.4.1).
demandMean :: SdEstimator -> DemandWindow -> Maybe Quantity
demandMean estimator window
  | null values = Nothing
  | sdPartial estimator == RequireFull && length values < unWindowLength (dwLength window) = Nothing
  | otherwise = Just (sum values / fromIntegral (length values))
  where
    values = toList (dwSamples window)

------------------------------------------------------------------
-- * Forecasts and plans
------------------------------------------------------------------

-- | Values of a computed demand forecast, with 'Nothing' deviation denoting warm-up. A forecast
-- exists only once computed: the model derives it after sales and passes it to later stages as
-- their environment, so no blank or uncomputed forecast value is representable.
data ForecastValues = ForecastValues
  { fcSamples     :: !Int              -- ^ Number of samples used (Definition 6.4.1).
  , -- | Standard deviation, or Nothing while pending (Definition 6.4.1).
    fcSd          :: !(Maybe Quantity)
  , fcMean        :: !Quantity         -- ^ Mean of available demand samples (Definition 6.4.1).
  , fcSafetyStock :: !Quantity         -- ^ Safety stock SS (Definition 6.4.2).
  , fcTargetStock :: !Quantity         -- ^ Target stock AS = SS + Pi * mean (Definition 6.4.2).
  }
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | The safety factor and protection periods of a product or material stock
-- (Definitions 6.4.2 and 6.4.7, Remark 6.4.4).
data SafetyBasis = SafetyBasis
  { sbFactor  :: !SafetyFactor      -- ^ Z (product) or Zm (material).
  , sbPeriods :: !ProtectionPeriods -- ^ Pi: finite positive covered period count.
  }
  deriving stock (Eq, Show)

-- | Computes safety factor times deviation times the square root of the protection periods
-- (Definition 6.4.2, Remark 6.4.4).
--
-- > SS_i(t) = Z_i * sigma_d,i(t) * sqrt Pi
safetyStock :: SafetyBasis -> Quantity -> Quantity
safetyStock basis deviation =
  sbFactor basis * deviation * sqrt (unProtectionPeriods (sbPeriods basis))

-- | Adds safety stock and covered mean demand to form target stock AS
-- (Definition 6.4.2, Remark 6.4.4).
--
-- > AS_i(t) = SS_i(t) + Pi * mean_d,i(t)
targetStock :: SafetyBasis -> Quantity -> Quantity -> Quantity
targetStock basis safety mean = safety + unProtectionPeriods (sbPeriods basis) * mean

-- | Computes target material inventory from coverage, safety basis, and plan/gross-demand
-- forecast
-- (Definitions 6.4.7 and 6.15.7, Remark 6.4.4). Pending deviation is zero in the same formula
-- and evaluation order. For self inputs, pass coverage 1 when the own good stays in Products.
-- With SelfInputInMaterials, pass the configured material coverage
-- (Definition 6.17.2 (vi)).
--
-- > AM_ji(t) = Zm_i * c_ji * sigma_P,i(t) * sqrt Pi + ((Pi - 1) + zeta) * c_ji * mean_P,i(t)
materialTarget :: CoveragePeriods
               -> SafetyBasis
               -> ForecastValues
               -> InputCoefficient
               -> Quantity
materialTarget coverage basis forecast coeff =
  safety + ((unProtectionPeriods (sbPeriods basis) - 1) + coverage) * coeff * fcMean forecast
  where
    -- Zm_i c_ji sigma_P,i sqrt Pi, with a zero deviation during warm-up.
    safety :: Quantity
    safety = sbFactor basis * coeff * deviation * sqrt (unProtectionPeriods (sbPeriods basis))

    -- sigma_P,i(t): forecast deviation, or zero while samples are insufficient.
    deviation :: Quantity
    deviation = fromMaybe 0 (fcSd forecast)

-- | Converts a forecast of demand for net output into one of gross output by dividing the mean,
-- deviation, safety stock, and target stock by @1 - a_i@ (Definition 6.15.4 (ii)). The sample
-- count is unchanged. The argument is the self-input coefficient a_i = c_ii. Precondition:
-- @0 <= a_i < 1@, as the planning boundary validates.
--
-- > gamma_i(t) = mu_i(t) / (1 - a_i)
grossForecast :: InputCoefficient -> ForecastValues -> ForecastValues
grossForecast coefficient forecast = forecast
  { fcSd          = fmap (/ (1 - coefficient)) (fcSd forecast)
  , fcMean        = fcMean forecast / (1 - coefficient)
  , fcSafetyStock = fcSafetyStock forecast / (1 - coefficient)
  , fcTargetStock = fcTargetStock forecast / (1 - coefficient) }

------------------------------------------------------------------
-- * Inventory policies
------------------------------------------------------------------

-- | Own-product inventory position (Definitions 6.4.3--6.4.6 and 6.15.3). Planning supplies
-- post-sales values; ordering supplies a new reading after production through 'orPlan'.
data PlanInputs = PlanInputs
  { piShort     :: !Quantity -- ^ Shortage at the planning or ordering reading time.
  , piStock     :: !Quantity -- ^ Stock for planning and orders (Definitions 6.4.4 and 6.4.6).
  , piTarget    :: !Quantity -- ^ AS for planning and orders (Definitions 6.4.4 and 6.4.6).
  , piFloor     :: !Quantity -- ^ F_i: exogenous plan floor; 0 plans without one (Definition 6.4.8).
  , -- | mu_i: mean new demand for net output over the window before this term
    -- (Definition 6.15.2).
    piMean      :: !Quantity
  , -- | a_i = c_ii: own-good input per unit of output, 0 without self input (Definition 6.15.3).
    piSelfInput :: !InputCoefficient
  }

-- | Own-product position read after production for ordering
-- (Definitions 6.4.5--6.4.6 and 6.15.4), distinct from the post-sales values used for planning.
data OrderPosition = OrderPosition
  { orPlan        :: !PlanInputs -- ^ Short, Stock, AS, F, mu, and a read after production.
  , orProduced    :: !Quantity   -- ^ Prod_i(t): current production flow.
  , -- | Plan_i(t) from the post-sales view, reused after production
    -- (Definition 6.15.4 (iii)).
    orDerivedPlan :: !Quantity
  }

-- | Material values specific to one ordering route (Definitions 6.4.5--6.4.7 and 6.15.4).
data RouteMaterial = RouteMaterial
  { rmCoeff       :: !InputCoefficient -- ^ c_gi: material units per output unit.
  , -- | M_gi: signed balance. On the self route it is zero under 'SelfOrderGross' and the
    -- RawMaterials balance of the own good under 'SelfOrderMaterial' (Definition 6.17.2 (vi)).
    rmMaterial    :: !Quantity
  , rmTarget      :: !Quantity         -- ^ AM_gi: target material stock.
  , -- | O^out_gi: open quantity of every Material cohort on the route after production, before
    -- new orders (Definition 6.15.4 (iii)). On the self route it is the open quantity of the
    -- self material orders; Capital cohorts of the same pair are left out.
    rmOutstanding :: !Quantity
  }

-- | Whether a policy issues self material orders, and where the self input they deliver is held
-- (Definitions 6.4.6, 6.17.1 and 6.17.2). Self orders subtract outstanding orders, as every other
-- route does. A model reads the two consequences through 'issuesSelfOrders' and 'selfInputStock',
-- not by comparing constructors, so a new constructor stops the build where it is not handled.
data SelfOrder
  = NoSelfOrder
    -- ^ Issues no self orders and draws self input from the Products balance.
  | SelfOrderGross
    -- ^ Self orders without subtracting M_ii, which is the stock of the agent's own product; self
    -- input leaves the Products balance (Definition 6.4.6).
  | SelfOrderMaterial
    -- ^ Self orders are delivered into RawMaterials, self input leaves RawMaterials, and the self
    -- order subtracts that balance as every other route does (Definition 6.17.2).
  deriving stock (Eq, Show)

-- | Whether the policy issues self material orders (Definitions 6.4.6 and 6.17.2 (vi)).
issuesSelfOrders :: SelfOrder -> Bool
issuesSelfOrders self = case self of
  NoSelfOrder       -> False
  SelfOrderGross    -> True
  SelfOrderMaterial -> True

-- | Where the sector holds its own good for its own input under the policy (Definition 6.17.1):
-- RawMaterials only under 'SelfOrderMaterial'. The model resolves it once at construction and
-- passes it to the recipe and the material readouts.
selfInputStock :: SelfOrder -> SelfInputStock
selfInputStock self = case self of
  NoSelfOrder       -> SelfInputInProducts
  SelfOrderGross    -> SelfInputInProducts
  SelfOrderMaterial -> SelfInputInMaterials

-- | The demand history a policy's forecast reads (Definitions 6.4.1 and 6.15.2). The model keeps
-- one window and fills it with the history the policy names.
data DemandHistory
  = PresentedDemand -- ^ Sales plus the backlog after sales, this term included (Definition 6.4.1).
  | NewDemand       -- ^ Cohorts due exactly this term, read before sales (Definition 6.15.2).
  deriving stock (Eq, Show)

-- | Candidate suppliers required by a reorder callback. 'PositiveInputs' promises that
-- @reorder position route <= 0@ when Order supplies a zero coefficient, a non-negative
-- material balance, and the zero-coefficient 'materialTarget'. Other inputs must be finite.
-- The model also checks the recipe before omitting suppliers.
-- Laws: both standard policies satisfy this relation with exact comparison of the returned
-- Double; test-side lawsPositiveInputs generates the Order inputs under these preconditions.
data OrderSupport
  = PositiveInputs -- ^ Zero-coefficient suppliers need no order under the stated preconditions.
  | AnySupplier    -- ^ Any domestic supplier may receive an order, regardless of its coefficient.
  deriving stock (Eq, Show)

-- | Pair of non-negative production-plan and reorder functions
-- (Definitions 6.4.3--6.4.6). A policy declaring 'SelfOrderGross' must make 'reorder' return
-- @max 0 (rest * c + AM - O^out)@ when @rmMaterial = 0@ (Definition 6.4.6). A policy declaring
-- 'SelfOrderMaterial' must plan without the factor @1 / (1 - c_ii)@ and reorder the self route
-- with the formula of every other route (Definition 6.17.2 (iv)-(vi)).
data InventoryPolicy = InventoryPolicy
  { -- | Computes non-negative gross output (Definitions 6.4.3--6.4.4; Law 6.4.1).
    planQuantity  :: PlanInputs -> Quantity
  , -- | Computes non-negative material orders (Definitions 6.4.5--6.4.6; Law 6.4.2).
    reorder       :: OrderPosition -> RouteMaterial -> Quantity
  , selfOrder     :: !SelfOrder -- ^ Self material ordering route (Definition 6.4.6).
  , orderSupport  :: !OrderSupport -- ^ Candidate suppliers required by the reorder callback.
  , -- | The demand history the model's forecast reads for this policy (Definition 6.15.2).
    demandHistory :: !DemandHistory
  }

