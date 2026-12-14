{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeSynonymInstances #-}

-- | The template's axes and quantity names: sectors, goods, owners, the debit-credit account base
-- with its ExchangeAlgebra and ledger-partition instances (Definition 3.2), and the names
-- of physical and monetary quantities in a fixed-price input-output model
-- (Definitions 1.3, 6.3.1, 6.4.4, 6.5.1, 6.9.6, and 6.15.7). A model on the template keys its
-- agents by t'SectorId' and posts on 'AccountBase'.
--
-- Layer: template (fixed-price input-output). This module defines the quantity
-- names, axes, and their instances over the generic core and ExchangeAlgebra.
-- This module defines the 'AccountBase' instances because their heads name t'Good' and t'Owner',
-- avoiding orphan instances.
--
-- Reading order: the quantity names, then the identifiers, then the account base.
module ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  ( -- * Quantity names
    Quantity
  , QuantityFloor
  , aboveFloor
  , finiteNonNegative
  , Price
  , InputCoefficient
  , SafetyFactor
  , ProtectionPeriods
  , ProtectionPeriodsError(..)
  , mkProtectionPeriods
  , unProtectionPeriods
  , nextTermProtection
  , CoveragePeriods
    -- * Identifiers
  , SectorId(..)
  , isNegativeSector
  , validateSectorIdentifier
  , Good(..)
  , isNegativeGood
  , validateGoodIdentifier
  , Owner(..)
    -- * Account base
  , Unit
  , AccountKey
  , AccountBase
    -- * Contract use
  , Purpose(..)
  , PurposeAxis(..)
  ) where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra.Base ( BaseClass
                                    , CountUnit
                                    , Element(..)
                                    , HatBase((:<)) )
import ExchangeAlgebra.Accounting.Account (AccountTitles)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))

import ExchangeAlgebra.Simulation.Ledger.Indexed (Partition(..))
import ExchangeAlgebra.Simulation.Types (IdentifierError(..))

------------------------------------------------------------------
-- * Quantity names
------------------------------------------------------------------

-- | Amount-denominated physical flow or stock quantity (Definition 1.3).
type Quantity          = Double

-- | Smallest quantity theta >= 0 that a model transacts; 0 disables the floor
-- (Definition 6.9.6).
type QuantityFloor     = Quantity

-- | Returns a decided quantity unchanged, or 0 when it lies below the floor, so that the whole
-- transaction of a negligible quantity is never posted (Definition 6.9.6).
-- Precondition: both arguments are finite and the floor is non-negative; model construction
-- validates the floor, and the stages pass finite decided quantities.
aboveFloor :: QuantityFloor -> Quantity -> Quantity
aboveFloor floorQuantity quantity
  | quantity < floorQuantity = 0
  | otherwise                = quantity

-- | Whether a value is finite and non-negative. NaN and both infinities fail; both signed
-- zeros and positive subnormal values pass. Shared input-domain predicate; pure and total.
finiteNonNegative :: Double -> Bool
finiteNonNegative value = not (isNaN value || isInfinite value) && value >= 0

-- | Dollar paid per Amount unit of a good (Definition 6.5.1).
type Price             = Double

-- | Amount of an input good required per Amount of sector output (Definition 6.3.1).
type InputCoefficient  = Double

-- | Dimensionless multiplier applied to forecast standard deviation (Definition 6.4.4).
type SafetyFactor      = Double

-- | Finite positive period count Pi covered by product and material stocks (Remark 6.4.4).
-- The constructor is not exported and the type has no 'Generic' instance.
newtype ProtectionPeriods = ProtectionPeriods Double
  deriving stock (Eq, Ord, Show)

-- | Rejected protection period count, retaining the invalid input (Remark 6.4.4).
data ProtectionPeriodsError = ProtectionPeriodsNotFinitePositive Double
  -- ^ The count is zero, negative, NaN, or infinite.
  deriving stock (Eq, Show)

-- | Rejects zero, negative, NaN, or infinite period counts at construction (Remark 6.4.4).
mkProtectionPeriods :: Double -> Either ProtectionPeriodsError ProtectionPeriods
mkProtectionPeriods periods
  | not (isNaN periods || isInfinite periods) && periods > 0 = Right (ProtectionPeriods periods)
  | otherwise                                                =
      Left (ProtectionPeriodsNotFinitePositive periods)

-- | Returns the finite positive covered period count (Remark 6.4.4).
unProtectionPeriods :: ProtectionPeriods -> Double
unProtectionPeriods (ProtectionPeriods periods) = periods

-- | Next-term fulfillment (L = 1) and ordering every term (T = 1) cover
-- Pi = L + T - 1 = 1, valid by construction (Remark 6.4.4).
nextTermProtection :: ProtectionPeriods
nextTermProtection = ProtectionPeriods 1

-- | Terms of mean material use a target material stock covers, zeta: finite and at least 1, and
-- 1 is the original target (Definition 6.15.7).
type CoveragePeriods   = Double

------------------------------------------------------------------
-- * Identifiers
------------------------------------------------------------------

-- | Stable integer identity of a producing sector and product owner (Definition 6.9).
newtype SectorId = SectorId Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Reports whether the underlying sector number is negative.
isNegativeSector :: SectorId -> Bool
isNegativeSector (SectorId number) = number < 0

-- | Rejects a negative concrete SectorId at the input boundary, retaining the rejected identifier.
validateSectorIdentifier :: SectorId -> Either (IdentifierError SectorId) ()
validateSectorIdentifier value
  | isNegativeSector value = Left (NegativeIdentifier value)
  | otherwise              = Right ()

-- | Stable integer identity of a physical good measured in Amount (Definition 6.9).
newtype Good = Good Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Reports whether the underlying good number is negative.
isNegativeGood :: Good -> Bool
isNegativeGood (Good number) = number < 0

-- | Rejects a negative concrete Good at the input boundary, retaining the rejected identifier.
validateGoodIdentifier :: Good -> Either (IdentifierError Good) ()
validateGoodIdentifier value
  | isNegativeGood value = Left (NegativeIdentifier value)
  | otherwise            = Right ()

-- | Stable integer identity of an account owner (Definition 3.2).
newtype Owner = Owner Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Supplies minus one as the ExchangeAlgebra wildcard sector identity (Definition 3.2).
instance Element SectorId where wildcard = SectorId (-1)

-- | Supplies minus one as the ExchangeAlgebra wildcard good identity (Definition 3.2).
instance Element Good where wildcard = Good (-1)

-- | Supplies minus one as the ExchangeAlgebra wildcard owner identity (Definition 3.2).
instance Element Owner where wildcard = Owner (-1)

-- | Declares SectorId as an ExchangeAlgebra base axis (Definition 3.2).
instance BaseClass SectorId

-- | Declares Good as an ExchangeAlgebra base axis (Definition 3.2).
instance BaseClass Good

-- | Declares Owner as an ExchangeAlgebra base axis (Definition 3.2).
instance BaseClass Owner

------------------------------------------------------------------
-- * Account base
------------------------------------------------------------------

-- | ExchangeAlgebra CountUnit distinguishing Amount balances from Dollar balances (Definition 3.2).
type Unit = CountUnit

-- | Account title, good, owner, and unit coordinates below the debit-credit hat (Definition 3.2).
type AccountKey = (AccountTitles, Good, Owner, Unit)

-- | Debit-credit accounting base used by the ExchangeAlgebra.Simulation ledger (Definition 3.2).
type AccountBase = HatBase AccountKey

-- | Decomposes accounting bases for ExchangeAlgebra wildcard selection by each axis
-- (Definition 3.2).
instance ExBaseClass AccountBase where
  getAccountTitle (_ :< (a, _, _, _)) = a
  setAccountTitle (h :< (_, g, o, u)) a = h :< (a, g, o, u)

-- | Groups accounting bases by their owner; each owner is its own group (laws IX-3 and IX-10 of
-- "ExchangeAlgebra.Simulation.Ledger.Indexed").
instance Partition AccountBase where
  type PartKey AccountBase = Owner
  partKey _ (_, _, owner, _) = owner
  type Group AccountBase = Owner
  groupOf _ = id

------------------------------------------------------------------
-- * Contract use
------------------------------------------------------------------

-- | Distinguishes material demand from capital investment in a contract cohort (Definition 6.13.2).
data Purpose
  = -- | Pattern-only wildcard that concrete contract keys must not contain (Definition 6.13.2).
    AnyPurpose
  | Material    -- ^ Intermediate-input or final-demand contract (Definition 6.13.2).
  | Capital     -- ^ Capital-goods investment contract (Definition 6.13.2).
  deriving stock (Eq, Ord, Show, Generic, Enum, Bounded)
  deriving anyclass (Hashable, Binary, NFData)

-- | Uses AnyPurpose as the ExchangeAlgebra wildcard for purpose-axis selection (Definition 6.13.2).
instance Element Purpose where wildcard = AnyPurpose

-- | Declares Purpose as an ExchangeAlgebra contract-key axis (Definition 6.13.2).
instance BaseClass Purpose

-- | Economic uses of the contracted good (Definition 6.13.2). A model may classify several
-- uses as capital formation. The wildcard must satisfy @not (isCapital wildcard)@.
class Element p => PurposeAxis p where
  -- | Whether the customer receives the good as equipment and counts open orders as capital.
  isCapital :: p -> Bool

-- | Only capital orders deliver equipment under the template's default vocabulary.
instance PurposeAxis Purpose where
  isCapital = (== Capital)
