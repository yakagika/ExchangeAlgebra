{-# LANGUAGE CPP #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Production coefficients, unit technologies, capacity, and named technology policies with the
-- template's two standard values. This fixed-price input-output template layer uses template axes
-- and journals and is consumed by model production stages. Read t'Coefficients' first, then
-- t'Technology' and 'produce', then 'Capacity' and 'saturatingCapacity', and finish with
-- 'SelfInputStock' with 'inputTitle', then t'TechnologyPolicy' and its standard values
-- 'unconstrained' and 'leontief' over the shared 'unitRecipe'. Definitions 6.3.1--6.3.3 and
-- 6.17.2 and Laws 6.3.1--6.3.2 define the contracts.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.InputOutput.Technology
  ( -- * Production coefficients
    Coefficients(..)
  , mkCoefficients
  , coefficient
  , withoutInputs
  , inputsOf
    -- * Unit technology
  , Technology(..)
  , produce
    -- * Capacity
  , Capacity(..)
  , InputRequirement
  , mkInputRequirement
  , inputRequirements
  , requirementGood
  , requirementCoefficient
  , InputStock
  , inputStock
  , stockGood
  , stockCoefficient
  , stockMaterial
  , inputCapacity
  , saturatingCapacity
  , tighterCapacity
    -- * Technology policies
  , AccountJournal
  , SelfInputStock(..)
  , inputTitle
  , TechnologyPolicy(..)
  , unitRecipe
  , unconstrained
  , leontief
    -- * Errors
  , TechnologyError(..)
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Control.DeepSeq (NFData(..))
import Data.Binary (Binary)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import GHC.Generics (Generic)

import ExchangeAlgebra.Algebra.Base (CountUnit(..), HatBase, HatBaseClass(BasePart))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Journal (Journal)
import ExchangeAlgebra.Algebra.Posting ( PostSide(..)
                                       , PostedError
                                       , Posting
                                       , entry
                                       , posted)

import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.Vocabulary.Keys ( AccountAxes
                                , Party
                                , at
                                , partySector )

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Reports negative, duplicate, or non-finite input coefficients (Definition 6.3.1).
data TechnologyError
  = -- | Input coefficient is below zero (Definition 6.3.1).
    NegativeCoefficient Good SectorId InputCoefficient
  | -- | Sparse coefficient coordinates repeat (Definition 6.3.1).
    DuplicateCoefficient Good SectorId
  | -- | Input coefficient is NaN or infinite (Definition 6.3.1).
    NotFiniteCoefficient Good SectorId
  | -- | An input requirement's coefficient is at or below zero (Definition 6.3.2).
    NonPositiveRequirement Good SectorId InputCoefficient
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Production coefficients
------------------------------------------------------------------

-- | Validated sparse matrix of input Amount per output Amount by good and sector
-- (Definition 6.3.1).
newtype Coefficients = Coefficients (Map (Good, SectorId) InputCoefficient)
  deriving stock (Eq, Show, Generic)
  deriving anyclass (Binary, NFData)

-- | Rejects negative, duplicate, or non-finite technology coefficients (Definition 6.3.1).
mkCoefficients :: [(Good, SectorId, InputCoefficient)] -> Either TechnologyError Coefficients
mkCoefficients = fmap (Coefficients . snd) . foldl' step (Right (Map.empty, Map.empty))
  where
    step :: Either TechnologyError
              (Map (Good, SectorId) (), Map (Good, SectorId) InputCoefficient)
         -> (Good, SectorId, InputCoefficient)
         -> Either TechnologyError
              (Map (Good, SectorId) (), Map (Good, SectorId) InputCoefficient)
    step acc (good, sector, value) = do
      (seen, result) <- acc
      validate seen result
      where
        validate :: Map (Good, SectorId) ()
                 -> Map (Good, SectorId) InputCoefficient
                 -> Either TechnologyError
                      (Map (Good, SectorId) (), Map (Good, SectorId) InputCoefficient)
        validate seen result
          | isNaN value || isInfinite value = Left (NotFiniteCoefficient good sector)
          | value < 0 = Left (NegativeCoefficient good sector value)
          | Map.member (good, sector) seen = Left (DuplicateCoefficient good sector)
          | otherwise = Right
              ( Map.insert (good, sector) () seen
              , Map.insert (good, sector) value result
              )

-- | Returns a stored input coefficient, defaulting absent sparse entries to zero
-- (Definition 6.3.1).
coefficient :: Coefficients -> Good -> SectorId -> InputCoefficient
coefficient (Coefficients table) good sector = Map.findWithDefault 0 (good, sector) table

-- | The coefficients without the inputs of the given goods, for every sector
-- (Definition 6.18.1 (i)). Pass the set of service goods to exclude their coefficients from
-- material requirements and capacity calculations. Dropping entries preserves the finite,
-- nonnegative coefficients that remain.
withoutInputs :: Set Good -> Coefficients -> Coefficients
withoutInputs goods (Coefficients table) =
  Coefficients (Map.filterWithKey (\(good, _) _ -> not (Set.member good goods)) table)

-- | Returns only positive input requirements of one producing sector.
inputsOf :: Coefficients -> SectorId -> Map Good InputCoefficient
inputsOf (Coefficients table) sector = Map.fromAscList
  [ (good, value)
  | ((good, customer), value) <- Map.toAscList table
  , customer == sector
  , value > 0 ]

------------------------------------------------------------------
-- * Unit technology
------------------------------------------------------------------

-- | One sector's unit technology: the entries of one unit of gross output, each a side, a
-- coefficient, and a base (Definitions 6.3.2--6.3.3). The model resolves sector and good when it
-- builds this list, once at construction; 'produce' only scales it.
newtype Technology b = Technology [(PostSide, Double, BasePart b)]

-- | Compares unit entries in order, for fixtures.
deriving stock instance Eq (BasePart b) => Eq (Technology b)

-- | Renders unit entries in order, for diagnostics.
deriving stock instance Show (BasePart b) => Show (Technology b)

-- | Forces every unit entry, so a technology held by an agent key crosses sparks evaluated.
instance NFData (BasePart b) => NFData (Technology b) where
  rnf (Technology unit) = rnf unit

-- | Scales each unit entry by the quantity and checks every product separately before assembling
-- the posting; coefficients are not aggregated first, so the entry multiset is kept
-- (Definition 6.3.3).
--
-- > produce q (Technology [(s_k, c_k, b_k)]) = sum_k (c_k q) on side s_k of b_k
produce :: forall b. HatBaseClass b
        => Quantity
        -> Technology b
        -> Either PostedError (Posting Double b)
produce quantity (Technology unit) = fmap mconcat (traverse makeEntry unit)
  where
    makeEntry :: (PostSide, Double, BasePart b) -> Either PostedError (Posting Double b)
    makeEntry (side, factor, base) =
      fmap (\amount -> entry side amount base) (posted (factor * quantity))

------------------------------------------------------------------
-- * Capacity
------------------------------------------------------------------

-- | Output a sector can produce from its materials (Definition 6.3.2): a finite Amount together
-- with the input good that sets it, or no bound at all.
data Capacity
  = Finite Quantity Good -- ^ Cap gross output at the Amount; the good is the binding input.
  | Unbounded            -- ^ Permit all requested gross output (Definition 6.3.2).
  deriving stock (Eq, Show)

-- | One input requirement of a sector: an input good g with its coefficient c_gi, finite and
-- positive (Definition 6.3.2). The constructor is not exported, so every requirement passed
-- 'mkInputRequirement'; a capacity division by its coefficient needs no further check.
data InputRequirement = InputRequirement !Good !InputCoefficient
  deriving stock (Eq, Show)

-- | Forces the good and the coefficient.
instance NFData InputRequirement where
  rnf (InputRequirement good amount) = rnf good `seq` rnf amount

-- | Checks one requirement of a sector: a NaN or infinite coefficient is rejected before one at
-- or below zero (Definition 6.3.2).
mkInputRequirement :: Good
                   -> SectorId
                   -> InputCoefficient
                   -> Either TechnologyError InputRequirement
mkInputRequirement good sector amount
  | isNaN amount || isInfinite amount = Left (NotFiniteCoefficient good sector)
  | amount <= 0                       = Left (NonPositiveRequirement good sector amount)
  | otherwise                         = Right (InputRequirement good amount)

-- | The requirements of one sector in ascending good order: every coefficient of the sector that
-- is not at or below zero (Definition 6.3.2). A NaN or infinite coefficient is rejected, which
-- matters only for a table built without 'mkCoefficients'.
inputRequirements :: Coefficients -> SectorId -> Either TechnologyError [InputRequirement]
inputRequirements (Coefficients table) sector = traverse check
  [ (good, amount)
  | ((good, customer), amount) <- Map.toAscList table
  , customer == sector
  , not (amount <= 0) ]
  where
    check :: (Good, InputCoefficient) -> Either TechnologyError InputRequirement
    check (good, amount) = mkInputRequirement good
                                              sector
                                              amount

-- | The input good g of a requirement.
requirementGood :: InputRequirement -> Good
requirementGood (InputRequirement good _) = good

-- | The coefficient c_gi of a requirement: finite and positive.
requirementCoefficient :: InputRequirement -> InputCoefficient
requirementCoefficient (InputRequirement _ amount) = amount

-- | One input requirement of a sector with the finite material it holds (Definition 6.3.2). The
-- constructor is not exported; 'inputStock' pairs a checked requirement with a checked material.
data InputStock = InputStock !InputRequirement !Quantity
  deriving stock (Eq, Show)

-- | Pairs a checked requirement with the material M_gi the sector holds of its good, rejecting a
-- NaN or infinite material with its cause (Definition 6.3.2). A finite negative material is
-- accepted and counts as none in 'inputCapacity'.
inputStock :: InputRequirement -> Quantity -> Either NumericError InputStock
inputStock requirement material
  | isNaN material || isInfinite material = Left NotFinite
  | otherwise                             = Right (InputStock requirement material)

-- | Input good g.
stockGood :: InputStock -> Good
stockGood (InputStock requirement _) = requirementGood requirement

-- | c_gi: finite and positive (checked requirement).
stockCoefficient :: InputStock -> InputCoefficient
stockCoefficient (InputStock requirement _) = requirementCoefficient requirement

-- | M_gi: the finite material held by the sector, as given (possibly negative).
stockMaterial :: InputStock -> Quantity
stockMaterial (InputStock _ material) = material

-- | Output one input allows, as a saturating total division: the material
-- clipped at 0 over the coefficient. The quotient is finite or too large to represent; the
-- latter is 'Unbounded' instead of an infinite Amount.
--
-- > capacity_g = max(0, M_gi) / c_gi   if representable, else Unbounded
inputCapacity :: InputStock -> Capacity
inputCapacity stock
  | isInfinite quotient = Unbounded
  | otherwise           = Finite quotient (stockGood stock)
  where
    -- The numerator is finite and non-negative ('inputStock' admits finite materials only) and
    -- the denominator finite and positive ('mkInputRequirement'), so the quotient is never NaN;
    -- a quotient too large to represent is infinite, which is 'Unbounded'.
    quotient = max 0 (stockMaterial stock) / stockCoefficient stock

-- | Leontief capacity: the minimum of the per-input capacities, with 'Unbounded' as the identity,
-- so a sector without inputs is 'Unbounded'. Among inputs with the same
-- capacity the binding good is the one with the lowest good number.
--
-- > PV_i = min_{g : c_gi > 0} capacity_g
saturatingCapacity :: [InputStock] -> Capacity
saturatingCapacity = foldl' tighterCapacity Unbounded . map inputCapacity

-- | The smaller of two capacities, with 'Unbounded' as the identity. Between
-- equal finite bounds the binding good is the one with the lower good number, so folding it over
-- per-input capacities gives 'saturatingCapacity'. Use it to cap material capacity by the
-- capacity supported by the services received (Definition 6.18.5 (ii)).
tighterCapacity :: Capacity -> Capacity -> Capacity
tighterCapacity Unbounded later = later
tighterCapacity earlier Unbounded = earlier
tighterCapacity earlier@(Finite bound good) later@(Finite other otherGood)
  | other < bound                       = later
  | other == bound && otherGood < good = later
  | otherwise                           = earlier

------------------------------------------------------------------
-- * Technology policies
------------------------------------------------------------------

-- | Accounting journal for model events @e@ and account keys @a@. It stores 'Double' amounts
-- on debit-credit bases (Definition 3.2).
type AccountJournal e t a = Journal (KitEvent e, t) Double (HatBase a)

-- | Where a sector holds its own good for its own input (Definitions 6.3.2 and 6.17.1). The
-- model takes it from its inventory policy
-- ('ExchangeAlgebra.Simulation.Template.Trade.Inventory.selfInputStock') once at construction and
-- passes the same value to the recipe and to every material readout, so the account production uses
-- and the account the readouts read cannot disagree.
data SelfInputStock
  = SelfInputInProducts  -- ^ Self input leaves the Products balance (Definition 6.3.2).
  | SelfInputInMaterials -- ^ Self input is held in RawMaterials (Definition 6.17.2).
  deriving stock (Eq, Show, Generic)
  deriving anyclass (NFData)

-- | The account title sector @i@ with own good @g_i@ holds input good @g@ in: RawMaterials for a
-- good made by another sector or imported, and for the own good the account 'SelfInputStock'
-- names (Definitions 6.3.2, 6.7.1 and 6.17.2 (ii)-(iii)). The single rule the recipe, the
-- material readouts, and the producible quantity share.
--
-- > title(g, g_i) = Products       if g = g_i and SelfInputInProducts
-- >               = RawMaterials   otherwise
inputTitle :: SelfInputStock -> Good -> Good -> AccountTitles
inputTitle stock good ownGood
  | good == ownGood && stock == SelfInputInProducts = Products
  | otherwise                                       = RawMaterials

-- | Production policy with coefficients, a unit recipe, and a capacity rule
-- (Definition 6.3.2). The model builds each sector's t'Technology' from 'recipe' once at
-- construction. Policy authors must construct recipe bases from validated nonnegative model
-- identifiers.
data TechnologyPolicy a = TechnologyPolicy
  { -- | Input requirements per unit of gross output (Definitions 6.3.1--6.3.2).
    coefficients :: !Coefficients
  , -- | Unit-output entries of a sector and its own good, with the self input taken from the
    -- account 'SelfInputStock' names (Definitions 6.3.2--6.3.3 and 6.17.2 (ii)).
    recipe :: SelfInputStock -> Party a -> Good -> Technology (HatBase a)
  , -- | Capacity of a sector from its positive inputs and their materials (Definition 6.3.2).
    capacity :: [InputStock] -> Capacity }

-- | Posts output against net material consumption, omitting WorkInProcess because production
-- completes within the term (Definition 6.3.2).
--
-- The caller supplies @ownGood@ as the sector's own produced good; this premise is not checked.
-- The self input leaves the account 'inputTitle' selects (Definition 6.17.2 (ii)).
--
-- > J_i = Products(g_i,i) - c_ii title(g_i,g_i)(g_i,i)
-- >       - sum_{j/=i} c_ji RawMaterials(g_j,i) | (Production,t)
unitRecipe :: AccountAxes a
           => Coefficients
           -> SelfInputStock
           -> Party a
           -> Good
           -> Technology (HatBase a)
unitRecipe coefficients' stock party ownGood = Technology (output : inputs)
  where
    -- The debit leg records one unit of newly produced own good.
    output = (NotSide, 1, at party Products ownGood Amount)

    -- The credit legs consume each positive input in the unit recipe.
    inputs = [ (HatSide, value, at party (inputTitle stock good ownGood) good Amount)
             | (good, value) <- Map.toAscList (inputsOf coefficients' (partySector party)) ]

-- | Builds the linear technology with unbounded sector capacity (Definitions 6.3.1--6.3.3).
--
-- > Prod_i(t) = Plan_i(t)
--
-- (Instance 6.3.1).
unconstrained :: AccountAxes a => Coefficients -> TechnologyPolicy a
unconstrained coefficients' = TechnologyPolicy
  { coefficients = coefficients'
  , recipe       = unitRecipe coefficients'
  , capacity     = const Unbounded }

-- | Builds the fixed-coefficient technology with material capacity (Instance 6.3.2).
-- Capacity is the saturating minimum over the positive inputs, 'Unbounded' without inputs, and
-- binds at the lowest-numbered good on ties.
--
-- > PV_i(t) = min_{j:c_ji>0} max(0, M_ji(t)) / c_ji
-- > Prod_i(t) = min (Plan_i(t)) (PV_i(t))
--
-- (Definition 6.3.3).
leontief :: AccountAxes a => Coefficients -> TechnologyPolicy a
leontief coefficients' = TechnologyPolicy
  { coefficients = coefficients'
  , recipe       = unitRecipe coefficients'
  , capacity     = saturatingCapacity }
