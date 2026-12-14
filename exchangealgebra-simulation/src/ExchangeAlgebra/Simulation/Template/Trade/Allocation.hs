{-# LANGUAGE ScopedTypeVariables #-}

-- | Supply-allocation policies and the template's three standard values, 'unbounded',
-- 'proportional', and 'priorityProportional'. This fixed-price input-output template layer uses
-- quantities from "ExchangeAlgebra.Simulation.Template.Vocabulary.Axes" and is selected by models
-- on the template. Definitions 6.2.1 and 6.15.6 and Laws 6.2.1 and 6.15.1 give the policy contract.
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.Trade.Allocation
  ( Allocation(..)
  , unbounded
  , proportional
  , priorityProportional
  ) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map

import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Quantity)

-- | Policy mapping available supply and customer orders to fulfilments
-- (Definition 6.2.1).
--
-- Supply and each order must be non-negative, finite, and at most @2^500@. Proportional
-- policies then have finite intermediate products bounded by @2^1000@. Outside this domain
-- the supply ceiling is not guaranteed; this is a caller contract, not a runtime check.
-- Within it, the proportional policies count a positive amount below @2^-511@ as 0, so every
-- amount they divide or multiply is 0 or at least @2^-511@.
data Allocation k = Allocation
  { -- | Maps customer demands to fulfilled quantities for a supplied amount
    -- (Definition 6.2.1; Law 6.2.1).
    allocate :: Quantity -> Map k Quantity -> Map k Quantity }

-- | Allocates every non-negative order in full without a supply ceiling
-- (Definition 6.2.1; Law 6.2.1).
--
-- > X_ij(t) = O_ij(t)
unbounded :: Ord k => Allocation k
unbounded = Allocation (\_ -> id)

-- | Allocates scarce supply in proportion to each customer's order
-- (Instance 6.2.2).
--
-- > X_ij(t) = min (O_ij(t)) (Stock_i(t) * O_ij(t) / sum_k O_ik(t))
--
-- (Definition 6.2.1).
--
-- Inputs follow the domain contract of t'Allocation'.
proportional :: Ord k => Allocation k
proportional = Allocation allocateProportionally

-- | Allocates supply proportionally within the first group, the keys the predicate selects, and
-- the remainder proportionally within the second group, the other keys (Definition 6.15.6;
-- Law 6.15.1). The predicate is the policy's parameter, not part of its identity: a model closes
-- it over the set it was resolved from.
--
-- > X_k  = min (O_k) (s  * O_k / sum_{k' in G_1} O_k')   for k in G_1
-- > s'   = max 0 (s - sum_{k in G_1} X_k)
-- > X_k  = min (O_k) (s' * O_k / sum_{k' in G_2} O_k')   for k in G_2
--
-- In ideal arithmetic @s' >= 0@; the @max 0@ only keeps a rounding residue from making a
-- second-group fulfilment negative. The remainder @s'@ is the second group's supply, so a
-- remainder below @2^-511@ counts as 0 like any other supply.
--
-- Inputs follow the domain contract of t'Allocation'.
priorityProportional :: forall k. Ord k => (k -> Bool) -> Allocation k
priorityProportional inFirst = Allocation allocateByPriority
  where
    allocateByPriority :: Quantity -> Map k Quantity -> Map k Quantity
    allocateByPriority supply orders = Map.union firstFilled secondFilled
      where
        -- G_1 and G_2: the selected keys and the rest, a partition of the orders.
        firstGroup, secondGroup :: Map k Quantity
        (firstGroup, secondGroup) = Map.partitionWithKey (\key _ -> inFirst key) orders

        -- X_k of G_1 from the whole supply s.
        firstFilled :: Map k Quantity
        firstFilled = allocateProportionally supply firstGroup

        -- s': the supply G_1 left, shared within G_2.
        remainder :: Quantity
        remainder = max 0 (supply - sum (Map.elems firstFilled))

        -- X_k of G_2 from the remainder s'.
        secondFilled :: Map k Quantity
        secondFilled = allocateProportionally remainder secondGroup

-- | The smallest positive amount the proportional policies distinguish from 0, @2^-511@.
-- Two operands at least this large have a normal product (at least @2^-1022@), and the
-- absolute rounding error of a subnormal share stays within one unit roundoff of the
-- product of two such operands (Definition 6.2.1).
negligibleBelow :: Quantity
negligibleBelow = 2 ^^ (-511 :: Int)

-- | Every customer receives the same supply-to-demand proportion, capped by its order; a group
-- whose orders sum to 0 receives 0 (Definition 6.2.1).
--
-- A supply or order below 'negligibleBelow' counts as 0: this defines the policy's domain
-- as @{0} ∪ [2^-511, 2^500]@, it is not a fallback for an invalid input. Every key stays in
-- the result, and a key whose order counts as 0 receives 0.
--
-- Inputs follow the domain contract of t'Allocation'.
allocateProportionally :: forall key. Ord key => Quantity -> Map key Quantity -> Map key Quantity
allocateProportionally supply orders
  | total == 0 = Map.map (const 0) counted
  | otherwise  = Map.map (\order -> min order (available * order / total)) counted
  where
    -- The supply and orders with amounts below 'negligibleBelow' counted as 0.
    available :: Quantity
    available = countedAmount supply

    counted :: Map key Quantity
    counted = Map.map countedAmount orders

    -- Total demand is the denominator shared by every customer's proportional share.
    total :: Quantity
    total = sum (Map.elems counted)

-- | An amount below 'negligibleBelow' counted as 0; other amounts unchanged.
countedAmount :: Quantity -> Quantity
countedAmount amount
  | amount < negligibleBelow = 0
  | otherwise                = amount
