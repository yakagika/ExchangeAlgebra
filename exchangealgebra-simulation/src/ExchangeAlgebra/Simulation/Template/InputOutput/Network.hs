{-# LANGUAGE DerivingStrategies #-}

-- | Validates trade-network support for production coefficients using a caller-supplied supplier
-- resolution. Read 'mkNetworkWithSuppliers' first; 'mkNetworkWithCoefficients' specializes it to
-- domestic producers. This fixed-price input-output template layer combines ExchangeAlgebra
-- networks with "ExchangeAlgebra.Simulation.Template.InputOutput.Technology" for model validation
-- (Definition 6.8.1 and Law 6.8.1).
--
-- Layer: template (fixed-price input-output).
module ExchangeAlgebra.Simulation.Template.InputOutput.Network
  ( -- * Network support
    TradeNetwork
  , mkNetworkWithSuppliers
  , mkNetworkWithCoefficients
    -- * Errors
  , NetworkError(..)
  ) where

import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set

import ExchangeAlgebra.Simulation.Network (TradeNetwork, suppliersOf)

import ExchangeAlgebra.Simulation.Template.InputOutput.Technology (Coefficients(..))
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (ProductMap, producersOf)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Reports a production coefficient that the trade network does not support
-- (Definition 6.8.1).
data NetworkError
  = -- | Nonzero coefficient lacks a network edge (Definition 6.8.1).
    SupportOutsideNetwork Good SectorId
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Network support
------------------------------------------------------------------

-- | Validates that the trade network supports every nonzero production coefficient, given the
-- suppliers of each good (Definition 6.8.1). The library does not know where a good comes from: the
-- model passes the resolution (domestic producers, or an outside supplier for an imported good).
-- Self input needs no edge; otherwise at least one supplier of the good must supply the customer.
mkNetworkWithSuppliers :: TradeNetwork SectorId
                       -> Coefficients
                       -> (Good -> Set SectorId)
                       -> Either NetworkError (TradeNetwork SectorId, Coefficients)
mkNetworkWithSuppliers network coefficients@(Coefficients table) suppliersOfGood =
  case unsupported of
    []                 -> Right (network, coefficients)
    (good, customer):_ -> Left (SupportOutsideNetwork good customer)
  where
    -- Report positive coefficient pairs lacking self supply or any supplier edge.
    unsupported =
      [ (good, customer)
      | ((good, customer), value) <- Map.toAscList table
      , value > 0
      , let candidates = suppliersOfGood good
      , customer `Set.notMember` candidates
      , let suppliers = suppliersOf network customer
      , not (any (`elem` suppliers) candidates)
      ]

-- | Validates that the trade network supports every nonzero production coefficient against the
-- domestic producers of the product map (Definition 6.8.1). This specializes
-- 'mkNetworkWithSuppliers' with 'producersOf' as the supplier resolution.
-- 'TradeNetwork' has a private constructor and its smart constructors preserve the no-self-loop
-- invariant (see the module header of "ExchangeAlgebra.Simulation.Network").
mkNetworkWithCoefficients :: TradeNetwork SectorId
                          -> Coefficients
                          -> ProductMap
                          -> Either NetworkError (TradeNetwork SectorId, Coefficients)
mkNetworkWithCoefficients network coefficients products =
  mkNetworkWithSuppliers network coefficients (producersOf products)
