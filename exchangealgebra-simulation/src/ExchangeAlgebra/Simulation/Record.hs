-- | Public field lifecycle interface for higher-kinded agent records.
-- The evaluator owns record traversal in "ExchangeAlgebra.Simulation.Record.Internal". Model
-- authors use "ExchangeAlgebra.Simulation.Context" to construct rules; the constructors of 'Rule'
-- are hidden here. The types and laws re-exported from the internal module are part of this public
-- interface.
module ExchangeAlgebra.Simulation.Record
  ( -- * Lifecycle rules and record specification
    Keep(..)
  , Rule
  , Val
  , RuleT
  , HK
  , TermField(..)
  , computed
    -- * Generic record traversal
  , AgentRecord
  , SubRecord
  ) where

import ExchangeAlgebra.Simulation.Record.Internal
