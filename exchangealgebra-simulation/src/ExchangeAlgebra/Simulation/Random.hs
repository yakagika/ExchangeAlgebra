-- | Random generators a model uses by name: the label of a named draw
-- ('ExchangeAlgebra.Simulation.Context.draw'), the generator of one stream of the input boundary
-- ('setupGenerator'), and the named generator from a generator the model already holds
-- ('labelledGenerator', for the shared update, which receives the generator of its coordinate).
--
-- Layer: generic foundation. The definitions, and the derivation's helpers the evaluator and the
-- tests use, are in "ExchangeAlgebra.Simulation.Random.Internal"; this module re-exports the
-- model's entrance. "ExchangeAlgebra.Simulation.Context", "ExchangeAlgebra.Simulation.Model", and a
-- model's input boundary import it.
--
-- Reading order: 'Label', then 'setupGenerator' and 'labelledGenerator'.
module ExchangeAlgebra.Simulation.Random
  ( -- * Names and seeds
    Label
  , Seed
  , Stream
    -- * Named generators
  , setupGenerator
  , labelledGenerator
  ) where

import ExchangeAlgebra.Simulation.Random.Internal ( Label
                                , Seed
                                , Stream
                                , labelledGenerator
                                , setupGenerator )
