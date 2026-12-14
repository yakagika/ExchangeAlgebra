module StreamMix where

import ExchangeAlgebra.Journal (Journal, HatBase, CountUnit)
import qualified ExchangeAlgebra.Algebra.Stream as AStream
import qualified ExchangeAlgebra.Journal.Stream as JStream

mixed :: [Journal Int Double (HatBase CountUnit)] -> Double
mixed xs = JStream.sigma xs id AStream.norm
