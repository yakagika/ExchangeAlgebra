module Main (main) where

import qualified Simulation.NetworkSpec as Network
import qualified Simulation.MarketSpec as Market
import qualified Simulation.OptimizeSpec as Optimize

main :: IO ()
main = Network.runTests >> Market.runTests >> Optimize.runTests
