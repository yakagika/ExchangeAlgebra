module Main (main) where

import qualified Simulation.NetworkSpec as Network
import qualified Simulation.MarketSpec as Market

main :: IO ()
main = Network.runTests >> Market.runTests
