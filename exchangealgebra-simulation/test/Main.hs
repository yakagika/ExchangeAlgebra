module Main (main) where

import qualified Simulation.AnalysisOutputSpec as AnalysisOutput
import qualified Simulation.NetworkSpec as Network
import qualified Simulation.OptimizeSpec as Optimize

main :: IO ()
main = Network.runTests >> Optimize.runTests >> AnalysisOutput.runTests
