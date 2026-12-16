module Main (main) where

import Test.DocTest (doctest)

main :: IO ()
main = doctest
    [ "-isrc"
    , "src/ExchangeAlgebra/Simulation/Analysis.hs"
    , "src/ExchangeAlgebra/Simulation/Output.hs"
    , "src/ExchangeAlgebra/Simulation/Network.hs"
    , "src/ExchangeAlgebra/Simulation/Network/Representation.hs"
    , "src/ExchangeAlgebra/Simulation/Network/Flows.hs"
    , "src/ExchangeAlgebra/Simulation/Network/Csv.hs"
    , "src/ExchangeAlgebra/Simulation/Network/Journal.hs"
    , "src/ExchangeAlgebra/Simulation/Optimize.hs"
    ]
