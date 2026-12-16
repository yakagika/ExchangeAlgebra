-- Compile against public modules of exchangealgebra-simulation.
module NetworkPath where

import qualified ExchangeAlgebra.Simulation.Analysis as Analysis
import qualified ExchangeAlgebra.Simulation.Output as SimulationOutput

import NewPath (journalClient)
import qualified ExchangeAlgebra.Simulation.Network as Network
import qualified ExchangeAlgebra.Simulation.Network.Flows as NetworkFlows
import qualified ExchangeAlgebra.Simulation.Network.Csv as NetworkCsv
import qualified ExchangeAlgebra.Simulation.Network.Journal as NetworkJournal
import qualified ExchangeAlgebra.Simulation.Optimize as Optimize
import qualified ExchangeAlgebra.Simulation.Optimize.Annealing as Annealing
import qualified ExchangeAlgebra.Simulation.Optimize.GA as GA

analysisClient = Analysis.leontiefInverse

simulationOutputClient
    :: SimulationOutput.Header -> SimulationOutput.Header
simulationOutputClient = id

networkClient :: Network.TradeNetwork Int
networkClient = Network.completeNetwork [1, 2]

networkFlowClient :: NetworkFlows.TaxRate
networkFlowClient = NetworkFlows.TaxRate 1 10

networkCsvClient = NetworkCsv.readEdgeCsv

networkJournalClient = NetworkJournal.sigmaEdges networkClient (\_ _ -> journalClient)

optimizeClient :: Optimize.Direction
optimizeClient = Optimize.Minimize

annealingClient :: Annealing.Annealing Double
annealingClient = Annealing.Annealing

gaClient :: GA.GA
gaClient = GA.GA
