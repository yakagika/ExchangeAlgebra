-- | Public evaluator phases and immutable boundaries. Model construction and run validation
-- belong to "ExchangeAlgebra.Simulation.Model"; start there with @startModel@, then advance a
-- boundary through 'runTerm' or 'runTermChecked'. This generic layer re-exports the same entities
-- defined in "ExchangeAlgebra.Simulation.Eval.Internal", keeping raw construction outside the
-- public interface.
module ExchangeAlgebra.Simulation.Eval
  ( Sig
  , Behavior
  , SettlementSpec(..)
  , noSettlement
  , SharedUpdate
  , Par(..)
  , Setup(..)
  , Run(..)
  , RunOf(..)
  , plainRun
  , Spec
  , specStageNames
  , specEventIndex
  , liftNumeric
  , liftPosted
  , invariant
  , Boundary
  , Started
  , ReadyToEnd
  , Ledgers(..)
  , boundaryView
  , boundaryLedgers
  , boundaryRecords
  , boundaryObsEnv
  , boundaryTerm
  , forceBoundary
  , startTerm
  , runStages
  , endTerm
  , runTerm
  , TermStop(..)
  , runTermChecked
  ) where

import ExchangeAlgebra.Simulation.Eval.Internal
