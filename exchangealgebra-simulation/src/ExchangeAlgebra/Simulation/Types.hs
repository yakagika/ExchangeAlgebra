-- | Core axes, numeric conversion, errors, and the model signature ('ModelSig'): the generic
-- vocabulary a model author imports. This module only re-exports: the axes, errors,
-- and index readouts are defined in @ExchangeAlgebra.Simulation.Types.Foundation@, and the model
-- signature and the views in "ExchangeAlgebra.Simulation.Internal" (the class's methods name the evaluator's and the
-- context's types, which name its associated types back, so they share one module). Every other
-- ExchangeAlgebra.Simulation module depends on this one or on its two sources. Read 'ModelSig' first, then the
-- generic axes, errors, and stage views.
--
-- 'ModelSig' is exported with its associated types and its environment methods only. Its assembly
-- methods ('ExchangeAlgebra.Simulation.Model.setup', 'ExchangeAlgebra.Simulation.Model.stageOf', and the others) are exported by
-- "ExchangeAlgebra.Simulation.Model", which a module writing an instance imports: their names ('setup', 'stageOf',
-- 'records', 'settlement') are common local names, so a module that only reads the types does not
-- get them in scope.
module ExchangeAlgebra.Simulation.Types
  ( -- * Generic quantities and axes
    FieldName
  , AgentId(..)
  , StageIx(..)
  , TermIx(..)
  , AgentIx(..)
  , At(..)
  , Slot(..)
  , slotIndex
  , TimeAxis(..)
  , Term
  , mkTerm
  , toTerm
  , unTerm
  , WindowLength
  , mkWindowLength
  , unWindowLength
  , singleTermWindow
  , TermNote(..)
  , KitEvent(..)
  , signedDomain
  , fromSigned
  , fromSignedFloor
  , toSigned
  , addSignedQuantity
    -- * Generic errors and model bindings
  , TypesError(..)
  , IdentifierError(..)
  , NumericError(..)
  , ReadoutError(..)
  , named
  , renamed
  , NumericFailure(..)
  , SpecError(..)
  , EvalError(..)
  , Located(..)
  , invariant
  , NoRecord(..)
  , ModelSig( EventT
            , EnvT
            , emptyEnv
            , BaseT
            , CBaseT
            , TermT
            , KeyT
            , CommonT
            , ParamsT
            , AgentParamsT
            , RecordT
            , ObsEnvT
            , emptyObsEnv
            , InputT
            , SetupErrorT
            , RunSettingT )
  , NoteT
    -- * Stage views
  , Signed(..)
  , Readers(..)
  , readersOf
  , ascendingComponent
  , ascendingSides
  , StageView(..)
  , AgentView(..)
  ) where

import ExchangeAlgebra.Simulation.Internal ( AgentView(..)
                         , ModelSig(..)
                         , NoteT
                         , StageView(..) )
import ExchangeAlgebra.Simulation.Types.Foundation
