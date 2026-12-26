{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Exact projections of evaluator state for comparing full and term-by-term runs.
-- This test helper uses the evaluator's boundaries and snapshots. Start with 'stepAll'
-- for term-by-term execution and compare the results with 'observationBits' and 'boundaryBits'.
module ExecutionBits (boundaryBits, observationBits, stepAll) where

import Data.Binary (Binary, encode)
import Data.ByteString.Lazy (ByteString)
import qualified Data.HashMap.Strict as HashMap
import Data.List (sort, sortOn)
import qualified Data.Map.Strict as Map
import GHC.Float (castDoubleToWord64)

import ExchangeAlgebra.Algebra.Base (BasePart, HatBaseClass)
import qualified ExchangeAlgebra.Journal as Journal
import qualified ExchangeAlgebra.Simulation.Eval.Internal as Eval
import qualified ExchangeAlgebra.Simulation.Internal as Internal
import ExchangeAlgebra.Simulation.Ledger (entries)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Model (snapTerm, snapWhen)
import ExchangeAlgebra.Simulation.Record (Val)
import ExchangeAlgebra.Simulation.Template.Trade.Contract (ContractBase)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountBase)
import ExchangeAlgebra.Simulation.Types (EvalError, StageView(viewCommon))

-- | Preserve the multiplicity and exact floating-point representation of the entries per note.
journalBits :: (Journal.Note n, HatBaseClass b, Binary n, Binary (BasePart b))
            => Journal.Journal n Double b
            -> ByteString
journalBits journal = encode
  [ (note, sort [ (side, base, castDoubleToWord64 amount)
                | (side, base, amount) <- entries (algebra Journal..| note) ])
  | (note, algebra) <- sortOn fst (HashMap.toList (Journal.toMap journal)) ]

-- | Encode both whole ledgers, the exact entries per note, and the observable model state.
stateBits :: ( Eval.Sig m
             , Internal.BaseT m ~ AccountBase
             , Internal.CBaseT m ~ ContractBase
             , Binary (Internal.ObsEnvT m)
             , Binary (Internal.CommonT m)
             , Binary (Internal.RecordT m Val) )
          => StageView m
          -> Eval.Ledgers m
          -> Map.Map (Internal.KeyT m) (Internal.RecordT m Val)
          -> Internal.ObsEnvT m
          -> ByteString
stateBits view ledgers records observed = encode
  ( encode accounts
  , encode contracts
  , journalBits (Indexed.journal accounts)
  , journalBits (Indexed.journal contracts)
  , encode [(show key, record) | (key, record) <- Map.toAscList records]
  , encode (viewCommon view)
  , encode observed )
  where
    Eval.Ledgers accounts contracts = ledgers

-- | Encode the term coordinates and the observable state at the boundary after a whole or
-- single-term run.
boundaryBits :: ( Eval.Sig m
                , Internal.BaseT m ~ AccountBase
                , Internal.CBaseT m ~ ContractBase
                , Binary (Internal.ObsEnvT m)
                , Binary (Internal.CommonT m)
                , Binary (Internal.RecordT m Val) )
             => Eval.Boundary m
             -> ByteString
boundaryBits boundary = encode
  ( show (Eval.boundaryTerm boundary)
  , stateBits (Eval.boundaryView boundary)
              (Eval.boundaryLedgers boundary)
              (Eval.boundaryRecords boundary)
              (Eval.boundaryObsEnv boundary) )

-- | Encode the absolute term, observation phase, and exact observable state.
observationBits :: ( Eval.Sig m
                   , Internal.BaseT m ~ AccountBase
                   , Internal.CBaseT m ~ ContractBase
                   , Binary (Internal.ObsEnvT m)
                   , Binary (Internal.CommonT m)
                   , Binary (Internal.RecordT m Val) )
                => Internal.Snapshot m
                -> ByteString
observationBits observation = encode
  ( show (snapTerm observation, snapWhen observation)
  , stateBits (Internal.snapshotView observation)
              (Internal.snapshotLedgers observation)
              (Internal.snapshotRecords observation)
              (Internal.snapshotObserved observation) )

-- | Run one term at a time and return the observations in chronological order.
stepAll :: forall m. Eval.Sig m
        => Eval.Spec m
        -> Eval.Run (Internal.TermT m)
        -> Either EvalError ([Internal.Snapshot m], Eval.Boundary m)
stepAll spec run = do
  initial <- Eval.initialWorld spec run
  go [] initial
  where
    go :: [Internal.Snapshot m]
       -> Eval.Boundary m
       -> Either EvalError ([Internal.Snapshot m], Eval.Boundary m)
    go reversed boundary = do
      result <- Eval.runTerm (flip (:)) reversed boundary
      case result of
        Nothing           -> Right (reverse reversed, boundary)
        Just (more, next) -> go more next
