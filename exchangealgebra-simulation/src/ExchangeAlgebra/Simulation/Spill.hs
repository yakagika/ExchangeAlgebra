{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | A run's whole history, beyond what a carryover policy keeps in the ledgers (Simulation
-- layer). A driver writes every completed term's entries to a spill file with 'spillChunk' as
-- (part of) the sink of 'ExchangeAlgebra.Simulation.Model.streamModelWith' under
-- 'ExchangeAlgebra.Simulation.Model.RowsAndEntries', then reads the file back with
-- 'restoreSpill'. Writing a spill does not change the run: the spill holds the chunks the run
-- already hands to its sink.
--
-- A spill holds one record per completed term: the term and the entries of both ledgers posted
-- in it. The first term's record holds the whole opening, whatever terms its notes name. The
-- carryover entries that the evaluator posts are not in any record. One file holds one run; a
-- run that is started again writes a new file ('ExchangeAlgebra.Simulation.Model.streamModel'
-- has no resume).
--
-- The checks of 'restoreJournals' give one record per term of the run, in term order, and notes
-- that belong to their records. They do not tell:
--
-- * whether the file comes from the same model, input, and run setting (seed and outside draws):
--   two runs over the same terms write files of the same shape, and the file carries no run
--   identity;
-- * a record of a term with entries replaced by an empty record of the same term, which looks
--   like a term without entries;
-- * damage that still decodes.
--
-- They assume a file written by 'spillChunk' of this build of the library for the given run.
--
-- Imports "ExchangeAlgebra.Simulation.Model" (the chunk and the journals) and
-- "ExchangeAlgebra.Simulation.Internal"; used by drivers and tests.
module ExchangeAlgebra.Simulation.Spill
  ( -- * Writing
    spillChunk
    -- * Restoring
  , restoreSpill
  , restoreJournals
  , SpillError(..)
  ) where

import Control.Exception (evaluate)
import Data.Bifunctor (first)
import Data.Binary (Binary, encode, get)
import Data.Binary.Get (runGetOrFail)
import qualified Data.ByteString.Lazy as Bytes
import qualified Data.HashMap.Strict as HashMap
import Data.Int (Int64)
import System.IO (Handle, IOMode(ReadMode), withBinaryFile)

import ExchangeAlgebra.Journal ((.+))
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Eval.Internal (validateRun)
import ExchangeAlgebra.Simulation.Internal
  (ModelSig(BaseT, CBaseT, TermT), NoteT, Run(runTerms), Sig)
import ExchangeAlgebra.Simulation.Model (Journals(..), TermChunk(..))
import ExchangeAlgebra.Simulation.Types (EvalError, KitEvent(Carryover), TimeAxis(nextTerm))

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Why a spill does not give the run's whole history. 'restoreJournals' checks, in this order,
-- the run's range, that the run has a term, and then the records one by one in file order: each
-- record's term against the term that is due, then the record's notes. The first failure is
-- reported. A record missing in the middle is reported by the record that comes in its place
-- ('SpillUnexpected'); a missing record and a reordered one are not told apart.
data SpillError t
  = SpillInvalidRun EvalError
    -- ^ The run's range fails 'ExchangeAlgebra.Simulation.Eval.Internal.validateRun'.
  | SpillEmptyRun
    -- ^ The run has no term, so the sink was never called and the spill holds no record. The
    -- history of such a run is its opening, which
    -- 'ExchangeAlgebra.Simulation.Model.finalJournals' of the run returns.
  | SpillUndecodable !Int64 !Int String
    -- ^ The byte offset in the file where the decoder failed, the count of records decoded
    -- before it, and the decoder's message. A file cut inside its last record, and bytes after
    -- the last complete record that do not decode, land here.
  | SpillMissing t
    -- ^ The records ended while this term of the run was still due.
  | SpillUnexpected t
    -- ^ A record of this term came where another term was due, or after the run's last term:
    -- a skipped, reordered, repeated, or foreign term. A repeated term is rejected even when its
    -- entries equal the first record's.
  | SpillForeignNote t
    -- ^ The record of this term holds a carryover note, or, after the run's first term, a note
    -- of another term.
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Writing
------------------------------------------------------------------

-- | Appends the chunk's entries to the spill as one record: the completed term and the entries
-- of both ledgers. The chunk's rows are not written. Use it on a handle opened in
-- 'System.IO.WriteMode' (binary) for this run alone, as (part of) the sink of
-- 'ExchangeAlgebra.Simulation.Model.streamModelWith' with
-- 'ExchangeAlgebra.Simulation.Model.RowsAndEntries'. Throws an 'IOError' (a user error) when the
-- chunk carries no entries ('ExchangeAlgebra.Simulation.Model.RowsOnly'), since such a spill
-- cannot restore the history; the run then stops, as for any failing sink.
spillChunk :: (Binary (TermT m), Binary (Journals m)) => Handle -> TermChunk m -> IO ()
spillChunk handle chunk = case chunkJournals chunk of
  Nothing -> ioError (userError "spillChunk requires RowsAndEntries")
  Just journals -> Bytes.hPut handle (encode (chunkTerm chunk, journals))

------------------------------------------------------------------
-- * Restoring
------------------------------------------------------------------

-- | Reads the spill at the path and restores the run's whole history ('restoreJournals').
-- Reads the whole file. The records must come from this build of the library: the encoding is
-- not kept across versions, as for 'ExchangeAlgebra.Simulation.Model.TermChunk'. After the
-- run's checks ('SpillInvalidRun', 'SpillEmptyRun'), a record that does not decode gives
-- 'SpillUndecodable'; failures to read the file propagate as
-- 'Control.Exception.IOException'.
restoreSpill :: forall m. (Sig m, Binary (Journals m))
             => FilePath
             -> Run (TermT m)
             -> IO (Either (SpillError (TermT m)) (Journals m))
restoreSpill path run = case checkRunRange run of
  Left problem -> pure (Left problem)
  Right () -> withBinaryFile path ReadMode $ \handle -> do
    bytes <- Bytes.hGetContents handle
    _ <- evaluate (Bytes.length bytes)
    evaluate (decodeRecords bytes >>= restoreJournals @m run)

-- | The run's whole history from its records, checked as 'SpillError' describes: one record per
-- term of the run, from the first term to the last in 'ExchangeAlgebra.Simulation.Types.nextTerm'
-- order, no carryover note in any record, and every note of a record after the first in that
-- record's term. Adds the records' journals in term order with
-- @(.+)@, ledger by ledger, so the entries of one note, base, and side
-- keep the order they were posted. No entries are merged or reordered.
--
-- Laws, where two journals agree when 'ExchangeAlgebra.Journal.toMap' of each ledger is equal
-- (the order of entries within a note, base, and side is compared; the order across notes and
-- bases is not kept by a journal):
--
-- * For a successful run with at least one term, the restored journals hold every entry the run
--   posted, except the evaluator's carryover entries.
-- * Under 'ExchangeAlgebra.Simulation.Ledger.KeepAll', they agree with the run's last journals
--   ('ExchangeAlgebra.Simulation.Model.finalJournals').
-- * Under a carryover policy, they agree with the last journals of the run under
--   'ExchangeAlgebra.Simulation.Ledger.KeepAll' with the same model, input, run setting, and
--   execution, provided that run posts the same entries in the same order. Integer postings
--   (law L4 of 'ExchangeAlgebra.Simulation.Ledger.LedgerPolicy') do not ensure this: a model
--   whose decisions read the side totals ('ExchangeAlgebra.Simulation.Types.readSides') can
--   post differently once history is carried over.
restoreJournals :: forall m. Sig m
                => Run (TermT m)
                -> [(TermT m, Journals m)]
                -> Either (SpillError (TermT m)) (Journals m)
restoreJournals run records = do
  checkRunRange run
  collect firstTerm mempty mempty records
  where
    (firstTerm, lastTerm) = runTerms run

    collect :: TermT m
            -> Journal.Journal (NoteT m) Double (BaseT m)
            -> Journal.Journal (NoteT m) Double (CBaseT m)
            -> [(TermT m, Journals m)]
            -> Either (SpillError (TermT m)) (Journals m)
    collect expected !accounts !contracts remaining = case remaining of
      []
        | expected > lastTerm -> Right (Journals accounts contracts)
        | otherwise -> Left (SpillMissing expected)
      (actual, journals) : rest
        | actual /= expected || expected > lastTerm -> Left (SpillUnexpected actual)
        | any (foreignNote expected) (HashMap.keys (Journal.toMap (accountJournal journals)))
          || any (foreignNote expected) (HashMap.keys (Journal.toMap (contractJournal journals))) ->
            Left (SpillForeignNote actual)
        | otherwise -> collect (nextTerm expected)
                               (accounts .+ accountJournal journals)
                               (contracts .+ contractJournal journals)
                               rest

    foreignNote :: TermT m -> NoteT m -> Bool
    foreignNote expected (event, term) =
      event == Carryover || (expected /= firstTerm && term /= expected)

-- | Reject ranges that cannot have a complete spill before inspecting the records.
checkRunRange :: (TimeAxis t, Show t) => Run t -> Either (SpillError t) ()
checkRunRange run = do
  first SpillInvalidRun (validateRun run)
  case runTerms run of
    (start, end)
      | start > end -> Left SpillEmptyRun
      | otherwise -> Right ()

-- | Decode the entire record stream before checking its terms and notes.
decodeRecords :: forall t journals. (Binary t, Binary journals)
              => Bytes.ByteString
              -> Either (SpillError t) [(t, journals)]
decodeRecords = decodeNext 0 0 []
  where
    decodeNext :: Int64
               -> Int
               -> [(t, journals)]
               -> Bytes.ByteString
               -> Either (SpillError t) [(t, journals)]
    decodeNext !offset !count reversed bytes
      | Bytes.null bytes = Right (reverse reversed)
      | otherwise = case runGetOrFail get bytes of
          Left (_, consumed, message) -> Left (SpillUndecodable (offset + consumed) count message)
          Right (rest, consumed, record) ->
            decodeNext (offset + consumed) (count + 1) (record : reversed) rest
