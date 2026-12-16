{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Check the order of terms through both ledgers and the streaming evaluator.
module OrderSpec (orderSpec) where

import Control.DeepSeq (NFData)
import Control.Monad (forM_)
import Data.Binary (Binary)
import qualified Data.HashMap.Strict as HM
import Data.Hashable (Hashable)
import Data.IORef (modifyIORef', newIORef, readIORef)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)
import Test.Hspec (Spec, describe, it, shouldBe)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Products, RawMaterials))
import qualified ExchangeAlgebra.Algebra as A
import qualified ExchangeAlgebra.Algebra.Base as B
import qualified ExchangeAlgebra.Journal as J
import ExchangeAlgebra.Simulation.Context (Sided((:<)), (.@), (.+))
import qualified ExchangeAlgebra.Simulation.Context as C
import qualified ExchangeAlgebra.Simulation.Eval as Eval
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(KeepAll))
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Model (ModelSig(..))
import qualified ExchangeAlgebra.Simulation.Model as M
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  (AccountBase, AccountKey, Good(Good), Owner(Owner), SectorId(SectorId))
import ExchangeAlgebra.Simulation.Types (KitEvent(Model), NoteT, Term)
import KitFixture (requireRight, runOf, termAt)

data Production

data Event = Produce
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

instance ModelSig Production where
  type EventT Production = Event
  type KeyT   Production = SectorId
  type BaseT  Production = AccountBase
  stageOf _ Produce = C.stage $ do
    C.post (move 2 .+ move 5)
    C.post (move 7)
    C.postContract (move 11 .+ move 13)
    C.postContract (move 17)

goods, materials :: AccountKey
goods     = (Products, Good 1, Owner 1, B.Amount)
materials = (RawMaterials, Good 1, Owner 1, B.Amount)

move :: Double -> C.Entries AccountBase
move v = v .@ C.Not :< goods .+ v .@ C.Hat :< materials

-- | The first chunk includes an opening entry under the second term's event note.
opening :: Term -> Eval.Setup Production
opening second = Eval.Setup
  { Eval.setupParams    = ()
  , Eval.setupAgents    = Map.singleton (SectorId 1) ()
  , Eval.setupShared    = ()
  , Eval.setupAccounts  = C.openWith (pure [((Model Produce, second), move 3)])
  , Eval.setupContracts = C.openWith (pure [((Model Produce, second), move 19)]) }

type Book = HM.HashMap (NoteT Production) (A.Alg Double AccountBase)

expected :: [(Term, [Double])] -> Book
expected rows = HM.fromList
  [ ((Model Produce, term), A.fromList (concatMap pair values))
  | (term, values) <- rows ]
  where
    pair v = [v A..@ (B.Not B.:< goods), v A..@ (B.Hat B.:< materials)]

finish :: Eval.Boundary Production -> IO (M.Journals Production)
finish world = do
  next <- requireRight (Eval.runTerm const () world)
  case next of
    Just (_, later) -> finish later
    Nothing -> do
      let Eval.Ledgers accounts contracts = Eval.boundaryLedgers world
      pure (M.Journals (Indexed.journal accounts) (Indexed.journal contracts))

-- | Show preserves no sequence information. Read the Not side for diagnostics.
valuesOf :: HM.HashMap k (A.Alg Double AccountBase) -> HM.HashMap k [Double]
valuesOf = HM.map (reverse . A.foldEntries collect [])
  where
    collect xs v (B.Not B.:< _) = v : xs
    collect xs _ _              = xs

checkBook :: (Eq k, Show k)
          => HM.HashMap k (A.Alg Double AccountBase) -> HM.HashMap k (A.Alg Double AccountBase) -> IO ()
checkBook want actual = do
  HM.map A.toASCList actual `shouldBe` HM.map A.toASCList want
  (actual == want, valuesOf actual) `shouldBe` (True, valuesOf want)

orderSpec :: Spec
orderSpec = describe "Within-base order under KeepAll" $ do
  forM_ [("accounts", M.accountJournal, [2, 5, 7], 3),
         ("contracts", M.contractJournal, [11, 13, 17], 19)] $ \(name, select, added, initial) ->
    describe name $ do
      let check readBooks = do
            first <- termAt 1
            second <- termAt 2
            run <- runOf 1 2
            books <- readBooks (opening second) run
            checkBook (expected [(first, added), (second, initial : added)])
                      (foldl (HM.unionWith (A..+)) HM.empty (map (J.toMap . select) books))
      it "Indexed.journal" $ check $ \input run -> do
        built <- requireRight (M.mkModel @Production input)
        (_, world) <- requireRight (M.startModel (M.withRetention KeepAll built) run)
        (:[]) <$> finish world
      it "finalJournals" $ check $ \input run -> do
        report <- requireRight (M.runModelWith @Production (M.withRetention KeepAll)
                                input run M.finalJournals)
        Just books <- pure (M.reportJournals report)
        pure [books]
      it "chunkJournals" $ check $ \input run -> do
        chunks <- newIORef []
        _ <- requireRight =<< M.streamModelWith @Production (M.withRetention KeepAll)
               input run mempty M.RowsAndEntries (\chunk -> modifyIORef' chunks (chunk :))
        [one, two] <- reverse <$> readIORef chunks
        Just a <- pure (M.chunkJournals one)
        Just b <- pure (M.chunkJournals two)
        first <- termAt 1
        second <- termAt 2
        (M.chunkTerm one, M.chunkTerm two) `shouldBe` (first, second)
        checkBook (expected [(first, added), (second, [initial])]) (J.toMap (select a))
        checkBook (expected [(second, added)]) (J.toMap (select b))
        pure [a, b]
  describe "Hat and Not on one base under KeepAll" $
    it "keeps both terms in posting order in each ledger" $ do
      first <- termAt 1
      run <- runOf 1 1
      report <- requireRight (M.runModelWith @Offsetting (M.withRetention KeepAll)
                              offsetSetup run M.finalJournals)
      Just books <- pure (M.reportJournals report)
      checkBook (offsetExpected first 5) (J.toMap (M.accountJournal books))
      checkBook (offsetExpected first 11) (J.toMap (M.contractJournal books))

-- | A model that reverses each posting on the same bases within one term.
data Offsetting

data OffsetEvent = Offset
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

instance ModelSig Offsetting where
  type EventT Offsetting = OffsetEvent
  type KeyT   Offsetting = SectorId
  type BaseT  Offsetting = AccountBase
  stageOf _ Offset = C.stage $ do
    C.post (move 5)
    C.post (back 5)
    C.postContract (move 11 .+ back 11)

back :: Double -> C.Entries AccountBase
back v = v .@ C.Hat :< goods .+ v .@ C.Not :< materials

offsetSetup :: Eval.Setup Offsetting
offsetSetup = Eval.Setup
  { Eval.setupParams    = ()
  , Eval.setupAgents    = Map.singleton (SectorId 1) ()
  , Eval.setupShared    = ()
  , Eval.setupAccounts  = C.atStart []
  , Eval.setupContracts = C.atStart [] }

-- | Written without the evaluator: the four terms in the order the stage adds them.
offsetExpected :: Term -> Double -> HM.HashMap (NoteT Offsetting) (A.Alg Double AccountBase)
offsetExpected term v = HM.singleton (Model Offset, term) $ A.fromList
  [ v A..@ (B.Not B.:< goods), v A..@ (B.Hat B.:< materials)
  , v A..@ (B.Hat B.:< goods), v A..@ (B.Not B.:< materials) ]
