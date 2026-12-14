{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ConstraintKinds #-}
{-# LANGUAGE DataKinds #-}
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE StandaloneDeriving #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}

-- | Executable copies of the Leontief and Planning examples in design/d2/ConfirmModelR4b.hs.
-- The opening stock and checked coefficient table make their production and state observable.
module SampleModelSpec (sampleModelSpec, SampleInput(..), Leontief, Firm(..), sampleInput) where

import Control.DeepSeq (NFData)
import Data.Bifunctor (first)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import GHC.Generics (Generic)
import Test.Hspec

import ExchangeAlgebra.Algebra.Base (CountUnit(..))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Simulation.Context ( Act
                                          , Look
                                          , RecordRules(..)
                                          , accounts
                                          , atStart
                                          , me
                                          , own
                                          , param
                                          , off
                                          , stage
                                          , post
                                          , updateEach
                                          , (.@)
                                          , Side(..)
                                          , Sided(..) )
import ExchangeAlgebra.Simulation.Eval (Setup(..), specEventIndex)
import qualified ExchangeAlgebra.Simulation.Template.Vocabulary.Keys as Keys
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountKey)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( coefficientsFromRows
                             , leontief
                             , observeFirms
                             , output
                             , producers
                             , producible
                             , unconstrained)
import ExchangeAlgebra.Simulation.Model ( ModelSig(..)
                                        , Obs(..)
                                        , Observation
                                        , RunError(..)
                                        , When(..)
                                        , observeFields
                                        , Report(..)
                                        , mkModel
                                        , runModel
                                        , simulate
                                        , snapTerm
                                        , snapWhen
                                        , specOf )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductError, identityProducts
                                                              , ownerOf )
import ExchangeAlgebra.Simulation.Record (HK, Val)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients, SelfInputStock(..)
                                                                  , TechnologyPolicy )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                , Good(..)
                                , Price
                                , Quantity
                                , SectorId(..))
import ExchangeAlgebra.Simulation.Types ( Readers(..)
                      , Signed(..)
                      , NoteT
                      , StageIx(..)
                      , unTerm)
import KitFixture (requireRight, runOf)

-- | Events include a deliberately disabled middle event for the observation witness.
data Event = Intake | Dormant | Production | Audit | Close
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Binary, NFData, Hashable)

-- | The input carries a checked table and an opening stock for each producer.
data SampleInput = SampleInput
  { firmCount :: Int
  , steadyProduction :: Double
  , openingStock :: Double
  , table :: Coefficients
  , technologyFor :: Coefficients -> TechnologyPolicy AccountKey
  }

data SetupError = NoFirm | NegativeSteady Double | ProductsRejected ProductError
  deriving stock (Eq, Show)

data Economy = Economy
  { steady :: !Quantity
  , technology :: !(TechnologyPolicy AccountKey)
  }

data Firm = Firm { ownGood :: !Good, unitCost :: !Price }

data Leontief

data Planning

type SteadyEconomy m = ( ParamsT m ~ Economy, AgentParamsT m ~ Firm
                       , KeyT m ~ SectorId, BaseT m ~ AccountBase, CommonT m ~ () )

-- | A checked setup with nonzero Products balances for each own good.
steadySetup :: SteadyEconomy m => SampleInput -> Either SetupError (Setup m)
steadySetup source
  | firmCount source <= 0 = Left NoFirm
  | isNaN steadyPlan || isInfinite steadyPlan || steadyPlan < 0 =
      Left (NegativeSteady steadyPlan)
  | otherwise = do
      products <- first ProductsRejected
                $ identityProducts
                $ Set.fromList
                $ map SectorId [1 .. firmCount source]

      let goods :: Map.Map SectorId Good
          goods = producers products

      pure Setup
        { setupParams = Economy steadyPlan (technologyFor source (table source))
        , setupAgents = Map.map (\good -> Firm good 0) goods
        , setupShared = ()
        , setupAccounts = atStart
            [ openingStock source .@ Not :< (Products, good, ownerOf sector, Amount)
            | (sector, good) <- Map.toAscList goods ]
        , setupContracts = atStart [] }
  where
    steadyPlan :: Double
    steadyPlan = steadyProduction source

instance ModelSig Leontief where
  type EventT Leontief = Event
  type KeyT Leontief = SectorId
  type BaseT Leontief = AccountBase
  type InputT Leontief = SampleInput
  type SetupErrorT Leontief = SetupError
  type ParamsT Leontief = Economy
  type AgentParamsT Leontief = Firm
  setup = steadySetup
  stageOf _ Production = stage production
  stageOf _ Dormant = off
  stageOf _ _ = stage (pure ())

-- | The sample's single posting stage, using the fixed-price template.
production :: Act Leontief ()
production = do
  policy <- param technology
  requested <- param steady
  sector <- me
  good <- own ownGood
  quantity <- producible (\identifier -> Keys.located identifier ()) policy
                         SelfInputInProducts
                         good
                         requested
  post (output policy
               SelfInputInProducts
               (Keys.located sector ())
               good
               quantity)

-- | Own Products balance at the end of each term.
firmSeries :: Observation Leontief
firmSeries = observeFirms TermEnd "stock" stock
  where
    stock :: SectorId -> Firm -> Readers (NoteT Leontief) AccountBase -> Double
    stock sector firm book = getSigned
      (readNet book (Products, ownGood firm, ownerOf sector, Amount))

newtype Planned f = Planned { plan :: HK f Quantity } deriving stock Generic
deriving anyclass instance Binary (Planned Val)
deriving anyclass instance NFData (Planned Val)

instance ModelSig Planning where
  type EventT Planning = Event
  type KeyT Planning = SectorId
  type BaseT Planning = AccountBase
  type InputT Planning = SampleInput
  type SetupErrorT Planning = SetupError
  type ParamsT Planning = Economy
  type AgentParamsT Planning = Firm
  type RecordT Planning = Planned
  setup = steadySetup
  initialState = Planned <$> param steady
  stageOf _ Dormant = off
  stageOf _ _ = stage (pure ())
  records = RecordRules Planned { plan = updateEach restock }

-- | The state transition uses the unchanged opening stock.
restock :: Quantity -> Look Planning Quantity
restock planned = do
  sector <- me
  good <- own ownGood
  book <- accounts
  target <- param steady
  let stock :: Quantity
      stock = getSigned (readNet book (Products, good, ownerOf sector, Amount))
  pure (max 0 (planned + target - stock))

-- | A two-producer checked fixture whose self coefficient is one quarter.
sampleInput :: (Coefficients -> TechnologyPolicy AccountKey) -> Double -> Double -> IO SampleInput
sampleInput policy target stock = do
  products     <- requireRight
                $ identityProducts
                $ Set.fromList [SectorId 1, SectorId 2]
  coefficients <- requireRight (coefficientsFromRows products [[0.25, 0], [0, 0.25]])
  pure (SampleInput 2 target stock coefficients policy)

-- | Compare calculated and observed quantities after ordinary floating-point operations.
within :: Double -> Double -> Bool
within expected actual = abs (expected - actual) <= 1e-12 * max 1 (abs expected)

sampleModelSpec :: Spec
sampleModelSpec = describe "R4b executable samples" $ do
  it "After points follow active event indices around an Off middle event" $ do
    source <- sampleInput leontief 4 2
    built <- requireRight (mkModel @Leontief source)
    spec <- requireRight (specOf built)
    run <- runOf 0 0
    points <- requireRight (simulate built run
      (\seen snap -> seen ++ [(snapWhen snap, unTerm (snapTerm snap))]) [])
    points `shouldBe`
      [(After Intake, 0), (After Production, 0), (After Audit, 0), (After Close, 0)
      ,(TermEnd, 0), (NextBoundary, 1)]
    map (specEventIndex spec) [Intake, Dormant, Production, Audit, Close]
      `shouldBe` [Just (StageIx 1), Nothing, Just (StageIx 2)
                 , Just (StageIx 3), Just (StageIx 4)]

  it "Leontief is capacity limited before stock allows the full plan" $ do
    source <- sampleInput leontief 4 0.5
    run <- runOf 0 3
    report <- requireRight (runModel @Leontief source run firmSeries)
    let stocks = take 4 (iterate (\s -> s + 0.75 * min 4 (max 0 s / 0.25)) 0.5)
        expected = [s + min 4 (max 0 s / 0.25) * (1 - 0.25) | s <- stocks]
        rows = reportRows report
    length rows `shouldBe` (4 * 2)
    map obsAgent rows `shouldBe` concat (replicate 4 [Just (SectorId 1), Just (SectorId 2)])
    map obsWhen rows `shouldBe` replicate 8 TermEnd
    map obsName rows `shouldBe` replicate 8 "stock"
    map (unTerm . obsTerm) rows `shouldBe` concatMap (replicate 2) [0 .. 3]
    and (zipWith within (concatMap (replicate 2) expected) (map obsValue rows)) `shouldBe` True
    and [max 0 s / 0.25 < 4 | s <- stocks] `shouldBe` False
    or [max 0 s / 0.25 < 4 | s <- stocks] `shouldBe` True

  it "unconstrained production follows the steady plan" $ do
    source <- sampleInput unconstrained 4 1.5
    run <- runOf 0 2
    report <- requireRight (runModel @Leontief source run firmSeries)
    let expected :: Int -> Double
        expected term = 1.5 + fromIntegral (term + 1) * 4 * (1 - 0.25)
    and (zipWith within (concatMap (replicate 2) (map expected [0 .. 2]))
                        (map obsValue (reportRows report))) `shouldBe` True

  it "Planning grows, declines, and clips its plan at zero across boundaries" $ do
    run <- runOf 0 4
    mapM_ (\stock -> do
      source <- sampleInput leontief 4 stock
      report <- requireRight (runModel @Planning source run
        (observeFields TermEnd <> observeFields NextBoundary))
      let planAt :: Int -> Double
          planAt term = max 0 (4 + fromIntegral term * (4 - stock))

          expected = concat
            [ [ (TermEnd, term, planAt term), (NextBoundary, term + 1, planAt (term + 1)) ]
            | term <- [0 .. 4] ]
          rows = reportRows report
      length rows `shouldBe` (5 * 2 * 2)
      and (zipWith within (concatMap (\(_, _, value) -> replicate 2 value) expected)
                          (map obsValue rows)) `shouldBe` True
      map obsWhen rows `shouldBe` concatMap (\(point, _, _) -> replicate 2 point) expected
      map obsAgent rows `shouldBe` concat (replicate 10 [Just (SectorId 1), Just (SectorId 2)])
      map obsName rows `shouldBe` replicate 20 "plan"
      map (unTerm . obsTerm) rows
        `shouldBe` concatMap (\(_, term, _) -> replicate 2 term) expected) [2, 7]

  it "rejects missing firms and negative steady production at setup" $ do
    source <- sampleInput leontief 4 2
    run <- runOf 0 0
    case runModel @Leontief (source {firmCount = 0}) run firmSeries of
      Left (SetupRejected NoFirm) -> pure ()
      _ -> expectationFailure "NoFirm was not rejected by setup"
    case runModel @Leontief (source {steadyProduction = -1}) run firmSeries of
      Left (SetupRejected (NegativeSteady value)) | value == -1 -> pure ()
      _ -> expectationFailure "NegativeSteady was not rejected by setup"
