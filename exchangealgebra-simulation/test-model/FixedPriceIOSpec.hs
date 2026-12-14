{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}

-- | Executable contracts for the public fixed-price input-output template.
module FixedPriceIOSpec (fixedPriceIOSpec) where

import Control.Monad (forM_)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import Test.Hspec

import ExchangeAlgebra.Algebra.Base (CountUnit(..))
import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import qualified ExchangeAlgebra.Algebra as Algebra
import qualified ExchangeAlgebra.Algebra.Posting as Posting
import ExchangeAlgebra.Simulation.Context (entriesPosting, (.@), (.+), Side(..), Sided(..))
import qualified ExchangeAlgebra.Simulation.Template.Vocabulary.Keys as Keys
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( leontief
                             , observeFirms
                             , output
                             , producers
                             , unconstrained)
import ExchangeAlgebra.Simulation.Model (Obs(..), Report(..), When(..), runModel, observeAgents)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (mkProductMap, ownerOf)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients(..)
                                       , SelfInputStock(..)
                                       , inputRequirements
                                       , mkCoefficients )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good(..), SectorId(..)
                                                           , finiteNonNegative )
import ExchangeAlgebra.Simulation.Types (Readers(..), Signed(..))
import SampleModelSpec (SampleInput(..), Firm(..), Leontief, sampleInput)
import KitFixture (requireRight, runOf)

fixedPriceIOSpec :: Spec
fixedPriceIOSpec = describe "FixedPriceIO contracts" $ do
  -- Law 16: exact truth values, including both signs of zero and the least subnormal.
  forM_ [ ("NaN", 0 / 0, False)
        , ("positive infinity", 1 / 0, False)
        , ("negative infinity", -1 / 0, False)
        , ("negative finite", -1e-300, False)
        , ("zero", 0, True)
        , ("negative zero", -0.0, True)
        , ("positive finite", 1, True)
        , ("least positive subnormal", encodeFloat 1 (-1074), True) ] $
    \(label, value, expected) -> it ("law 16 " <> label) $
      finiteNonNegative value `shouldBe` expected

  it "producers is total and ordered on a checked, nonidentity product map" $ do
    products <- requireRight (mkProductMap
      (Set.fromList [SectorId 1, SectorId 3])
      (Map.fromList [(SectorId 3, Good 8), (SectorId 1, Good 7)]))
    Map.toAscList (producers products) `shouldBe`
      [(SectorId 1, Good 7), (SectorId 3, Good 8)]
    Map.member (SectorId 2) (producers products) `shouldBe` False

  it "output posts gross output, self input, and other input; zero has no posting" $ do
    coefficients <- requireRight (mkCoefficients
      [(Good 1, SectorId 1, 0.25), (Good 2, SectorId 1, 0.5)])
    let policy = leontief coefficients
        sector = SectorId 1
        owner = ownerOf sector
        expected = 4 .@ (Not :< (Products, Good 1, owner, Amount))
               .+ 1 .@ (Hat :< (Products, Good 1, owner, Amount))
               .+ 2 .@ (Hat :< (RawMaterials, Good 2, owner, Amount))
    actualPosting <- requireRight $ entriesPosting $ output policy
                                                            SelfInputInProducts
                                                            (Keys.located sector ())
                                                            (Good 1)
                                                            4
    expectedPosting <- requireRight (entriesPosting expected)
    Algebra.toList (Posting.postingAlg actualPosting)
      `shouldBe` Algebra.toList (Posting.postingAlg expectedPosting)
    emptyPosting <- requireRight $ entriesPosting $ output policy
                                                           SelfInputInProducts
                                                           (Keys.located sector ())
                                                           (Good 1)
                                                           0
    Algebra.toList (Posting.postingAlg emptyPosting) `shouldBe` []

  it "producible respects self Products capacity below and above the plan" $ do
    run <- runOf 0 0
    mapM_ (\(stock, expected) -> do
      source <- sampleInput leontief 4 stock
      report <- requireRight (runModel @Leontief source run
        (observeFirms TermEnd "own" (\sector firm book ->
          getSigned (readNet book (Products, ownGood firm, ownerOf sector, Amount)))))
      map obsValue (reportRows report) `shouldBe` replicate 2 expected)
      [(0.5, 0.5 + 2 * 0.75), (2, 2 + 4 * 0.75)]

  it "unconstrained technology returns the plan despite insufficient material" $ do
    source <- sampleInput unconstrained 4 0.5
    run <- runOf 0 0
    report <- requireRight (runModel @Leontief source run
      (observeFirms TermEnd "own" (\sector firm book ->
        getSigned (readNet book (Products, ownGood firm, ownerOf sector, Amount)))))
    map obsValue (reportRows report) `shouldBe` replicate 2 (0.5 + 4 * 0.75)

  it "producible reads other goods from RawMaterials, not Products" $ do
    source <- sampleInput leontief 4 2
    coefficients <- requireRight (mkCoefficients
      [(Good 2, SectorId 1, 0.5), (Good 2, SectorId 2, 0.25)])
    run <- runOf 0 0
    report <- requireRight (runModel @Leontief (source {table = coefficients}) run
      (observeFirms TermEnd "own" (\sector firm book ->
        getSigned (readNet book (Products, ownGood firm, ownerOf sector, Amount)))))
    map obsValue (reportRows report) `shouldBe` [2, 2 + 4 * 0.75]

  it "observeFirms delegates point, term, key order, name, and readout to observeAgents" $ do
    source <- sampleInput leontief 4 2
    run <- runOf 0 1
    let reading sector firm book = getSigned
          (readNet book (Products, ownGood firm, ownerOf sector, Amount))
    firms <- requireRight (runModel @Leontief source run (observeFirms TermEnd "stock" reading))
    agents <- requireRight (runModel @Leontief source run (observeAgents TermEnd "stock" reading))
    reportRows firms `shouldBe` reportRows agents
    map obsAgent (reportRows firms) `shouldBe`
      concat (replicate 2 [Just (SectorId 1), Just (SectorId 2)])
    map obsWhen (reportRows firms) `shouldBe` replicate 4 TermEnd
    map obsName (reportRows firms) `shouldBe` replicate 4 "stock"

  it "malformed input requirements fail the production action with its origin" $ do
    source <- sampleInput leontief 4 2
    let broken = source
          { table = Coefficients (Map.singleton (Good 1, SectorId 1) (0 / 0)) }
    run <- runOf 0 0
    case inputRequirements (table broken) (SectorId 1) of
      Left _ -> pure ()
      Right _ -> expectationFailure "fixture did not reject its input requirement"
    case runModel @Leontief broken run mempty of
      Left problem -> show problem `shouldContain` "producible: invalid input requirement"
      Right _ -> expectationFailure "malformed requirement was accepted"
