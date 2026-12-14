-- | Checks capital identifier boundaries and sparse parameter validation.
module CapitalValidationSpec (capitalValidationSpec) where

import BoundaryFixture (negativeNumbers, shouldAccept)
import ExchangeAlgebra.Simulation.Template.InputOutput.Capital
    ( mkCapitalCoefficients,
      mkDepreciationRates,
      CapitalError(NegativeCapitalGood, NegativeCapitalSector) )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Good(..), SectorId(..))
import Test.Hspec ( shouldBe, describe, it, Spec )
import qualified Data.Map.Strict as Map (singleton)

capitalValidationSpec :: Test.Hspec.Spec
capitalValidationSpec = do
  capitalSpec

capitalSpec :: Spec
capitalSpec = describe "capital identifiers" $ do
  it "checks all kpCoefficients keys before dropping zero entries" $ do
    mapM_ (\number -> do
      mkCapitalCoefficients [(Good number, SectorId 1, 0)]
        `shouldBe` Left (NegativeCapitalGood (Good number))
      mkCapitalCoefficients [(Good 1, SectorId number, 0)]
        `shouldBe` Left (NegativeCapitalSector (SectorId number))) negativeNumbers
    shouldAccept (mkCapitalCoefficients [(Good 0, SectorId 0, 0)])

  it "checks every kpRates key, including unused surplus rates" $ do
    mapM_ (\number ->
      mkDepreciationRates (Map.singleton (Good number) 0)
        `shouldBe` Left (NegativeCapitalGood (Good number))) negativeNumbers
    shouldAccept (mkDepreciationRates (Map.singleton (Good 0) 0))

