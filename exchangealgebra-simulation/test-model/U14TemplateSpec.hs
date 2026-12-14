-- | U14 template fixtures F-51 and laws P-45/P-46 (Definition 6.16.3).
-- Document sectors/goods 1/2 correspond to code SectorId 0/1 and Good 0/1.
-- Test layer: independent literal capacities and binary64 observations.
module U14TemplateSpec (u14TemplateSpec) where

import Control.Monad (forM_)
import qualified Data.Bifunctor as Bifunctor
import GHC.Float (castDoubleToWord64)
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import qualified Test.QuickCheck as QC
import KitFixture (requireRight)
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( ProductionBound(..)
                             , ProductionDecision(..)
                             , decideProduction
                             , producibleFrom )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import ExchangeAlgebra.Simulation.Template.InputOutput.Capital
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology hiding (coefficients)
import ExchangeAlgebra.Simulation.Types (NumericError(..))

------------------------------------------------------------------
-- * Independent law inputs
------------------------------------------------------------------

-- | Valid checked stocks with finite dyadic values; empty and unconstrained cases are included.
productionInputs :: QC.Gen (QuantityFloor, Quantity, TechnologyPolicy AccountKey, [InputStock])
productionInputs = do
  floor' <- (/ 8) . fromIntegral <$> QC.chooseInt (0, 32)
  plan   <- (/ 8) . fromIntegral <$> QC.chooseInt (-64, 1024)

  values <- QC.listOf $ (,) <$> QC.elements [0.125, 0.25, 0.5, 1, 2]
                           <*> QC.chooseInt (-64, 1024)

  free   <- QC.arbitrary

  let coefficients :: Either TechnologyError Coefficients
      coefficients = mkCoefficients []

      stocks :: Either String [InputStock]
      stocks = traverse makeStock (zip [0..] values)

  case (coefficients, stocks) of
    (Right table, Right checked) -> pure (floor', plan, technology free table, checked)
    _                           -> productionInputs

  where
    technology :: Bool -> Coefficients -> TechnologyPolicy AccountKey
    technology True  = unconstrained
    technology False = leontief

    makeStock :: (Int, (InputCoefficient, Int)) -> Either String InputStock
    makeStock (index, (coefficient', quantity)) = do
      requirement <- Bifunctor.first show
                   $ mkInputRequirement (Good index) (SectorId 0) coefficient'

      Bifunctor.first show $ inputStock requirement (fromIntegral quantity / 8)

-- | P-45 observes raw/output bits and the passed capacities, for both standard technologies.
productionBits :: QuantityFloor
               -> Quantity
               -> TechnologyPolicy AccountKey
               -> [InputStock]
               -> Bool
productionBits floor' plan technology stocks =
  castDoubleToWord64 (pdRaw decision) == castDoubleToWord64 expected
  && castDoubleToWord64 (pdOutput decision) == castDoubleToWord64 (aboveFloor floor' expected)
  && pdMaterial decision == material
  && pdEquipment decision == EquipmentUnbounded
  where
    material :: Capacity
    material = capacity technology stocks

    expected :: Quantity
    expected = producibleFrom technology stocks plan

    decision :: ProductionDecision
    decision = decideProduction floor'
                                plan
                                material
                                EquipmentUnbounded

-- | P-46 uses one to five suppliers and deliberately repeated binary-exact capacities.
equipmentLaw :: QC.Property
equipmentLaw = QC.forAll inputs $ \candidates ->
  QC.forAll (QC.shuffle candidates) $ \permuted ->
    case traverse makeNeed candidates of
      Left problem  -> QC.counterexample (show problem) False
      Right checked -> case traverse makeNeed permuted of
        Left problem    -> QC.counterexample (show problem) False
        Right reordered -> QC.conjoin
          [ equipmentCapacity checked QC.=== equipmentCapacity reordered
          , equipmentCapacity checked QC.=== Right (oracle candidates) ]

  where
    inputs :: QC.Gen [(SectorId, Double, Quantity)]
    inputs = do
      count <- QC.chooseInt (1, 5)
      traverse candidate [1..count]

    candidate :: Int -> QC.Gen (SectorId, Double, Quantity)
    candidate index = (,,) (SectorId index)
      <$> QC.elements [0.125, 0.25, 0.5, 1, 2]
      <*> (fromIntegral <$> QC.chooseInt (0, 64))

    makeNeed :: (SectorId, Double, Quantity) -> Either CapitalError (EquipmentNeed, Quantity)
    makeNeed (supplier, coefficient', stock) = do
      need <- mkEquipmentNeed (Good 0)
                              (SectorId 0)
                              supplier
                              1
                              coefficient'

      pure (need, stock)

    -- Independent pair ordering: quantity first, then supplier number.
    oracle :: [(SectorId, Double, Quantity)] -> EquipmentCapacity
    oracle candidates = case [(stock / coefficient', supplier)
                             | (supplier, coefficient', stock) <- candidates] of
      []     -> EquipmentUnbounded
      x : xs -> let (quantity, supplier) = foldr min x xs
                in EquipmentBound quantity supplier

------------------------------------------------------------------
-- * Acceptance cases
------------------------------------------------------------------

-- | Literal fixtures specify ties, floors, saturation, and non-finite failure separately.
u14TemplateSpec :: Spec
u14TemplateSpec = describe "U14 template" $ do
  forM_ [ (0.5, Finite 2 (Good 1), EquipmentBound 3 (SectorId 1), 1
         , 0.5, 0, BoundByPlan, True)
        , (10, Finite 6 (Good 1), EquipmentBound 8 (SectorId 1), 0
         , 6, 6, BoundByMaterial (Good 1), False)
        , (10, Unbounded, EquipmentBound 4 (SectorId 0), 0
         , 4, 4, BoundByEquipment (SectorId 0), False)
        , (5, Finite 5 (Good 1), EquipmentBound 5 (SectorId 0), 0
         , 5, 5, BoundByPlan, False)
        , (5, Finite 4 (Good 1), EquipmentBound 4 (SectorId 0), 0
         , 4, 4, BoundByMaterial (Good 1), False) ] $
    \(plan, material, equipment, floor', raw, output, bound, floored) ->
      it ("F-51 production " <> show (plan, material, equipment)) $ do
        let decision :: ProductionDecision
            decision = decideProduction floor'
                                        plan
                                        material
                                        equipment

        (pdRaw decision, pdOutput decision, pdBound decision, pdFloored decision)
          `shouldBe` (raw, output, bound, floored)
        pdMaterial decision `shouldBe` material
        pdEquipment decision `shouldBe` equipment

  it "F-51 equipment ties use the lower supplier" $ do
    first <- requireRight $ mkEquipmentNeed (Good 0)
                                            (SectorId 0)
                                            (SectorId 1)
                                            1
                                            0.5

    second <- requireRight $ mkEquipmentNeed (Good 1)
                                             (SectorId 0)
                                             (SectorId 0)
                                             1
                                             2

    needPerUnit second `shouldBe` 2

    equipmentCapacity [(first, 3), (second, 12)]
      `shouldBe` Right (EquipmentBound 6 (SectorId 0))

    equipmentCapacity [(second, 12), (first, 3)]
      `shouldBe` Right (EquipmentBound 6 (SectorId 0))

    equipmentCapacity [(first, -3)] `shouldBe` Right (EquipmentBound 0 (SectorId 1))
    equipmentCapacity [] `shouldBe` Right EquipmentUnbounded
    equipmentCapacity [(first, 0 / 0)] `shouldBe` Left NotFinite

  it "F-51 overflowing quotient is unbounded" $ do
    need <- requireRight $ mkEquipmentNeed (Good 0)
                                           (SectorId 0)
                                           (SectorId 1)
                                           1
                                           1e-10

    equipmentCapacity [(need, 1e308)] `shouldBe` Right EquipmentUnbounded

  prop "P-45 default production preserves every bit" $
    QC.forAllBlind productionInputs $ \(floor', plan, technology, stocks) ->
      productionBits floor'
                     plan
                     technology
                     stocks

  forM_ [("NaN", 0 / 0), ("positive zero", 0), ("negative zero", -0)] $ \(label, plan) ->
    it ("P-45 explicit " <> label) $ do
      coefficients <- requireRight (mkCoefficients [])

      requirement <- requireRight $ mkInputRequirement (Good 0) (SectorId 1) 0.5
      stocks <- traverse (requireRight . inputStock requirement) [0, 2]
      forM_ [leontief coefficients, unconstrained coefficients] $ \technology ->
        forM_ ([] : map (:[]) stocks) $ \inputs ->
          productionBits 0
                         plan
                         technology
                         inputs `shouldBe` True

  prop "P-46 permutation and lower-supplier tie law" equipmentLaw
