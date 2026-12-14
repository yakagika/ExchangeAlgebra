{-# LANGUAGE OverloadedStrings #-}
-- | Laws 1--12 of the R6a coefficient-table contract. Generated tests use finite non-negative
-- entries; fixed fixtures assert their own prerequisites and compare exact Rational sums.
module CoefficientTableSpec (coefficientTableSpec) where

import Data.List (mapAccumL)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import System.Random (uniformR)
import Test.Hspec
import Test.QuickCheck (choose, forAll, property)

import ExchangeAlgebra.Simulation.Random (Seed, setupGenerator)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good(..), InputCoefficient
                                                           , SectorId(..) )
import ExchangeAlgebra.Simulation.Template.InputOutput.CoefficientTable
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductMap
                                  , mkProductMap
                                  , productEntries)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients(..)
                                      , TechnologyError(..)
                                      , coefficient
                                      , inputsOf)
import KitFixture (fixtureProducts, requireRight)

-- | Identity producers whose identifiers need not start at zero.
productsFor :: [Int] -> ProductMap
productsFor = fixtureProducts . Set.fromList . map SectorId

-- | Independent draw oracle: one generator per sector identifier, in producer row order.
drawsFor :: Seed -> ProductMap -> SectorId -> [(Good, Double)]
drawsFor seed products (SectorId stream) = snd $
  mapAccumL (\generator good ->
              let (value, next) = uniformR (0, 1) generator
              in (next, (good, value)))
            (setupGenerator seed "coefficients" stream)
            (map snd (productEntries products))

-- | Exact normalization oracle with no threshold (all generated draws are retained).
normalized :: InputCoefficient -> [(Good, Double)] -> [(Good, InputCoefficient)]
normalized columnSum draws =
  [(good, fromRational (toRational columnSum * toRational value / total))
  | (good, value) <- draws]
  where
    total :: Rational
    total = sum (map (toRational . snd) draws)

-- | Read a complete column in producer row order, including absent zero entries.
columnValues :: ProductMap -> Coefficients -> SectorId -> [InputCoefficient]
columnValues products table sector =
  [coefficient table good sector | (_, good) <- productEntries products]

-- | Check the exact error bound from the per-coefficient single rounding contract.
withinColumnBound :: InputCoefficient -> Int -> Map.Map Good InputCoefficient -> Bool
withinColumnBound columnSum count column =
  abs (sum (map toRational (Map.elems column)) - toRational columnSum) <=
    (2 ^^ (-53 :: Int)) * toRational columnSum
    + toRational count * (2 ^^ (-1075 :: Int))

-- | Fixed inputs and generated finite inputs distinguish axis, validation, and rounding errors.
coefficientTableSpec :: Spec
coefficientTableSpec = describe "R6a coefficient table laws" $ do
  it "law 1 uses producer row order and preserves asymmetric positive entries" $ do
    products <- requireRight $ mkProductMap (Set.fromList [SectorId 1, SectorId 2])
      (Map.fromList [(SectorId 1, Good 2), (SectorId 2, Good 1)])
    table <- requireRight (coefficientsFromRows products [[0.2, 0.3], [0, 0.4]])
    table `shouldBe` Coefficients (Map.fromList
      [((Good 2, SectorId 1), 0.2), ((Good 2, SectorId 2), 0.3)
      ,((Good 1, SectorId 2), 0.4)])

  it "law 1 maps generated finite rows without storing zeros" $ property $
    forAll (choose (0, 1 :: Double)) $ \value ->
      coefficientsFromRows (productsFor [1, 2]) [[value, 0], [0, value]] ==
        Right (Coefficients (Map.fromList
          [((Good n, SectorId n), value) | n <- [1, 2], value > 0]))

  it "law 2 rejects an empty domain before row shape or elements" $
    coefficientsFromRows (productsFor []) [[-1]] `shouldBe` Left NoSector

  it "law 2 rejects the smallest shared good before row count" $ do
    products <- requireRight $ mkProductMap (Set.fromList (map SectorId [1..4]))
      (Map.fromList [(SectorId 1, Good 2), (SectorId 2, Good 2)
                   ,(SectorId 3, Good 1), (SectorId 4, Good 1)])
    coefficientsFromRows products [] `shouldBe`
      Left (SharedGood (Good 1) (Set.fromList [SectorId 3, SectorId 4]))

  it "law 2 checks row count then every row length before any element" $ do
    coefficientsFromRows (productsFor [1, 2]) [[-1]] `shouldBe` Left (RowCount 2 1)
    coefficientsFromRows (productsFor [1, 2]) [[-1, 0], [0]] `shouldBe`
      Left (RowLength (Good 2) 2 1)
    coefficientsFromRows (productsFor [1, 2]) [[0], [0]] `shouldBe`
      Left (RowLength (Good 1) 2 1)

  it "law 2 rejects elements in row-major order, with finiteness first" $ do
    coefficientsFromRows (productsFor [1, 2]) [[0, -1], [-2, 0]] `shouldBe`
      Left (ElementRejected (NegativeCoefficient (Good 1) (SectorId 2) (-1)))
    coefficientsFromRows (productsFor [1]) [[-1/0]] `shouldBe`
      Left (ElementRejected (NotFiniteCoefficient (Good 1) (SectorId 1)))
    coefficientsFromRows (productsFor [1]) [[0/0]] `shouldBe`
      Left (ElementRejected (NotFiniteCoefficient (Good 1) (SectorId 1)))

  it "law 3 treats zero and one based identifiers alike" $ do
    Coefficients zero <- requireRight (coefficientsFromRows (productsFor [0, 1])
      [[0.2, 0.3], [0.4, 0]])
    Coefficients one <- requireRight (coefficientsFromRows (productsFor [1, 2])
      [[0.2, 0.3], [0.4, 0]])
    Map.mapKeys (\(Good g, SectorId s) -> (Good (g+1), SectorId (s+1))) zero `shouldBe` one

  it "law 4 checks domain and shared goods before numeric fields" $ do
    isNoSector (randomTable (productsFor []) (-1) 1) `shouldBe` True
    products <- requireRight $ mkProductMap (Set.fromList [SectorId 1, SectorId 2])
      (Map.fromList [(SectorId 1, Good 1), (SectorId 2, Good 1)])
    isShared (randomTable products (-1) 1) `shouldBe` True

  it "law 4 accepts zero and the smallest normal sum, and threshold zero" $ do
    isRight (randomTable (productsFor [1]) 0 0) `shouldBe` True
    isRight (randomTable (productsFor [1]) (fromRational (1 / 2 ^ (1022 :: Int))) 0) `shouldBe` True

  it "law 4 rejects invalid sums before thresholds" $ do
    mapM_ (\value -> isColumnRejected (randomTable (productsFor [1]) value 1)
      `shouldBe` True) [2 ** (-1074), -1, 0/0, 1/0, -1/0]
    mapM_ (\value -> isThresholdRejected (randomTable (productsFor [1]) 0.5 value)
      `shouldBe` True) [1, -1, 0/0, 1/0]

  it "law 5 is deterministic for generated seeds" $ property $
    forAll (choose (0, 10000 :: Int)) $ \seed -> case randomTable (productsFor [1, 2, 3]) 0.6 0.2 of
      Left _     -> False
      Right spec -> randomCoefficients seed spec == randomCoefficients seed spec

  it "law 6 stores no entries for a zero column sum" $ do
    spec <- requireRight (randomTable (productsFor [1..21]) 0 0)
    randomCoefficients 7 spec `shouldBe` Coefficients Map.empty

  it "laws 6 and 7 keep positive columns within the exact rounding bound and domain" $
    property $ forAll (choose (0, 10000 :: Int)) $ \seed ->
      forAll (choose (0.1, 1 :: Double)) $ \columnSum ->
        case randomTable (productsFor [1..21]) columnSum 0.3 of
          Left _ -> False
          Right spec ->
            let table@(Coefficients values) = randomCoefficients seed spec
            in all (\sector -> let column = inputsOf table sector
                               in not (Map.null column) && withinColumnBound columnSum 21 column)
                   (map SectorId [1..21])
               && all (\((Good good, SectorId sector), value) ->
                         good >= 1 && good <= 21 && sector >= 1 && sector <= 21 && value > 0)
                      (Map.toAscList values)

  it "law 6 keeps the smallest normal sum non-empty for 21 producers" $ do
    let columnSum = fromRational (1 / 2 ^ (1022 :: Int))
    spec <- requireRight (randomTable (productsFor [1..21]) columnSum 0)
    let table = randomCoefficients 7 spec
    mapM_ (\sector -> do
      let column = inputsOf table sector
      column `shouldSatisfy` (not . Map.null)
      withinColumnBound columnSum 21 column `shouldBe` True) (map SectorId [1..21])

  it "law 8 uses sector identifiers independently of column positions" $ do
    let left = productsFor [1, 2, 3]
        right = productsFor [0, 1, 2]
    leftSpec <- requireRight (randomTable left 0.6 0)
    rightSpec <- requireRight (randomTable right 0.6 0)
    mapM_ (\sector -> columnValues left (randomCoefficients 13 leftSpec) sector
      `shouldBe` columnValues right (randomCoefficients 13 rightSpec) sector)
      [SectorId 1, SectorId 2]

  it "law 8 golden uses exact rational products and one rounding" $ do
    let products = productsFor [5, 7]
        seed = 2
        columnSum = 0.6
        draws = drawsFor seed products (SectorId 7)
        exact = normalized columnSum draws
        double = [(good, columnSum * value / sum (map snd draws)) | (good, value) <- draws]
    exact `shouldNotBe` double
    spec <- requireRight (randomTable products columnSum 0)
    columnValues products (randomCoefficients seed spec) (SectorId 7)
      `shouldBe` map snd exact

  it "law 9 retains every positive draw when threshold is zero" $ do
    let products = productsFor [1..21]
        seed = 7
    spec <- requireRight (randomTable products 0.5 0)
    let table = randomCoefficients seed spec
    mapM_ (\sector -> Map.keys (inputsOf table sector) `shouldBe`
      [good | (good, draw) <- drawsFor seed products sector, draw > 0]) (map SectorId [1..21])

  it "law 10 retains precisely the largest draw below the threshold" $ do
    let products = productsFor [5, 7]
        seed = 2
        threshold = 1 - 2 ** (-53)
    spec <- requireRight (randomTable products 0.5 threshold)
    let table = randomCoefficients seed spec
    mapM_ (\sector -> do
      let draws = drawsFor seed products sector
          maxima = [good | (good, draw) <- draws, all ((<= draw) . snd) draws]
      all ((< threshold) . snd) draws `shouldBe` True
      length (filter ((> 0) . snd) (normalized 0.5 draws)) `shouldSatisfy` (>= 2)
      maxima `shouldSatisfy` (not . elem (Good 5))
      Map.toAscList (inputsOf table sector) `shouldBe` [(good, 0.5) | good <- take 1 maxima])
      [SectorId 5, SectorId 7]

  it "law 11 returns productive tables unchanged, including the empty table" $ do
    productive (Coefficients Map.empty) `shouldBe` Right (Coefficients Map.empty)
    let table = Coefficients (Map.fromList [((Good 1, SectorId 1), 0.6)])
    productive table `shouldBe` Right table

  it "law 11 checks the smallest failing sector and includes imported inputs" $ do
    productive (Coefficients (Map.fromList
      [((Good 1, SectorId 2), 1), ((Good 1, SectorId 1), 0.6)
      ,((Good 85, SectorId 1), 0.5)])) `shouldBe` Left (NotProductive (SectorId 1) 1.1)

  it "law 11 uses a strict exact sum rather than the rounded left fold" $ do
    let values = [0.5, 0.5 - 2 ** (-53), 2 ** (-54)] :: [Double]
        table = Coefficients (Map.fromList
          [((Good good, SectorId 1), value) | (good, value) <- zip [1..3] values])
    sum (map toRational values) `shouldBe` 1 - 2 ^^ (-54 :: Int)
    foldl (+) 0 values `shouldBe` 1
    productive table `shouldBe` Right table

  it "law 12 rejects a negative element before a cancelled column sum" $
    productive (Coefficients (Map.fromList
      [((Good 1, SectorId 1), -0.5), ((Good 2, SectorId 1), 1)])) `shouldBe`
      Left (ElementRejected (NegativeCoefficient (Good 1) (SectorId 1) (-0.5)))

  it "law 12 rejects NaN and negative infinity before column sums" $ do
    mapM_ (\value -> productive (Coefficients (Map.singleton (Good 1, SectorId 1) value))
      `shouldBe` Left (ElementRejected (NotFiniteCoefficient (Good 1) (SectorId 1)))) [0/0, -1/0]

  it "law 12 chooses the first invalid key in good and sector order" $
    productive (Coefficients (Map.fromList
      [((Good 2, SectorId 0), 0/0), ((Good 1, SectorId 2), -2)
      ,((Good 1, SectorId 1), -1)])) `shouldBe`
      Left (ElementRejected (NegativeCoefficient (Good 1) (SectorId 1) (-1)))
  where
    isRight :: Either a b -> Bool
    isRight (Right _) = True
    isRight _         = False

    isNoSector :: Either TableError a -> Bool
    isNoSector (Left NoSector) = True
    isNoSector _              = False

    isShared :: Either TableError a -> Bool
    isShared (Left (SharedGood _ _)) = True
    isShared _                       = False

    isColumnRejected :: Either TableError a -> Bool
    isColumnRejected (Left (ColumnSumRejected _)) = True
    isColumnRejected _                           = False

    isThresholdRejected :: Either TableError a -> Bool
    isThresholdRejected (Left (ThresholdOutsideUnit _)) = True
    isThresholdRejected _                              = False
