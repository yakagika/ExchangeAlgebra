{-# LANGUAGE ScopedTypeVariables #-}

-- | Check allocation bounds and sufficient-supply agreement for the three trade policies.
-- Start with 'allocationSpec' for the examples and 'allocationLawHolds' for the tolerances.
module AllocationSpec (allocationSpec) where

import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import GHC.Float (castDoubleToWord64, castWord64ToDouble)
import Test.Hspec
  ( Spec
  , describe
  , it
  , shouldBe
  )
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck
  ( Gen
  , NonNegative(NonNegative)
  , Property
  , arbitrary
  , checkCoverage
  , chooseInt
  , chooseInteger
  , counterexample
  , cover
  , elements
  , forAll
  , frequency
  , listOf
  , suchThat
  )

import ExchangeAlgebra.Simulation.Template.Trade.Allocation
  ( Allocation(allocate)
  , priorityProportional
  , proportional
  , unbounded
  )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Quantity)

-- | The smallest positive amount the proportional policies distinguish from 0, 2^-511
-- (Definition 6.2.1).
negligibleAmount :: Quantity
negligibleAmount = 2 ^^ (-511 :: Int)

-- | Non-negative finite allocation inputs over the proportional policies' [0, 2^500] domain:
-- zero, the smallest subnormal and 2^-512 that the policies count as 0, the boundaries
-- 2^-511 and 2^500, small dyadics, and normalized dyadics spanning exponents -600 through 499.
allocationQuantity :: Gen Quantity
allocationQuantity = frequency
  [ (2, elements [ 0
                 , encodeFloat 1 (-1074)
                 , 2 ^^ (-512 :: Int)
                 , negligibleAmount
                 , 2 ** 500 ])
  , (3, (/ 8) . fromIntegral <$> chooseInt (0, 1024))
  , (4, encodeFloat <$> mantissa <*> chooseInt (-152, 447))
  , (1, encodeFloat <$> mantissa <*> chooseInt (-652, -153)) ]
  where
    -- Normalized Double mantissas, 53 significant bits.
    mantissa :: Gen Integer
    mantissa = chooseInteger (2 ^ (52 :: Int), 2 ^ (53 :: Int) - 1)

-- | Supply and orders for the allocation laws: an independent supply, or a supply equal to the
-- orders' Double sum or one unit in the last place beside it, where sufficient supply just
-- holds or just fails and the priority policy's remainder loses its leading digits.
allocationInputs :: Gen (Quantity, Map Int Quantity)
allocationInputs = frequency
  [ (2, (,) <$> allocationQuantity <*> demands)
  , (1, do orders <- demands `suchThat` (\values -> sum (Map.elems values) <= 2 ** 500)
           supply <- elements
                  $ besideSum
                  $ sum
                  $ Map.elems orders
           pure (supply, orders)) ]
  where
    -- Orders keyed by generated customers, each within the allocation domain.
    demands :: Gen (Map Int Quantity)
    demands = Map.fromList <$> listOf ((,) <$> arbitrary <*> allocationQuantity)

-- | A non-negative sum and its neighbors one unit in the last place away, within [0, 2^500].
besideSum :: Quantity -> [Quantity]
besideSum total = filter (\x -> x >= 0 && x <= 2 ** 500) [stepUlp (-1), total, stepUlp 1]
  where
    -- The adjacent Double; a zero sum has no smaller non-negative neighbor.
    stepUlp :: Integer -> Quantity
    stepUlp step
      | total == 0 && step < 0 = 0
      | otherwise              = castWord64ToDouble
                               $ fromInteger
                               $ toInteger (castDoubleToWord64 total) + step

-- | Exact small integer orders, with positive first demand and supply no greater than it.
priorityInputs :: Gen (Int, Int, Int)
priorityInputs = do
  first  <- chooseInt (1, 1000)
  second <- chooseInt (0, 1000)
  supply <- chooseInt (0, first)
  pure (first, second, supply)

-- | Sum the orders that count toward the sufficient-supply premise in exact arithmetic.
countedTotal :: Map key Quantity -> Rational
countedTotal = sum . map toRational . filter (>= negligibleAmount) . Map.elems

-- | Check that both groups have counted orders and the first group can fill its orders.
-- Use the Double sum of those orders to check whether the second group can use the
-- remainder. Compare the exact remainder with the second group's demand for the shortage.
priorityCoverage :: (Int -> Bool)
                 -> Quantity
                 -> Map Int Quantity
                 -> Property
                 -> Property
priorityCoverage fromRemainder supply demands =
  cover 15 reachesSecond "positive remainder for the second group"
  . cover 7 (reachesSecond && remainder < secondTotal) "second group short of supply"
  where
    first, second :: Map Int Quantity
    (second, first) = Map.partitionWithKey (\key _ -> fromRemainder key) demands

    firstTotal, secondTotal, remainder :: Rational
    firstTotal  = countedTotal first
    secondTotal = countedTotal second
    remainder   = toRational supply - firstTotal

    firstSum :: Quantity
    firstSum = sum
             $ filter (>= negligibleAmount)
             $ Map.elems first

    reachesSecond :: Bool
    reachesSecond = firstTotal > 0
                 && secondTotal > 0
                 && remainder > 0
                 && supply - firstSum >= negligibleAmount

-- | Check the order bounds and sufficient-supply agreement for all three policies.
-- Only bounded policies have a supply ceiling. For priority allocation the predicate
-- identifies the keys that receive a share of the remainder.
lawsAllocation :: Bool -> Maybe (Int -> Bool) -> Allocation Int -> Property
lawsAllocation bounded secondGroup policy =
  checkCoverage $ forAll allocationInputs $ \(supply, demands) ->
    let total :: Rational
        total = countedTotal demands

        orders :: [Quantity]
        orders = Map.elems demands

        orderSum :: Quantity
        orderSum = sum orders

        result :: Map Int Quantity
        result = allocate policy supply demands
    in cover 50 (total > toRational supply) "insufficient supply"
     $ cover 8 (total > 0 && total <= toRational supply) "sufficient supply for counted orders"
     $ cover 40 (any (\order -> order > 0 && order < negligibleAmount) orders)
                "positive order below 2^-511"
     $ cover 20 (supply `elem` besideSum orderSum) "supply within one ulp of the order sum"
     $ maybe id (\predicate -> priorityCoverage predicate supply demands) secondGroup
     $ counterexample (show (supply, demands, result))
     $ allocationLawHolds bounded (maybe (const False) id secondGroup) supply demands result

-- | Whether one allocation satisfies the law bundle of 'lawsAllocation' (Laws 6.2.1 and 6.15.1).
--
-- With n orders, the denominator and result sums each incur O(n epsilon) relative error;
-- each share adds a multiplication and a division. Use tau = 4 (n + 2) epsilon times supply
-- for the supply bound, and times each order for sufficient-supply agreement, where
-- epsilon = 2^-52 is Double machine epsilon. The policies count amounts below 2^-511 as 0,
-- so an order below 2^-511 may receive 0 and the sufficient-supply premise sums only the
-- orders at least 2^-511: a policy that kept an uncounted order in a denominator could fill
-- the counted orders short and fail the agreement. Every product of two counted positive amounts
-- is at least 2^-1022 and normal, and a subnormal share's absolute rounding error, at most
-- 2^-1075, is the unit roundoff times 2^-1022, so tau covers it too.
--
-- A second-group key fills from the remainder s' = max 0 (s - sum_{G_1} X). The Double sum of
-- the first group's fulfillments carries an absolute error that does not shrink with s', so s'
-- can fall short of s - sum_{G_1} O by up to tau s, and a remainder below 2^-511 counts as 0.
-- The second-group agreement is therefore, with exact sums,
--
-- > |X_k - O_k| <= tau O_k + (tau s + 2^-511) O_k / sum_{k' in G_2} O_k'
--
-- a relative bound when the second group's total is large against tau s, and an absolute
-- bound in units of supply otherwise. The premise and the tolerances use exact Rational
-- arithmetic, so the tolerances do not underflow.
allocationLawHolds :: forall k. Ord k
                   => Bool
                   -> (k -> Bool)
                   -> Quantity
                   -> Map k Quantity
                   -> Map k Quantity
                   -> Bool
allocationLawHolds bounded fromRemainder supply demands result =
  sameKeys && withinOrder && withinSupply && exactWhenEnough
  where
    tolerance :: Double
    tolerance = 4 * fromIntegral (Map.size demands + 2) * 2 ** (-52)

    -- Every ordered key stays in the result, also when supply is short.
    sameKeys :: Bool
    sameKeys = Map.keysSet result == Map.keysSet demands

    withinOrder :: Bool
    withinOrder = and
      [ x >= 0 && x <= Map.findWithDefault 0 key demands
      | (key, x) <- Map.toList result ]

    withinSupply :: Bool
    withinSupply = not bounded
      || sum (Map.elems result) <= supply + tolerance * supply

    -- tau and the counted second-group total sum_{G_2} O, exact.
    tau, secondTotal :: Rational
    tau         = toRational tolerance
    secondTotal = countedTotal (Map.filterWithKey (\key _ -> fromRemainder key) demands)

    -- The agreement tolerance for one key with a counted order.
    agreement :: k -> Quantity -> Rational
    agreement key order
      | fromRemainder key = tau * toRational order
                          + (tau * toRational supply + toRational negligibleAmount)
                          * toRational order / secondTotal
      | otherwise         = tau * toRational order

    exactWhenEnough :: Bool
    exactWhenEnough = countedTotal demands > toRational supply
      || and
        [ order < negligibleAmount
            || abs (toRational x - toRational order) <= agreement key order
        | (key, x) <- Map.toList result
        , let order = Map.findWithDefault 0 key demands ]

-- | Exercise the public policies on generated orders and fixed floating-point boundaries.
allocationSpec :: Spec
allocationSpec = describe "Trade allocation" $ do
  prop "unbounded fills every nonnegative order in full" $
    \(NonNegative supply) rawOrders ->
      let orders :: Map Int Quantity
          orders = Map.map abs rawOrders

          result :: Map Int Quantity
          result = allocate unbounded supply orders
      in result == orders && all (>= 0) (Map.elems result)

  prop "unbounded satisfies the allocation laws without a supply ceiling" $
    lawsAllocation False Nothing unbounded

  prop "proportional satisfies the allocation laws with a supply ceiling" $
    lawsAllocation True Nothing proportional

  it "proportional splits 2^500 equally between two orders of 2^500" $ do
    let upper :: Quantity
        upper = 2 ** 500

        orders :: Map Int Quantity
        orders = Map.fromList [(0, upper), (1, upper)]

    allocate proportional upper orders `shouldBe`
      Map.fromList [(0, upper / 2), (1, upper / 2)]

  it "priority allocation fills even keys first at supplies of 48, 96, and 160" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [(0, 32), (2, 32), (1, 16), (3, 48)]

        expected :: [Quantity] -> Map Int Quantity
        expected amounts = Map.fromList (zip [0, 2, 1, 3] amounts)

        policy :: Allocation Int
        policy = priorityProportional even

    allocate policy 48 orders `shouldBe` expected [24, 24, 0, 0]
    allocate policy 96 orders `shouldBe` expected [32, 32, 8, 24]
    allocate proportional 96 orders `shouldBe` expected [24, 24, 12, 36]
    allocate policy 160 orders `shouldBe` orders

  prop "priorityProportional satisfies the allocation laws with a supply ceiling (Law 6.15.1)" $
    lawsAllocation True (Just odd) (priorityProportional even)

  prop "Law 6.15.1 leaves the second group zero when the first exhausts supply" $
    forAll priorityInputs $ \(first, second, supply) ->
      let orders :: Map Int Quantity
          orders = Map.fromList [(0, fromIntegral first), (1, fromIntegral second)]

          result :: Map Int Quantity
          result = allocate (priorityProportional even) (fromIntegral supply) orders
      in Map.lookup 1 result == Just 0

  it "Law 6.15.1 allows a zero remainder when the sum of the first group rounds up" $ do
    let first, second :: Quantity
        first  = 1
        second = 2 ^^ (-53 :: Int) + 2 ^^ (-105 :: Int)

        orders :: Map Int Quantity
        orders = Map.fromList [(1, 2 ^^ (-90 :: Int)), (2, first), (4, second)]

        supply :: Quantity
        supply = first + second

        result :: Map Int Quantity
        result = allocate (priorityProportional even) supply orders

    result `shouldBe` Map.fromList [(1, 0), (2, first), (4, second)]

    allocationLawHolds True
                       odd
                       supply
                       orders
                       result `shouldBe` True

  it "Law 6.15.1 allows a shortfall from subtracting the first group" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [ (0, 301.7)
                              , (1, 10.070000000000004)
                              , (2, 252.69999999999996)
                              , (4, 401.3) ]

        -- The orders' Double sum in key order, the supply of a steady initial state.
        supply :: Quantity
        supply = sum (Map.elems orders)

        result :: Map Int Quantity
        result = allocate (priorityProportional even) supply orders

    result `shouldBe` Map.insert 1 10.069999999999936 orders

    allocationLawHolds True
                       odd
                       supply
                       orders
                       result `shouldBe` True

  it "Definition 6.2.1 counts a supply or order below 2^-511 as 0" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [ (0, encodeFloat 1 (-1074))
                              , (1, negligibleAmount / 2)
                              , (2, negligibleAmount)
                              , (3, 1) ]

        result :: Map Int Quantity
        result = allocate proportional 2 orders

    result `shouldBe` Map.fromList [(0, 0), (1, 0), (2, negligibleAmount), (3, 1)]

    allocationLawHolds True
                       (const False)
                       2
                       orders
                       result `shouldBe` True

    allocate proportional (negligibleAmount / 2) orders `shouldBe` Map.map (const 0) orders

  it "Law 6.2.1 compares sufficient supply with the counted orders only" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [(0, negligibleAmount), (1, negligibleAmount / 2)]

        -- Including the uncounted order in the denominator gives 2L/3 for an order of L.
        shortened :: Map Int Quantity
        shortened = Map.fromList [ (0, negligibleAmount * negligibleAmount
                                     / (negligibleAmount + negligibleAmount / 2))
                                , (1, 0) ]

    allocate proportional negligibleAmount orders `shouldBe`
      Map.fromList [(0, negligibleAmount), (1, 0)]

    allocationLawHolds True
                       (const False)
                       negligibleAmount
                       orders
                       shortened `shouldBe` False

  it "Law 6.2.1 holds where a share underflows to 0" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [(0, negligibleAmount), (1, 2 ** 500)]

        result :: Map Int Quantity
        result = allocate proportional negligibleAmount orders

    result `shouldBe` Map.fromList [(0, 0), (1, negligibleAmount)]

    allocationLawHolds True
                       (const False)
                       negligibleAmount
                       orders
                       result `shouldBe` True

  it "Law 6.15.1 counts a second-group remainder below 2^-511 as 0" $ do
    let orders :: Map Int Quantity
        orders = Map.fromList [(0, negligibleAmount), (1, 1.5 * negligibleAmount)]

        -- The first group leaves the remainder 2^-563, below 2^-511.
        supply :: Quantity
        supply = negligibleAmount + 2 ^^ (-563 :: Int)

        result :: Map Int Quantity
        result = allocate (priorityProportional even) supply orders

    result `shouldBe` Map.fromList [(0, negligibleAmount), (1, 0)]

    allocationLawHolds True
                       odd
                       supply
                       orders
                       result `shouldBe` True
