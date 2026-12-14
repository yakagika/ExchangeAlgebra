-- | Shared negative identifiers and typed assertions for template boundary checks.
module BoundaryFixture
  ( negativeNumbers
  , shouldReject
  , shouldAccept
  ) where

import Test.Hspec (Expectation, expectationFailure, shouldBe)

-- | Both negative values used to distinguish the wildcard sentinel from the wider invalid domain.
negativeNumbers :: [Int]
negativeNumbers = [-1, -2]

-- | Checks one typed construction failure without needing Show or Eq on the successful value.
shouldReject :: (Eq e, Show e) => e -> Either e a -> Expectation
shouldReject expected result = case result of
  Left actual -> actual `shouldBe` expected
  Right _     -> expectationFailure "expected Left, got Right"

-- | Checks one successful construction without requiring Show on the successful value.
shouldAccept :: Show e => Either e a -> Expectation
shouldAccept result = case result of
  Left problem -> expectationFailure ("expected Right, got Left " <> show problem)
  Right _      -> pure ()
