{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

-- | Generic component boundaries: checked postings, exact signed quantities, identifiers, and
-- due-cohort selection. These tests use a non-account hatted base and preserve input order.
module ComponentsKitSpec (componentsKitSpec) where

import qualified Data.Text as Text
import ExchangeAlgebra.Algebra.Value (ValueError(..))
import ExchangeAlgebra.Algebra (Hat(..), toASCList, (.@))
import ExchangeAlgebra.Algebra.Base (HatBase((:<)))
import ExchangeAlgebra.Algebra.Posting ( PostedError(..)
                                       , PostSide(..)
                                       , Posting
                                       , postingAlg)

import KitFixture (requireRight)
import ExchangeAlgebra.Simulation.Posting
import ExchangeAlgebra.Simulation.Types
import ExchangeAlgebra.Simulation.Template.Trade.Contract
  ( ContractKey, ContractKeyOf(ContractKey, ckDue), dueCohorts )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
import Test.Hspec

-- | Uses an EA hatted Good base, independent of AccountKey and its account titles.
goodEntry :: Double -> Either EvalError (Posting Double (HatBase Good))
goodEntry amount = accountEntry NotSide amount (Good 7)

-- | Compares a checked failure without requiring an Eq instance for Posting.
expectError :: Either EvalError a -> EvalError -> Expectation
expectError result expected = case result of
  Left actual -> actual `shouldBe` expected
  Right _     -> expectationFailure "expected a checked failure"

-- | The location returned by Eval.liftPosted before runtime coordinates are filled.
unlocated :: PostedError -> Located PostedError
unlocated cause = Located Nothing
                          Nothing
                          Nothing
                          Nothing
                          cause

-- | An opening failure has only its source filled.
locatedAt :: Text.Text -> PostedError -> Located PostedError
locatedAt source cause = Located Nothing
                                Nothing
                                Nothing
                                (Just source)
                                cause

-- | Checks unchanged error payloads, zero entries, exact sums, and order-preserving filtering.
componentsKitSpec :: Spec
componentsKitSpec = describe "generic kit component boundaries" $ do
  it "accepts a non-account hatted base and leaves a zero posting empty" $ do
    checked <- requireRight (goodEntry 0)
    toASCList (postingAlg checked) `shouldBe` []
    positive <- requireRight (goodEntry 2)
    toASCList (postingAlg positive) `shouldBe` toASCList (2 .@ (Not :< Good 7))

  it "keeps every field of a non-opening posting failure unset" $ do
    expectError (goodEntry (-1)) $
      EvalPosted (unlocated (InvalidValue NegativeValue))

  it "retains non-finite and upper-bound posting causes" $ do
    let finiteLimit = (2 ^ (900 :: Int) :: Double) * 2
        expected cause = EvalPosted (unlocated cause)
    expectError (goodEntry (0 / 0)) (expected (InvalidValue NonFiniteValue))
    expectError (goodEntry (1 / 0)) (expected (InvalidValue NonFiniteValue))
    expectError (goodEntry finiteLimit) (expected AboveBound)

  it "locates an opening failure without changing its cause or other coordinates" $ do
    let checked :: Either EvalError (Posting Double (HatBase Good))
        checked = initialAccountEntry "opening"
                                      NotSide
                                      (-1)
                                      (Good 7)

        located = Located Nothing
                          Nothing
                          Nothing
                          (Just "opening: Good 7")
                          (InvalidValue NegativeValue)

    expectError checked (EvalPosted located)
    postedError "route" (InvalidValue NegativeValue) `shouldBe`
      EvalPosted (locatedAt "route" (InvalidValue NegativeValue))
    initialPosted "route" (Left (InvalidValue NegativeValue) :: Either PostedError ()) `shouldBe`
      Left (EvalPosted (locatedAt "route" (InvalidValue NegativeValue)))
    initialPosted "route" (Right 7 :: Either PostedError Int) `shouldBe` Right 7

  it "adds finite signed values exactly before rounding once" $ do
    addSignedQuantity 0.1 (-0.1) `shouldBe` Right 0
    let large = 2 ^ (1001 :: Int)
    addSignedQuantity large (-large) `shouldBe` Right 0
    addSignedQuantity (2 ^ (53 :: Int)) 1 `shouldBe` Right (2 ^ (53 :: Int))

  it "rejects non-finite inputs, negative totals, and exact sums outside the domain" $ do
    addSignedQuantity 1 (0 / 0) `shouldBe` Left NotFinite
    addSignedQuantity (1 / 0) 1 `shouldBe` Left NotFinite
    addSignedQuantity 1 (-2) `shouldBe` Left (OutOfDomain (-1))
    let bound = 2 ^ (1000 :: Int) :: Double
        exact = toRational bound + toRational (bound / 2)
    addSignedQuantity bound (bound / 2) `shouldBe` Left (OutOfDomain exact)

  it "accepts zero and positive identifiers, rejecting negative concrete identifiers" $ do
    validateSectorIdentifier (SectorId 0) `shouldBe` Right ()
    validateSectorIdentifier (SectorId 3) `shouldBe` Right ()
    validateSectorIdentifier (SectorId (-1)) `shouldBe`
      Left (NegativeIdentifier (SectorId (-1)))
    validateGoodIdentifier (Good 0) `shouldBe` Right ()
    validateGoodIdentifier (Good 3) `shouldBe` Right ()
    validateGoodIdentifier (Good (-1)) `shouldBe` Left (NegativeIdentifier (Good (-1)))

  it "filters by due term and positive residual while preserving caller order" $ do
    let current = toTerm 1
    let later = toTerm 2
    let first = ContractKey (SectorId 1)
                            (SectorId 0)
                            (Good 2)
                            Material
                            current

        second = ContractKey (SectorId 2)
                             (SectorId 0)
                             (Good 3)
                             Material
                             current

        future = ContractKey (SectorId 3)
                             (SectorId 0)
                             (Good 4)
                             Material
                             later

        overdue = first { ckDue = prevTerm current }

        cohorts = [ (second, 2)
                  , (overdue, 4)
                  , (future, 3)
                  , (first, 1)
                  , (second, 0)
                  , (first, -1) ]

    dueCohorts current cohorts `shouldBe` [(second, 2), (overdue, 4), (first, 1)]
    dueCohorts current ([] :: [(ContractKey, Double)]) `shouldBe` []

