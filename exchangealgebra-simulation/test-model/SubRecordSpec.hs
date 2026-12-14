{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# LANGUAGE ScopedTypeVariables #-}

-- | Checks generic record patches and the fields they declare to the evaluator.
module SubRecordSpec (subRecordSpec) where

import Data.Proxy (Proxy(..))
import GHC.Generics (Generic)
import ExchangeAlgebra.Simulation.Record.Internal (SubRecord(..))
import SubRecordCompileFailures (typeMismatchFails, unknownFieldFails)
import Test.Hspec ( Spec
                  , describe
                  , it
                  , shouldBe )
import Test.QuickCheck (property)

-- | A destination record with both writable and preserved fields.
data Whole = Whole
  { alpha :: Int
  , beta  :: Bool
  , gamma :: String
  } deriving (Eq, Show, Generic)

-- | A write record naming two of the destination fields.
data Writes = Writes
  { alpha :: Int
  , beta  :: Bool
  } deriving (Eq, Show, Generic)

-- | A write record selecting the last destination field.
data WritesGamma = WritesGamma { gamma :: String } deriving (Eq, Show, Generic)

-- | Properties of the generic product patch.
subRecordSpec :: Spec
subRecordSpec = describe "SubRecord" $ do
  it "leaves a record untouched for an empty write" $ do
    patch () (Whole 1 True "keep") `shouldBe` Whole 1 True "keep"
    subRecordFields (Proxy :: Proxy ()) (Proxy :: Proxy Whole) `shouldBe` []

  it "reports writable field names in constructor order" $
    subRecordFields (Proxy :: Proxy Writes) (Proxy :: Proxy Whole)
      `shouldBe` ["alpha", "beta"]

  it "changes only the fields present in the write record" $ property $
    \(oldAlpha :: Int) (oldBeta :: Bool) (oldGamma :: String)
      (newAlpha :: Int) (newBeta :: Bool) ->
        patch (Writes newAlpha newBeta) (Whole oldAlpha oldBeta oldGamma)
          == Whole newAlpha newBeta oldGamma

  it "can select the last field without changing earlier fields" $ property $
    \(oldAlpha :: Int) (oldBeta :: Bool) (newGamma :: String) ->
      patch (WritesGamma newGamma) (Whole oldAlpha oldBeta "old")
        == Whole oldAlpha oldBeta newGamma

  it "rejects a field absent from the destination at compile time" $ do
    failed <- unknownFieldFails
    failed `shouldBe` True

  it "rejects a same-named field of a different type at compile time" $ do
    failed <- typeMismatchFails
    failed `shouldBe` True
