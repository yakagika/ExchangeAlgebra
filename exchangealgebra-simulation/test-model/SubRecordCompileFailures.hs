{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DuplicateRecordFields #-}
{-# OPTIONS_GHC -fdefer-type-errors -Wno-deferred-type-errors #-}

-- | Evaluates intentionally deferred SubRecord type errors as negative fixtures.
module SubRecordCompileFailures (unknownFieldFails, typeMismatchFails) where

import Control.Exception (TypeError, evaluate, try)
import Data.List (isInfixOf)
import GHC.Generics (Generic)
import ExchangeAlgebra.Simulation.Record.Internal (SubRecord(patch))

-- | A destination with one integer field.
data Target = Target { alpha :: Int } deriving Generic

-- | A write record whose field name does not occur in 'Target'.
data Unknown = Unknown { missing :: Int } deriving Generic

-- | A write record whose selector exists with a different type in 'Target'.
data WrongType = WrongType { alpha :: Bool } deriving Generic

-- | Confirms that the deferred unknown-field error keeps its diagnostic cause.
unknownFieldFails :: IO Bool
unknownFieldFails = failedWith "unknown field" $
  case patch (Unknown 1) (Target 0) of Target value -> value

-- | Confirms that the deferred type-mismatch error keeps its diagnostic cause.
typeMismatchFails :: IO Bool
typeMismatchFails = failedWith "has type" $
  case patch (WrongType True) (Target 0) of Target value -> value

-- | Checks a deferred type error without discarding its cause.
failedWith :: String -> Int -> IO Bool
failedWith expected value = do
  result <- try (evaluate value) :: IO (Either TypeError Int)
  pure $ case result of
    Left exception -> expected `isInfixOf` show exception
    Right _        -> False
