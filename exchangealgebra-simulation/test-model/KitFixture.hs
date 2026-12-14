-- | Shared helpers for model-kit specs that do not use the paper's model.
-- This test module imports no paper model and depends on the kit, EA through the kit's
-- types, GHC-bundled libraries (base and containers), and Hspec.
-- Start with 'requireRight' for checked values or 'runOf' for deterministic runs.
module KitFixture
  ( -- * Product fixtures
    ownProductAccount
  , fixtureProducts
    -- * Assertions and run settings
  , requireRight
  , shouldSatisfyLeft
  , termAt
  , fixtureSeed
  , runOf
  ) where

import qualified Data.Set as Set
import Test.Hspec (Expectation, expectationFailure, shouldBe)

import ExchangeAlgebra.Simulation.Eval.Internal (Run(Run))
import ExchangeAlgebra.Simulation.Types (Term, mkTerm)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (AccountKey, SectorId)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductMap, identityProducts
                                                              , ownerOf )

------------------------------------------------------------------
-- * Product fixtures
------------------------------------------------------------------

-- | With the default key, a producer uses its sector number as its account owner.
ownProductAccount :: AccountKey -> SectorId -> Bool
ownProductAccount (_, _, owner, _) producer = ownerOf producer == owner

-- | Identity product map of a fixture's literal sectors, for pure test expressions.
-- Invariant: fixture sectors are non-negative, so 'identityProducts' accepts them.
fixtureProducts :: Set.Set SectorId -> ProductMap
fixtureProducts sectors = case identityProducts sectors of
  Left problem   -> error ("fixture sectors are non-negative: " <> show problem)
  Right products -> products

------------------------------------------------------------------
-- * Assertions and run settings
------------------------------------------------------------------

-- | Extracts a successful checked value or fails the current Hspec example.
requireRight :: Show e => Either e a -> IO a
requireRight result = case result of
  Left problem -> expectationFailure (show problem) >> fail "unexpected Left"
  Right value  -> pure value

-- | Asserts a Left payload predicate without requiring Show on the successful type.
shouldSatisfyLeft :: Show e => Either e a -> (e -> Bool) -> Expectation
shouldSatisfyLeft result predicate = case result of
  Left actual -> predicate actual `shouldBe` True
  Right _     -> expectationFailure "expected Left"

-- | Constructs an absolute term for a fixture.
termAt :: Int -> IO Term
termAt = requireRight . mkTerm

-- | Root deterministic seed shared by model-kit fixtures.
fixtureSeed :: Int
fixtureSeed = 1729

-- | Constructs fixture execution settings from absolute integer endpoints.
runOf :: Int -> Int -> IO (Run Term)
runOf first last' = Run <$> ((,) <$> termAt first <*> termAt last') <*> pure fixtureSeed
