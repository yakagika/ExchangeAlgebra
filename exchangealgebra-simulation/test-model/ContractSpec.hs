{-# LANGUAGE TypeApplications #-}

-- | Law 1: unchecked contract entries preserve the checked verbs at every numeric boundary.
module ContractSpec (contractSpec) where

import Control.Monad (foldM, forM_)
import Data.Either (isRight)
import qualified Data.HashMap.Strict as HashMap
import qualified Data.Map.Strict as Map
import GHC.Float (castDoubleToWord64)
import Test.Hspec hiding (before, after)

import qualified ExchangeAlgebra.Algebra as Algebra
import ExchangeAlgebra.Algebra.Base (Hat(..), HatBaseClass(..))
import ExchangeAlgebra.Algebra.Posting as Posting ( Posting
                                                , PostedError
                                                , PostSide(..)
                                                , postingAlg )
import ExchangeAlgebra.Simulation.Context (Entries, entriesPosting)
import ExchangeAlgebra.Simulation.Eval (liftPosted)
import ExchangeAlgebra.Simulation.Ledger (entries)
import qualified ExchangeAlgebra.Simulation.Ledger.Indexed as Indexed
import ExchangeAlgebra.Simulation.Types ( EvalError(..)
                      , Signed(..)
                      , KitEvent(..)
                      , nextTerm
                      , Term )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes (Quantity, SectorId(..), Good(..))
import ExchangeAlgebra.Simulation.Template.Trade.Contract
import KitFixture (termAt, requireRight)

-- | Numeric input grid, including signed zero and exceptional IEEE values.
quantities :: [(String, Quantity)]
quantities = [ ("zero", 0)
             , ("negative zero", -0.0)
             , ("negative", -1)
             , ("tenth", 0.1)
             , ("fraction", 2.75)
             , ("third", 1/3)
             , ("large", 1e308)
             , ("bound", (2 ^ (900 :: Int) :: Double))
             , ("twice bound", 2 * (2 ^ (900 :: Int) :: Double))
             , ("NaN", 0/0)
             , ("infinity", 1/0) ]

-- | Pair each entry form with the independently checked pre-existing verb.
verbs :: [(String, ContractKey -> Quantity -> Entries ContractBase,
           ContractKey -> Quantity -> Either PostedError (Posting Double ContractBase))]
verbs = [ ("issue", issueEntry, issue)
        , ("present", presentEntry, present)
        , ("pipeline", pipelineEntry, pipeline)
        , ("fulfil", fulfilEntry, fulfil)
        , ("cancel", cancelEntry, cancel)
        , ("writeOff", writeOffEntry, writeOff) ]

-- | Equality and rendering fix both the sides and first posting failure.
contractSpec :: Spec
contractSpec = describe "R6c law 1 contract entries" $ do
  it "closing carry drops 1 - 0.1 - 0.9 residuals and preserves net/flow bits across periods" $ do
    start <- termAt 0
    initialKey <- requireRight $ mkSelfContractKey (SectorId 1) (Good 1) Material start ()
    let -- Independent exact sums over the final stored scalar entries.
        exactNet :: ContractKey -> Indexed.Ledger (KitEvent (), Term) ContractBase -> Rational
        exactNet key ledger = sum
          [toRational quantity * sign
          | (side, actual, quantity) <- entries (Indexed.journal ledger)
          , actual == key
          , let sign = case side of
                  Not    -> 1
                  Hat    -> -1
                  HatNot -> error "closing fixture: concrete-side invariant violated"]

        checkSides :: Indexed.Ledger (KitEvent (), Term) ContractBase -> Expectation
        checkSides ledger = do
          let exact = Map.fromListWith (+)
                    $ [((key, side), toRational quantity)
                      | (side, key, quantity) <- entries (Indexed.journal ledger)]
              expected = Map.fromList
                       $ [(key, (fromRational (Map.findWithDefault 0 (key, Not) exact),
                        fromRational (Map.findWithDefault 0 (key, Hat) exact)))
                         | ((key, _), _) <- Map.toList exact]
              actual = Map.fromList
                     $ HashMap.toList
                     $ Indexed.sidesIn ledger (SectorId 1, SectorId 1)
          actual `shouldBe` expected

        advance :: Indexed.Ledger (KitEvent (), Term) ContractBase
                -> Int
                -> IO (Indexed.Ledger (KitEvent (), Term) ContractBase)
        advance ledger index = do
          term   <- termAt index
          target <- termAt 30
          let key = initialKey { ckDue = term }
              cutoff = nextTerm term
          issued <- requireRight (issue key 1)
          filled <- requireRight (fulfil key 0.1)
          rolled <- requireRight (rollOver target [(key, 0.9)])
          let before = Indexed.post (Model (), term) rolled
                     $ Indexed.post (Model (), term) filled
                     $ Indexed.post (Init, term) issued ledger
              expired :: (KitEvent (), Term) -> Bool
              expired (_, noteTerm) = noteTerm < cutoff
              -- E1 counts all three original scalars; E2 for the dropped base is zero.
              bound = 3 * (toRational (1 :: Double) + toRational (0.1 :: Double)
                         + toRational (0.9 :: Double)) / 2 ^ (53 :: Int)
              beforeFlow = Indexed.flowIn before
                                          (Model (), term)
                                          (SectorId 1, SectorId 1)
                                          HatSide
                                          (merge Hat key)
          Indexed.netAt before key `shouldBe` Signed 0
          abs (exactNet key before) `shouldSatisfy` (<= bound)
          exactNet key before `shouldSatisfy` (/= 0)
          after <- requireRight (Indexed.carryBeforeClosing expired (Carryover, cutoff) before)
          forM_ (initialKey { ckDue = target } :
                 [initialKey { ckDue = due } | due <- take (index + 2) (iterate nextTerm start)]) $
            \actualKey -> castDoubleToWord64 (getSigned (Indexed.netAt after actualKey))
              `shouldBe` castDoubleToWord64 (getSigned (Indexed.netAt before actualKey))
          Indexed.flowIn after (Model (), term)
                         (SectorId 1, SectorId 1)
                         HatSide
                         (merge Hat key) `shouldBe` beforeFlow
          exactNet key after `shouldBe` 0
          checkSides after
          length (entries (Indexed.journal after)) `shouldBe` 1
          pure after
    final <- foldM advance Indexed.emptyLedger [0..19]
    length (entries (Indexed.journal final)) `shouldBe` 1

  it "closing carry keeps the expired Not when a zero-net base has a window Hat" $ do
    term <- termAt 0
    key <- requireRight $ mkSelfContractKey @ContractKey (SectorId 1) (Good 1) Material term ()
    let later = nextTerm term
    issued <- requireRight (issue key 1)
    filled <- requireRight (fulfil key 1)
    let before = Indexed.post (Model (), later) filled
               $ Indexed.post (Init, term) issued Indexed.emptyLedger
    after <- requireRight
           $ Indexed.carryBeforeClosing ((< later) . snd) (Carryover, later) before
    Indexed.netAt after key `shouldBe` Signed 0
    entries (Indexed.journal after) `shouldMatchList` [(Not, key, 1), (Hat, key, 1)]
    HashMap.lookup key (Indexed.sidesIn after (SectorId 1, SectorId 1)) `shouldBe` Just (1, 1)

  forM_ verbs $ \(name, entryVerb, checkedVerb) ->
    forM_ quantities $ \(label, quantity) ->
      it (name <> " " <> label <> " matches checked value and rendering") $ do
        term <- termAt 0

        key  <- requireRight $ mkContractKey (SectorId 1)
                                             (SectorId 2)
                                             (Good 1)
                                             Material
                                             term
                                             ()

        let actual   = entriesPosting (entryVerb key quantity)
            expected = liftPosted (checkedVerb key quantity)

        actual `shouldBe` expected
        show actual `shouldBe` show expected

        case actual of
          Right posting | quantity == 0 -> Posting.postingAlg posting `shouldBe` Algebra.Zero
          Left (EvalPosted _)           -> pure ()
          Right _                       -> quantity `shouldSatisfy`
            (\value -> value > 0 && value <= (2 ^ (900 :: Int) :: Double))
          Left other                    -> expectationFailure (show other)

  it "fulfilment of a key with no outstanding residual is accepted" $ do
    term <- termAt 0

    key <- requireRight $ mkSelfContractKey @ContractKey (SectorId 1) (Good 1) Material term ()
    let ledger :: Indexed.Ledger (KitEvent (), Term) ContractBase
        ledger = Indexed.emptyLedger

    Indexed.netAt ledger key `shouldBe` Signed 0
    entriesPosting (fulfilEntry key 3) `shouldSatisfy` isRight
