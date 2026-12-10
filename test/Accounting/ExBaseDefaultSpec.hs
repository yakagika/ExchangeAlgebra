{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE FlexibleContexts #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE GeneralizedNewtypeDeriving #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeFamilies #-}
{-# LANGUAGE TypeOperators #-}
{-# LANGUAGE UndecidableInstances #-}

-- | Compare the default title accessors with handwritten instances.
module Accounting.ExBaseDefaultSpec (runTests) where

import Control.Monad (forM_)
import Data.Hashable (Hashable)
import Data.Time (Day, fromGregorian)
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account
    (AccountTitles(..), AccountVocabulary(..), accountSpec)
import ExchangeAlgebra.Accounting.Closing (closingEntries)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..), projByAccountTitle)
import ExchangeAlgebra.Algebra.Base
    ( BaseClass
    , CountUnit(..)
    , Element(..)
    , Hat(..)
    , HatBase((:<))
    , HatBaseClass(..)
    , Name
    , Subject
    , Wild(..)
    )
import ExchangeAlgebra.Algebra.Core
    ( Alg
    , Redundant((.+), norm)
    , (.@)
    , foldEntries
    , toList
    )
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import Support (assertEqual)

-- | A tuple with the title between the other fields.
type TupleKey = (Name, CountUnit, AccountTitles, Subject, Wild Day)

instance ExBaseClass (HatBase TupleKey)

-- | A record with the title between two fields.
data RecordKey = RecordKey
    { item    :: Name
    , account :: AccountTitles
    , unit    :: CountUnit
    }
    deriving stock (Eq, Ord, Show, Generic)

instance Hashable RecordKey

instance Element RecordKey where
    wildcard = RecordKey wildcard wildcard wildcard

instance BaseClass RecordKey

instance ExBaseClass (HatBase RecordKey)

-- | A small chart with two concrete accounts and a wildcard.
data ShopTitle
    = ShopSales
    | ShopEarnings
    | AnyShopTitle
    deriving stock (Eq, Ord, Show, Generic)

instance Hashable ShopTitle

instance Element ShopTitle where
    wildcard = AnyShopTitle

instance AccountVocabulary ShopTitle where
    vocabSpec ShopSales    = accountSpec Sales
    vocabSpec ShopEarnings = accountSpec RetainedEarnings
    vocabSpec AnyShopTitle = Nothing

    closingTarget = ShopEarnings

-- | A tuple whose title uses the test vocabulary.
type ShopKey = (Name, ShopTitle)

instance ExBaseClass (HatBase ShopKey) where
    type TitleOf (HatBase ShopKey) = ShopTitle

-- | Supply an independent account instance while retaining the same base
-- projection, ordering, and hashing for the accounting algorithms.
newtype Reference key = Reference (HatBase key)
    deriving newtype (Eq, Ord, Show, Hashable, Element, BaseClass, HatBaseClass)

instance ExBaseClass (Reference TupleKey) where
    getAccountTitle (Reference (_ :< (_, _, title, _, _))) = title
    setAccountTitle (Reference (side :< (name, count, _, owner, day))) title =
        Reference (side :< (name, count, title, owner, day))

instance ExBaseClass (Reference RecordKey) where
    getAccountTitle (Reference (_ :< RecordKey _ title _)) = title
    setAccountTitle (Reference (side :< RecordKey name _ count)) title =
        Reference (side :< RecordKey name title count)

instance ExBaseClass (Reference ShopKey) where
    type TitleOf (Reference ShopKey) = ShopTitle
    getAccountTitle (Reference (_ :< (_, title))) = title
    setAccountTitle (Reference (side :< (name, _))) title = Reference (side :< (name, title))

instance ExBaseClass (Reference AccountTitles) where
    getAccountTitle (Reference (_ :< title)) = title
    setAccountTitle (Reference (side :< _)) title = Reference (side :< title)

-- | Check the accessor laws against concrete expected bases and the reference.
checkAccessors :: ( BaseClass key
                  , ExBaseClass (HatBase key)
                  , ExBaseClass (Reference key)
                  , TitleOf (HatBase key) ~ title
                  , TitleOf (Reference key) ~ title
                  )
               => String
               -> [(key, title, key, title)]
               -> IO ()
checkAccessors label fixtures =
    forM_ [Hat, Not] $ \side ->
        forM_ fixtures $ \(key, oldTitle, replacement, newTitle) -> do
            let basis     = side :< key
                reference = Reference basis
                expected  = side :< replacement
                changed   = setAccountTitle basis newTitle
                Reference changedReference = setAccountTitle reference newTitle
                Reference restored = setAccountTitle reference (getAccountTitle reference)
                caseLabel = label ++ " (" ++ show side ++ ", " ++ show oldTitle ++ ")"
            assertEqual (caseLabel ++ " reads the title")
                (oldTitle, oldTitle) (getAccountTitle basis, getAccountTitle reference)
            assertEqual (caseLabel ++ " reads back the replacement title")
                (newTitle, newTitle)
                (getAccountTitle changed, getAccountTitle (Reference changedReference))
            assertEqual (caseLabel ++ " setting the current title preserves the base")
                (basis, basis) (setAccountTitle basis (getAccountTitle basis), restored)
            assertEqual (caseLabel ++ " setting a title preserves Hat/Not and the other fields")
                (expected, expected) (changed, changedReference)

-- | Build a balanced ledger with a sale and a rent expense.
ledger :: (BaseClass key, HatBaseClass basis)
       => (HatBase key -> basis) -> (AccountTitles -> key) -> Alg MoneyDecimal basis
ledger wrap key =
       40 .@ wrap (Not :< key Cash)
    .+ 40 .@ wrap (Not :< key Sales)
    .+  8 .@ wrap (Not :< key RentExpense)
    .+  8 .@ wrap (Hat :< key Cash)
    .+  2 .@ wrap (Not :< key RentExpense)
    .+  2 .@ wrap (Hat :< key Cash)

-- | Read every term in toList order, preserving its value and full base.
observe :: forall basis key. HatBaseClass basis => (basis -> HatBase key) -> Alg MoneyDecimal basis
        -> ([(MoneyDecimal, HatBase key)], MoneyDecimal)
observe unwrap entries = (concatMap readTerm (toList entries), norm entries)
  where
    readTerm :: Alg MoneyDecimal basis -> [(MoneyDecimal, HatBase key)]
    readTerm = foldEntries (\terms amount basis -> (amount, unwrap basis) : terms) []

-- | Check that both ledgers contain the accounts under test before comparing
-- the ordered terms and norms from closing and projection.
checkAccounting :: forall key.
                   ( BaseClass key
                   , ExBaseClass (HatBase key)
                   , ExBaseClass (Reference key)
                   , TitleOf (HatBase key) ~ AccountTitles
                   , TitleOf (Reference key) ~ AccountTitles
                   )
                => String -> (AccountTitles -> key) -> IO ()
checkAccounting label key = do
    assertEqual (label ++ " input contains Sales and RentExpense")
        [True, True]
        [ accountTitle `elem` titles actual && accountTitle `elem` titles reference
        | accountTitle <- [Sales, RentExpense]
        ]
    expectedClosing <- either (fail . show) pure (closingEntries reference)
    actualClosing   <- either (fail . show) pure (closingEntries actual)
    assertEqual (label ++ " closing preserves term order and norm")
        (observe unwrap expectedClosing) (observe id actualClosing)
    forM_ [Sales, RentExpense] $ \title ->
        assertEqual (label ++ " projection of " ++ show title ++ " preserves term order and norm")
            (observe unwrap (projByAccountTitle title reference))
            (observe id (projByAccountTitle title actual))
  where
    actual :: Alg MoneyDecimal (HatBase key)
    actual = ledger id key

    reference :: Alg MoneyDecimal (Reference key)
    reference = ledger Reference key

    unwrap :: Reference key -> HatBase key
    unwrap (Reference basis) = basis

    titles :: (ExBaseClass basis, TitleOf basis ~ AccountTitles)
           => Alg MoneyDecimal basis -> [AccountTitles]
    titles = foldEntries (\found _ basis -> getAccountTitle basis : found) []

-- | Exercise all supported base shapes and accounting on both composite shapes.
runTests :: IO ()
runTests = do
    checkAccessors "ExBase tuple"
        [ (tupleKey Sales, Sales, tupleKey Cash, Cash)
        , (("steel", Dollar, RentExpense, "mill", wildcard), RentExpense,
           ("steel", Dollar, Sales,       "mill", wildcard), Sales)
        ]
    checkAccessors "ExBase record"
        [ (recordKey Sales, Sales, recordKey Cash, Cash)
        , (RecordKey "timber" RentExpense Dollar, RentExpense,
           RecordKey "timber" Sales       Dollar, Sales)
        ]
    checkAccessors "ExBase custom vocabulary"
        [ (("shop" :: Name, ShopSales), ShopSales, ("shop", ShopEarnings), ShopEarnings)
        , (("market", ShopEarnings), ShopEarnings, ("market", ShopSales), ShopSales)
        ]
    checkAccessors "ExBase title-only"
        [ (Sales, Sales, Cash, Cash)
        , (RentExpense, RentExpense, Sales, Sales)
        ]
    checkAccounting "ExBase tuple" tupleKey
    checkAccounting "ExBase record" recordKey
  where
    tupleKey :: AccountTitles -> TupleKey
    tupleKey title = ("rice", Yen, title, "shop", Exactly (fromGregorian 2026 1 1))

    recordKey :: AccountTitles -> RecordKey
    recordKey title = RecordKey "rice" title Yen
