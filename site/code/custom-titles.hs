{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeFamilies #-}

module Main (main) where

import ExchangeAlgebra.Accounting.Account
    ( AccountSpec(..), AccountTitles(..), AccountVocabulary(..)
    , accountSemantics, accountSpec
    )
import qualified ExchangeAlgebra.Accounting.Closing as Closing
    (closingEntries, closingTargetViolation)
import ExchangeAlgebra.Accounting.Exchange (ExBaseClass(..))
import ExchangeAlgebra.Accounting.TrialBalance (accountBalances, balanceFor)
import ExchangeAlgebra.Algebra.Base
    (BaseClass, Element(wildcard), Hat(Hat, Not), HatBase((:<)), Hashable)
import ExchangeAlgebra.Algebra.Core (Alg, (.@), (.+))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)
import GHC.Generics (Generic)
import System.Exit (die)

-- ANCHOR: title
data ShopTitle
    = Std AccountTitles
    | OwnersCapital
    deriving (Eq, Ord, Show, Generic)

instance Hashable ShopTitle

instance Element ShopTitle where
    wildcard = Std AccountTitle

instance BaseClass ShopTitle
-- ANCHOR_END: title

-- ANCHOR: vocabulary
instance AccountVocabulary ShopTitle where
    vocabSpec (Std title) = accountSpec title
    vocabSpec OwnersCapital = fmap rename (accountSpec RetainedEarnings)
      where
        rename spec = spec
            { asNameEn = "Owner's capital"
            , asNameJa = "元入金"
            , asLabelJa = "元入金"
            , asDescription = "Equity: Owner's capital"
            , asAliases = []
            }

    vocabSemantics (Std title) = accountSemantics title
    vocabSemantics OwnersCapital = accountSemantics RetainedEarnings

    closingTarget = OwnersCapital
-- ANCHOR_END: vocabulary

-- ANCHOR: invalid-target
newtype MisclosedTitle = Misclosed AccountTitles
    deriving (Eq, Ord, Show, Generic)

instance Hashable MisclosedTitle

instance Element MisclosedTitle where
    wildcard = Misclosed AccountTitle

instance AccountVocabulary MisclosedTitle where
    vocabSpec (Misclosed title) = accountSpec title
    closingTarget = Misclosed Sales

checkTargets :: IO ()
checkTargets = do
    print (Closing.closingTargetViolation (closingTarget :: ShopTitle))
    print (Closing.closingTargetViolation (closingTarget :: MisclosedTitle))
-- ANCHOR_END: invalid-target

-- ANCHOR: base
instance ExBaseClass (HatBase ShopTitle) where
    type TitleOf (HatBase ShopTitle) = ShopTitle
    getAccountTitle (_ :< title) = title
    setAccountTitle (direction :< _) title = direction :< title
-- ANCHOR_END: base

-- ANCHOR: closing
ledger :: Alg MoneyDecimal (HatBase ShopTitle)
ledger = 1000 .@ Not :< Std Cash
      .+ 1000 .@ Not :< Std Sales
      .+  400 .@ Not :< Std SalesCost
      .+  400 .@ Hat :< Std Cash

closeShop :: IO ()
closeShop = case Closing.closingEntries ledger of
    Left failure -> die (show failure)
    Right additions -> do
        let balances = accountBalances (ledger .+ additions)
        print (balanceFor (Std Sales) balances)
        print (balanceFor (Std SalesCost) balances)
        print (balanceFor OwnersCapital balances)
-- ANCHOR_END: closing

main :: IO ()
main = do
    checkTargets
    closeShop
