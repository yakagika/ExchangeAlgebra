{-# LANGUAGE FlexibleInstances #-}

module ExBaseWithoutGeneric where

import ExchangeAlgebra
    ( AccountTitles
    , BaseClass
    , Element(..)
    , ExBaseClass
    , Hashable(..)
    , HatBase
    )

data Key = Key { account :: AccountTitles }
    deriving (Eq, Ord, Show)

instance Hashable Key where
    hashWithSalt salt (Key title) = hashWithSalt salt title

instance Element Key where
    wildcard = Key wildcard

instance BaseClass Key

instance ExBaseClass (HatBase Key)
