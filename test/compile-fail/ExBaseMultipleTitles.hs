{-# LANGUAGE FlexibleInstances #-}

module ExBaseMultipleTitles where

import ExchangeAlgebra (AccountTitles, ExBaseClass, HatBase)

instance ExBaseClass (HatBase (AccountTitles, AccountTitles))
