{-# LANGUAGE FlexibleInstances #-}

module ExBaseMissingTitle where

import ExchangeAlgebra (CountUnit, ExBaseClass, HatBase)

instance ExBaseClass (HatBase (CountUnit, CountUnit))
