{-# LANGUAGE PatternSynonyms #-}


module Main (main) where

import qualified ExchangeAlgebra.Accounting.Account as Full (AccountTitles(Cash, GovernmentService))
import qualified ExchangeAlgebra.Accounting.Account.Jcci as Jcci
    (JcciTitles, narrow, pattern Cash, widen)
import ExchangeAlgebra.Algebra.Base (Hat(Not), HatBase((:<)))
import ExchangeAlgebra.Algebra.Core (Alg, (.@))
import ExchangeAlgebra.Algebra.Value (MoneyDecimal)

cashTerm :: Alg MoneyDecimal (HatBase Jcci.JcciTitles)
cashTerm = 100 .@ Not :< Jcci.Cash

main :: IO ()
main = do
    print cashTerm
    print (Jcci.widen Jcci.Cash)
    print (Jcci.narrow Full.Cash)
    print (Jcci.narrow Full.GovernmentService)
