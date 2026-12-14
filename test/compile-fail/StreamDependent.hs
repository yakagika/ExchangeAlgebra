{-# LANGUAGE ApplicativeDo #-}
module StreamDependent where

import ExchangeAlgebra.Journal (Journal, HatBase, CountUnit)
import qualified ExchangeAlgebra.Journal.Stream as JStream

-- The final total cannot select which past entries to keep.
dependent :: JStream.Query Int Double (HatBase CountUnit) (Journal Int Double (HatBase CountUnit))
dependent = do
    total <- JStream.norm
    entries <- JStream.projWithNote [if total > 0 then 1 else 2]
    pure entries
