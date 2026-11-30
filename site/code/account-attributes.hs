module Main where

import ExchangeAlgebra.Accounting.Account
    ( AccountSemantics(..)
    , AccountSpec(..)
    , AccountTitles(..)
    , AccountVocabulary(vocabContra, vocabDivision, vocabSemantics, vocabSpec)
    , accountAliases
    )
import System.Exit (die)

main :: IO ()
main = do
    describe Cash
    describe AccumulatedDepreciation
    mapM_ putStrLn (map (read . show) (accountAliases Cash) :: [String])

describe :: AccountTitles -> IO ()
describe title = case (vocabSpec title, vocabSemantics title) of
    (Just spec, Just semantics) ->
        mapM_ putStrLn
            [ show title
            , show (vocabDivision title, asClosing spec, vocabContra title, asFixedCurrent spec)
            , show (asemRoles semantics, asemPostingCapability semantics)
            , show (asemDivisionSemantics semantics, asemHomeSideSemantics semantics)
            , show (asemReportingEligibility semantics)
            ]
    _ -> die "Missing account attributes"
