module Simulation.AnalysisOutputSpec (runTests) where

import Control.Monad.ST (stToIO)
import qualified Data.ByteString.Lazy as BL
import qualified Data.ByteString.Lazy.Char8 as BL8
import qualified Data.List as L
import Data.STRef (STRef, modifySTRef', newSTRef, readSTRef)
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import qualified ExchangeAlgebra.Simulation.Output as Output
import qualified Golden.ExampleNumbers.RippleFixture as RippleFixture
import Support (assertEqual, withTestTemporaryFile)
import System.Environment (lookupEnv)

runTests :: IO ()
runTests = do
    testExampleNumbersGolden
    testWriteFuncResultsCsv

testExampleNumbersGolden :: IO ()
testExampleNumbersGolden = do
    expected <- RippleFixture.renderFixture
    let path = RippleFixture.fixtureDir ++ "/" ++ RippleFixture.fixtureName
        numericRows = L.length (T.lines expected) - 1
    assertEqual "example-numbers-p1 ripple numeric row count" 243 numericRows
    regen <- lookupEnv "EA_REGEN_GOLDEN"
    case regen of
        Just "1" -> TIO.writeFile path expected
        _ -> do
            actual <- TIO.readFile path
            assertEqual "example-numbers-p1 ripple fixture" actual expected

newtype FuncResultsWorld s = FuncResultsWorld (STRef s Int)

testWriteFuncResultsCsv :: IO ()
testWriteFuncResultsCsv =
  withTestTemporaryFile $ \directPath ->
  withTestTemporaryFile $ \contextPath ->
  withTestTemporaryFile $ \emptyPath -> do
    let headers = L.map T.pack ["plain", "a,b", "q\"x", "line\nbreak", "carriage\rreturn"]
        directFuncs =
            zip headers
                [ \_ t -> pure (t * 10 + 1 :: Int)
                , \_ t -> pure (t * 10 + 2 :: Int)
                , \_ t -> pure (t * 10 + 3 :: Int)
                , \_ t -> pure (t * 10 + 4 :: Int)
                , \_ t -> pure (t * 10 + 5 :: Int)
                ]
        contextFuncs =
            zip headers
                [ \t -> pure (t * 10 + 1 :: Int)
                , \t -> pure (t * 10 + 2 :: Int)
                , \t -> pure (t * 10 + 3 :: Int)
                , \t -> pure (t * 10 + 4 :: Int)
                , \t -> pure (t * 10 + 5 :: Int)
                ]
        expected = BL8.pack
            ( "Time,plain,\"a,b\",\"q\"\"x\",\"line\nbreak\",\"carriage\rreturn\"\n"
           ++ "1,11,12,13,14,15\n"
           ++ "2,21,22,23,24,25\n"
            )
        expectedHeader = BL8.pack
            "Time,plain,\"a,b\",\"q\"\"x\",\"line\nbreak\",\"carriage\rreturn\"\n"

    world@(FuncResultsWorld counter) <- stToIO (FuncResultsWorld <$> newSTRef 0)
    Output.writeFuncResults directFuncs (T.pack . show) [1 .. 2] world directPath
    Output.writeFuncResultsWithContext
        (\(FuncResultsWorld ref) t -> modifySTRef' ref (+ 1) >> pure t)
        contextFuncs
        (T.pack . show)
        [1 .. 2]
        world
        contextPath
    Output.writeFuncResults directFuncs (T.pack . show) [] world emptyPath

    directBytes <- BL.readFile directPath
    contextBytes <- BL.readFile contextPath
    emptyBytes <- BL.readFile emptyPath
    buildCount <- stToIO (readSTRef counter)
    assertEqual "writeFuncResults CSV bytes" expected directBytes
    assertEqual "writeFuncResultsWithContext CSV bytes" expected contextBytes
    assertEqual "writeFuncResults variants produce identical bytes" directBytes contextBytes
    assertEqual "writeFuncResults empty list writes only the header" expectedHeader emptyBytes
    assertEqual "writeFuncResultsWithContext builds one context per term" 2 buildCount

    withTestTemporaryFile $ \orderedPath -> do
        Output.writeFuncResults
            [(T.pack "value", \_ t -> pure (t * 10 :: Int))]
            (\t -> T.pack ('T' : show t))
            [2, 1]
            world
            orderedPath
        orderedBytes <- BL.readFile orderedPath
        assertEqual "writeFuncResults formats Time in list order"
            (BL8.pack "Time,value\nT2,20\nT1,10\n") orderedBytes
