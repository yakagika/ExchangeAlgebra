module Main (main) where

import qualified Algebra.ColumnarSpec as ColumnarSpec
import qualified Algebra.RepresentationLawSpec as RepresentationLawSpec

main :: IO ()
main = do
    ColumnarSpec.runTests
    RepresentationLawSpec.runTests
