module Main (main) where

import qualified Algebra.ColumnarProbeSpec as ColumnarProbeSpec
import qualified Algebra.RepresentationLawSpec as RepresentationLawSpec

main :: IO ()
main = do
    ColumnarProbeSpec.runTests
    RepresentationLawSpec.runTests
