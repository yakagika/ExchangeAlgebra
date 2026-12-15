module Support (assertEqual, assertNear, withTestTemporaryFile) where

import Control.Exception (bracket, try, SomeException)
import System.Directory (getTemporaryDirectory, removeFile)
import System.Exit (exitFailure)
import System.IO (openBinaryTempFile, hClose)

assertEqual :: (Eq a, Show a) => String -> a -> a -> IO ()
assertEqual label expected actual
    | expected == actual = putStrLn ("[PASS] " ++ label)
    | otherwise = do
        putStrLn ("[FAIL] " ++ label)
        putStrLn ("  expected: " ++ show expected)
        putStrLn ("  actual  : " ++ show actual)
        exitFailure

assertNear :: String -> Double -> Double -> IO ()
assertNear label expected actual
    | abs (expected - actual) <= 1e-9 = putStrLn ("[PASS] " ++ label)
    | otherwise = do
        putStrLn ("[FAIL] " ++ label)
        putStrLn ("  expected: " ++ show expected)
        putStrLn ("  actual  : " ++ show actual)
        exitFailure

removeSpillTestFile :: FilePath -> IO ()
removeSpillTestFile path = do
    _ <- try (removeFile path) :: IO (Either SomeException ())
    pure ()

withTestTemporaryFile :: (FilePath -> IO a) -> IO a
withTestTemporaryFile action = bracket acquire removeSpillTestFile action
  where
    acquire = do
        directory <- getTemporaryDirectory
        (path, handle) <- openBinaryTempFile directory "exchangealgebra-test.tmp"
        hClose handle
        pure path
