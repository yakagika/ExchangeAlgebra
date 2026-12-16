module Main (main) where

import           Surface.Accounting ()
import           Surface.Render.Bookkeeping ()
import           Surface.Render.Csv ()
import           CompatInstance (checkInstances)
import           System.Process (callProcess)

-- | Check the public export snapshot and client-owned instance behavior.
main :: IO ()
main = do
    checkInstances
    callProcess "python3" ["tools/check-export-surface.py", "--direct-ghc"]
    putStrLn "surface ok"
