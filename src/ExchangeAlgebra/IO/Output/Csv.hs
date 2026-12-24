-- | Serialize text tables as CSV.
--
-- Import this module for 'writeCSV' and 'csvTranspose'.
module ExchangeAlgebra.IO.Output.Csv
    ( writeCSV
    , csvTranspose
    ) where

import qualified Data.List as L
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import System.IO (openFile, IOMode(WriteMode), hClose)

-- | Transpose a matrix of Text, padding shorter rows with empty Text.
-- Complexity: O(r * (1 + c)) for r rows and a maximum row length of c.
csvTranspose :: [[T.Text]] -> [[T.Text]]
csvTranspose [] = []
csvTranspose mx = columns maxLen mx
  where
    -- Determine every row length before producing the first column.
    maxLen = L.maximum (L.map L.length mx)

    columns :: Int -> [[T.Text]] -> [[T.Text]]
    columns 0 _    = []
    columns n rows = case splitColumn rows of
        (column, rest) -> column : columns (n - 1) rest

    splitColumn :: [[T.Text]] -> ([T.Text], [[T.Text]])
    splitColumn []           = ([], [])
    splitColumn (row : rows) = case splitColumn rows of
        (column, rest) -> case row of
            []           -> (T.empty : column, [] : rest)
            cell : cells -> (cell : column, cells : rest)

-- | Write a matrix of Text as a CSV file. Each cell is quoted.
writeCSV :: FilePath -> [[T.Text]] -> IO ()
writeCSV path rows = do
    h <- openFile path WriteMode
    mapM_ (TIO.hPutStrLn h . toCsvLine) rows
    hClose h
  where
    toCsvLine = T.intercalate (T.pack ",") . L.map quoteCell
    quoteCell t = T.concat [T.pack "\"", T.replace (T.pack "\"") (T.pack "\"\"") t, T.pack "\""]
