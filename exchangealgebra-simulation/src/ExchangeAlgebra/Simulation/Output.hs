{- |
    Module     : ExchangeAlgebra.Simulation.Output
    Copyright  : (c) Kaya Akagi. 2018-2026
    Maintainer : yakagika@icloud.com

    Released under the MIT license

    Import this module to stream function results as time-series CSV.
    To plot the results, read the CSV file with a tool such as Python.

    == Operations

    +---------------------------------+---------------------------------------+
    | operation                       | CSV output                            |
    +=================================+=======================================+
    | 'writeFuncResults'              | Evaluate each function at each time.  |
    +---------------------------------+---------------------------------------+
    | 'writeFuncResultsWithContext'   | Build one context per time and share  |
    |                                 | it across the functions.              |
    +---------------------------------+---------------------------------------+

    Supply a formatter for the @Time@ column and a list of terms in
    row order. For spill-file restoration, see
    "ExchangeAlgebra.Simulation.Spill". Use 'writeTermIO' for term slices
    and 'writeIOMatrix' for two-dimensional matrices.
-}

module ExchangeAlgebra.Simulation.Output
    ( Header
    , writeFuncResults
    , writeFuncResultsWithContext
    , writeTermIO
    , writeIOMatrix
    ) where

import Control.Monad (forM)
import Data.Array.IO
import qualified Data.List as L
import ExchangeAlgebra.Algebra.Base (BaseClass)
import ExchangeAlgebra.Algebra.Value (HatVal)
import ExchangeAlgebra.IO.Output.Csv (writeCSV)
import qualified Control.Monad as CM
import           Control.Monad.ST
import qualified Data.Text as T
import qualified Data.Text.IO as TIO
import           System.IO (IOMode(WriteMode), withFile)

-- | CSV column header text.
type Header = T.Text

-- | Stream results to CSV, sharing one context across all functions in each row.
-- The formatter supplies the @Time@ column. Each list entry produces one row
-- in list order. An empty list produces only the header.
--
-- Complexity: O(T * (cost(buildCtx) + |funcs| * cost(f)))
writeFuncResultsWithContext
  :: (Show x, Num x)
  => (a RealWorld -> t -> ST RealWorld c)
  -> [(Header, c -> ST RealWorld x)]
  -> (t -> T.Text)
  -> [t]
  -> a RealWorld
  -> FilePath
  -> IO ()
writeFuncResultsWithContext buildCtx funcs formatTime terms wld path = do
    withFile path WriteMode $ \h -> do
        TIO.hPutStrLn h (toCsvRow (T.pack "Time" : map fst funcs))
        CM.forM_ terms $ \t -> do
            vals <- stToIO $ do
                ctx <- buildCtx wld t
                CM.forM funcs $ \(_, f) -> f ctx
            let row = formatTime t : map (T.pack . show) vals
            TIO.hPutStrLn h (toCsvRow row)

-- | Stream function results to CSV via 'writeFuncResultsWithContext'.
-- The formatter supplies the @Time@ column. Each list entry produces one row
-- in list order. An empty list produces only the header.
--
-- Complexity: O(T * |funcs| * cost(f))
writeFuncResults
  :: (Show x, Num x)
  => [(Header, a RealWorld -> t -> ST RealWorld x)]
  -> (t -> T.Text)
  -> [t]
  -> a RealWorld
  -> FilePath
  -> IO ()
writeFuncResults funcs formatTime terms wld path =
    writeFuncResultsWithContext
        (\_ t -> return t)
        (map (\(header, f) -> (header, \t -> f wld t)) funcs)
        formatTime
        terms
        wld
        path

{-# INLINE toCsvRow #-}
toCsvRow :: [T.Text] -> T.Text
toCsvRow = T.intercalate (T.pack ",") . map escapeCsv

{-# INLINE escapeCsv #-}
escapeCsv :: T.Text -> T.Text
escapeCsv t
    | T.any isSpecial t = T.concat [T.pack "\"", T.replace (T.pack "\"") (T.pack "\"\"") t, T.pack "\""]
    | otherwise         = t
  where
    isSpecial c = c == ',' || c == '"' || c == '\n' || c == '\r'

-- | Convert a value to a text cell.
--
-- Complexity: O(show cost)
tshow :: (Show a) => a -> T.Text
tshow = T.pack . show


-- | Output the Input-Output Table for a specified term in CSV format.
-- Outputs a slice of the specified term from a 3D array (term, row industry, column industry).
--
-- Complexity: O(r * c) (r = number of rows, c = number of columns)
writeTermIO :: (HatVal n,BaseClass b, Ix t, Ix b, Enum b)
            => FilePath -> t -> IOArray (t, b, b) n  -> IO ()
writeTermIO path t arr = do
    ((_, c1Min, c2Min), (_, c1Max, c2Max)) <- getBounds arr
    let rows = [c1Min .. c1Max]
    let cols = [c2Min .. c2Max]
    body <- forM rows $ \r -> do
        cells <- forM cols $ \c -> tshow <$> readArray arr (t, r, c)
        pure (tshow r : cells)
    writeCSV path ((T.pack "" : L.map tshow cols) : body)

-- | Output a 2D IOArray (Input-Output Table or ripple effect matrix) in CSV format.
--
-- Complexity: O(r * c) (r = number of rows, c = number of columns)
writeIOMatrix :: FilePath -> IOArray (Int, Int) Double -> IO ()
writeIOMatrix path arr = do
    ((r1, c1), (r2, c2)) <- getBounds arr
    let rows = [r1 .. r2]
    let cols = [c1 .. c2]
    body <- forM rows $ \r -> do
        cells <- forM cols $ \c -> tshow <$> readArray arr (r, c)
        pure (tshow r : cells)
    writeCSV path ((T.pack "" : L.map tshow cols) : body)
