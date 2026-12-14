{-# LANGUAGE CPP #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE DerivingStrategies #-}

-- | Standard ways to obtain an input coefficient table: a dense table from external data
-- ('coefficientsFromRows'), random coefficients that satisfy their conditions by construction
-- ('randomTable' and 'randomCoefficients'), and the optional productiveness check a model composes
-- at its input boundary ('productive'). A table written by hand still goes through
-- 'ExchangeAlgebra.Simulation.Template.InputOutput.Technology.mkCoefficients'.
--
-- Layer: template (fixed-price input-output). It uses the production
-- coefficients of "ExchangeAlgebra.Simulation.Template.InputOutput.Technology", the product map of
-- "ExchangeAlgebra.Simulation.Template.Vocabulary.Product", and the core's input-boundary generator
-- ('ExchangeAlgebra.Simulation.Random.setupGenerator'). A model's @setup@ and a driver's input
-- reader use it. A CSV or JSON reader passes the rows to the library.
--
-- Rows and columns are the producing sectors of a validated product map in ascending sector order:
-- row @j@ is the good of the @j@-th sector, column @i@ the @i@-th sector. The numbering of the
-- sectors (from zero or from one) is the map's, not the table's.
--
-- Reading order: 'TableError', then 'coefficientsFromRows', then t'RandomTable', 'randomTable', and
-- 'randomCoefficients', and last 'productive'.
module ExchangeAlgebra.Simulation.Template.InputOutput.CoefficientTable
  ( -- * Errors
    TableError(..)
    -- * Tables from external data
  , coefficientsFromRows
    -- * Random tables
  , DropThreshold
  , RandomTable
  , randomTable
  , randomCoefficients
    -- * Productiveness
  , productive
  ) where

#if !MIN_VERSION_base(4,20,0)
import Data.Foldable (foldl')
#endif
import Data.Bifunctor (first)
import Data.Foldable (traverse_)
import Data.List (mapAccumL)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import Data.Set (Set)
import qualified Data.Set as Set
import System.Random (StdGen, uniformR)

import ExchangeAlgebra.Simulation.Random (Seed, setupGenerator)

import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( Good
                                , InputCoefficient
                                , SectorId(..)
                                , finiteNonNegative)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product ( ProductMap
                                   , productEntries
                                   , producedGoods
                                   , producersOf)
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients(..)
                                       , TechnologyError
                                       , mkCoefficients)

------------------------------------------------------------------
-- * Errors
------------------------------------------------------------------

-- | Why a table, a random specification, or the productiveness check was rejected. All are input
-- rejections at the model's or the driver's boundary (failure kind (a)). Element errors keep the
-- template's 'TechnologyError'.
data TableError
  = NoSector
    -- ^ The product map has no producing sector.
  | SharedGood Good (Set SectorId)
    -- ^ A good with more than one producer: its row would stand for several sectors.
  | RowCount Int Int
    -- ^ Expected rows (one per producer) and the rows given.
  | RowLength Good Int Int
    -- ^ The good of the first row whose length differs, the expected length, and its length.
  | ElementRejected TechnologyError
    -- ^ The first rejected element (negative or not finite): in row-major order for
    -- 'coefficientsFromRows', in ascending key order for 'productive'.
  | ColumnSumRejected InputCoefficient
    -- ^ A random column sum that is negative, not finite, or positive below the smallest normal
    -- 'Double' (@2^-1022@).
  | ThresholdOutsideUnit DropThreshold
    -- ^ A random drop threshold outside @[0, 1)@.
  | NotProductive SectorId InputCoefficient
    -- ^ The first sector, in ascending order, whose column sum is not below one, and the sum.
  deriving stock (Eq, Show)

------------------------------------------------------------------
-- * Tables from external data
------------------------------------------------------------------

-- | Checks existence, then the smallest good shared by several producers.
validateProducts :: ProductMap -> Either TableError ()
validateProducts products
  | null (productEntries products) = Left NoSector
  | (good, sectors) : _ <- shared  = Left (SharedGood good sectors)
  | otherwise                      = Right ()
  where
    -- Enumerate shared goods in good order, independently of producer order.
    shared :: [(Good, Set SectorId)]
    shared = [(good, sectors)
             | good <- Set.toAscList (producedGoods products)
             , let sectors = producersOf products good
             , Set.size sectors > 1]

-- | A dense table from external data. Row @j@ holds the inputs of the @j@-th producer's good, one
-- per producer in the same order, so element @i@ of row @j@ becomes the coefficient
-- @c_{g_j, s_i}@ of good @g_j@ in sector @s_i@ (Definition 6.3.1). Zero entries are not stored,
-- as in a hand-written sparse table.
--
-- Checks, first failure wins: a producer exists ('NoSector'), every good has one producer
-- ('SharedGood', the smallest such good), the row count ('RowCount'), each row's length in row
-- order ('RowLength'), then each element in row-major order ('ElementRejected'). Pure; total.
coefficientsFromRows :: ProductMap -> [[InputCoefficient]] -> Either TableError Coefficients
coefficientsFromRows products rows = do
  validateProducts products
  checkRows
  checked <- first ElementRejected (mkCoefficients triples)
  let Coefficients table = checked
  pure (Coefficients (Map.filter (> 0) table))
  where
    -- Producer order determines both axes, even when good numbers differ.
    entries :: [(SectorId, Good)]
    entries = productEntries products

    count :: Int
    count = length entries

    -- Shape errors precede every element error.
    checkRows :: Either TableError ()
    checkRows
      | length rows /= count = Left (RowCount count (length rows))
      | otherwise            = traverse_ checkLength (zip (map snd entries) rows)

    -- Report the first malformed row before inspecting any coefficient.
    checkLength :: (Good, [InputCoefficient]) -> Either TableError ()
    checkLength (good, row)
      | length row /= count = Left (RowLength good count (length row))
      | otherwise           = Right ()

    -- Keep row-major validation order before removing zero coefficients.
    triples :: [(Good, SectorId, InputCoefficient)]
    triples = [(good, sector, value)
              | (good, row) <- zip (map snd entries) rows
              , (sector, value) <- zip (map fst entries) row]

------------------------------------------------------------------
-- * Random tables
------------------------------------------------------------------

-- | A uniform draw on @[0, 1]@ below this value is dropped from its column (unless it is the
-- column's largest). Meaningful in @[0, 1)@, which 'randomTable' checks.
type DropThreshold = Double

-- | A validated specification of random coefficients: the producers, the column sum, and the drop
-- threshold. Built only by 'randomTable', so 'randomCoefficients' cannot fail.
data RandomTable = RandomTable ProductMap InputCoefficient DropThreshold

-- | Checks a random specification, first failure wins: a producer exists ('NoSector'), every good
-- has one producer ('SharedGood'), the column sum is zero or a finite normal 'Double' (at least
-- @2^-1022@; 'ColumnSumRejected'), and the threshold lies in @[0, 1)@ ('ThresholdOutsideUnit').
-- The lower bound keeps every positive column non-empty after rounding (see
-- 'randomCoefficients'). The number of producers is assumed at most @2^52@ and not checked: a
-- product map that large does not fit in memory. Pure; total.
randomTable :: ProductMap
            -> InputCoefficient
            -> DropThreshold
            -> Either TableError RandomTable
randomTable products columnSum threshold = do
  validateProducts products
  checkNumbers
  pure (RandomTable products columnSum threshold)
  where
    -- Check S before theta so combined input errors have a fixed precedence.
    checkNumbers :: Either TableError ()
    checkNumbers
      | not (finiteNonNegative columnSum)
        || (columnSum > 0 && columnSum < encodeFloat 1 (-1022))
        = Left (ColumnSumRejected columnSum)
      | isNaN threshold || threshold < 0 || threshold >= 1
        = Left (ThresholdOutsideUnit threshold)
      | otherwise
        = Right ()

-- | Converts a finite non-negative draw column to its stored coefficients. The first largest
-- draw survives the threshold. Rational normalization rounds each coefficient once; an all-zero
-- column assigns the whole validated sum to the first row. An empty row domain stores nothing.
-- Row goods must be distinct: good equality identifies the retained maximum row.
columnFromDraws :: InputCoefficient
                -> DropThreshold
                -> [(Good, Double)]
                -> [(Good, InputCoefficient)]
columnFromDraws _ _ [] = []
columnFromDraws columnSum threshold draws@(leading : rest)
  | total > 0     = [(good, value)
                   | (good, draw) <- kept
                   , let value = normalizedValue draw
                   , value > 0]
  | columnSum > 0 = [(fst leading, columnSum)]
  | otherwise     = []
  where
    -- Strict comparison preserves the first row in a tie for the largest draw.
    largest :: (Good, Double)
    largest = foldl' larger leading rest

    -- Prefer the earlier row when draws tie.
    larger :: (Good, Double) -> (Good, Double) -> (Good, Double)
    larger earlier later
      | snd later > snd earlier = later
      | otherwise               = earlier

    -- Retain threshold survivors and the first maximum, in the original row order.
    kept :: [(Good, Double)]
    kept = filter (\(good, draw) -> draw >= threshold || good == fst largest) draws

    -- One rounding after the exact product and quotient, never a Double intermediate.
    normalizedValue :: Double -> InputCoefficient
    normalizedValue draw = fromRational (toRational columnSum * toRational draw / total)

    -- U is exact, including draws too small for a Double product with S.
    total :: Rational
    total = sum (map (toRational . snd) kept)

-- | Random coefficients satisfying the specification by construction. Column @s_i@ uses the
-- generator @setupGenerator seed "coefficients" k@ for @s_i = SectorId k@, so a column depends on
-- its sector's identifier and not on its position. It takes one @uniformR (0, 1)@ draw per row in
-- row order (ascending sector order of the producers' goods), threading the generator, and keeps
-- the draws not below the threshold together with the first largest draw. Each kept draw @u_g@
-- becomes, with exact rational arithmetic and one rounding to 'Double' per coefficient,
--
-- > c_{g, s_i} = fromRational (S * u_g / sum_{kept k} u_k)
--
-- A column whose largest draw is zero puts the whole sum @S@ on its first row. Zero coefficients
-- are not stored, so a column with @S = 0@ is empty. A column with @S > 0@ stores at least its
-- largest draw's coefficient, which is at least @S / n@ before rounding for @n@ producers and so
-- does not round to zero when @S >= 2^-1022@ (and @n <= 2^52@); the exact sum of its stored
-- coefficients is within @2^-53 * S + n * 2^-1075@ of @S@. The per-column step (draws to stored
-- coefficients) is a non-exported top-level function, so its zero-draw branch can be checked in
-- the module's scope. Pure; total.
randomCoefficients :: Seed -> RandomTable -> Coefficients
randomCoefficients seed (RandomTable products columnSum threshold) =
  Coefficients (Map.fromList (concatMap column (productEntries products)))
  where
    -- Build one stored column from the stream belonging to its sector identifier.
    column :: (SectorId, Good) -> [((Good, SectorId), InputCoefficient)]
    column (sector@(SectorId stream), _) =
      [((good, sector), value) | (good, value) <- columnFromDraws columnSum threshold draws]
      where
        -- One draw per producer, threading this sector's identifier-based stream.
        draws :: [(Good, Double)]
        draws = snd $ mapAccumL draw (setupGenerator seed "coefficients" stream)
                                     (map snd (productEntries products))

    -- Advance the generator once and associate the draw with this row good.
    draw :: StdGen -> Good -> (StdGen, (Good, Double))
    draw generator good = (snd drawn, (good, fst drawn))
      where
        -- Pair the draw with the generator after this row.
        drawn :: (Double, StdGen)
        drawn = uniformR (0, 1) generator

------------------------------------------------------------------
-- * Productiveness
------------------------------------------------------------------

-- | Optional check a model composes at its input boundary: every column sum is below one, the
-- sufficient condition that some non-negative output meets every positive final demand. The
-- table's constructor is public, so the check first rejects a non-finite or negative stored
-- element in ascending @(good, sector)@ order ('ElementRejected'; within one element a non-finite
-- value, @-Infinity@ included, is reported before a negative one, as in
-- 'ExchangeAlgebra.Simulation.Template.InputOutput.Technology.mkCoefficients'). The sum then runs
-- exactly (in 'Rational') over every stored coefficient of the column, imported inputs included,
-- and must be below one. Returns the table unchanged, or the first sector in ascending order whose
-- exact sum is not below one with that sum rounded once ('NotProductive'). A model that studies
-- unproductive tables leaves it out. Pure; total.
productive :: Coefficients -> Either TableError Coefficients
productive original@(Coefficients table) = do
  _ <- first ElementRejected $ mkCoefficients
    [(good, sector, value) | ((good, sector), value) <- Map.toAscList table]

  traverse_ checkColumn (Map.toAscList totals)
  pure original
  where
    -- Sum all domestic and imported inputs exactly before testing the strict bound.
    totals :: Map SectorId Rational
    totals = Map.fromListWith (+)
      [(sector, toRational value) | ((_, sector), value) <- Map.toAscList table]

    -- Reject the first sector whose exact sum reaches the strict bound.
    checkColumn :: (SectorId, Rational) -> Either TableError ()
    checkColumn (sector, total)
      | total >= 1 = Left (NotProductive sector (fromRational total))
      | otherwise  = Right ()
