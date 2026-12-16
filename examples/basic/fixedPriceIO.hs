{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

-- | Six firms buy missing inputs at one yen per unit, then produce a fixed quantity.
-- The fixed-price template supplies the input table and production technology.
-- Each term ends with a stock observation and a reading of that term's sales and purchases.
-- Start with 'Event' for the model and 'main' for the two runs.
module Main (main) where

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import Data.Map.Strict (Map)
import qualified Data.Map.Strict as Map
import qualified Data.Set as Set
import qualified Data.Text as Text
import GHC.Generics (Generic)
import System.Exit (ExitCode(..), die)
import System.IO ( Handle
                 , IOMode(WriteMode)
                 , hPutStrLn
                 , withFile )
import System.IO.Error (tryIOError)
import System.Process (rawSystem)

import ExchangeAlgebra.Accounting.Account (AccountTitles(..))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount, Yen), (.#))
import qualified ExchangeAlgebra.Algebra.Base as Base
import ExchangeAlgebra.IO.Output.Csv (writeCSV)
import qualified ExchangeAlgebra.Journal as Journal
import ExchangeAlgebra.Simulation.Context ( Act
                                          , Entries
                                          , Side(..)
                                          , Sided(..)
                                          , (.+)
                                          , (.@)
                                          , accounts
                                          , atStart
                                          , me
                                          , own
                                          , param
                                          , population
                                          , post
                                          , sigma
                                          , stage )
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Ledger (LedgerPolicy(CarryoverAfter))
import ExchangeAlgebra.Simulation.Model
import ExchangeAlgebra.Simulation.Template.FixedPriceIO ( SelfInputStock(SelfInputInProducts)
                                                        , located
                                                        , observeFirms
                                                        , output
                                                        , producers
                                                        , randomCoefficients
                                                        , randomTable
                                                        , unconstrained )
import ExchangeAlgebra.Simulation.Template.InputOutput.Technology ( Coefficients
                                                                 , TechnologyPolicy
                                                                 , coefficient )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes ( AccountBase
                                                          , AccountKey
                                                          , Good(..)
                                                          , Quantity
                                                          , SectorId(..) )
import ExchangeAlgebra.Simulation.Template.Vocabulary.Product (identityProducts, ownerOf)
import ExchangeAlgebra.Simulation.Types ( Readers(readNet)
                                        , Signed(getSigned)
                                        , Term
                                        , singleTermWindow
                                        , toTerm
                                        , unTerm )

------------------------------------------------------------------
-- * The economy
------------------------------------------------------------------

-- | Events in execution order. Purchases start in term 2.
data Event
  = SalesPurchase -- ^ Fill each firm's opening deficit of other firms' goods.
  | Production    -- ^ Produce even when the firm lacks inputs.
  deriving stock (Eq, Ord, Show, Enum, Bounded, Generic)
  deriving anyclass (Hashable, Binary, NFData)

-- | Parameters common to all firms throughout one scenario.
data Economy = Economy
  { steadyProduction :: !Quantity                      -- ^ Units per firm per term.
  , technology       :: !(TechnologyPolicy AccountKey) -- ^ Fixed input requirements.
  }

-- | Each producer owns the accounts for its own good and the materials it buys.
data FixedPrice

instance ModelSig FixedPrice where
  type EventT       FixedPrice = Event
  type KeyT         FixedPrice = SectorId
  type BaseT        FixedPrice = AccountBase
  type ParamsT      FixedPrice = Economy
  type AgentParamsT FixedPrice = Good

  stageOf _ SalesPurchase = stage purchases
  stageOf _ Production    = stage production

-- | Open with 20 units of each firm's own product and no purchased materials.
initialEconomy :: Map SectorId Good -> Coefficients -> Quantity -> Setup FixedPrice
initialEconomy firms table plan = Setup
  { setupParams    = Economy { steadyProduction = plan
                             , technology       = unconstrained table }
  , setupAgents    = firms
  , setupShared    = ()
  , setupAccounts  = atStart [sigma (Map.toAscList firms) opening]
  , setupContracts = atStart [] }
  where
    opening :: (SectorId, Good) -> Entries AccountBase
    opening (sector, good) = 20 .@ Not :< (Products, good, ownerOf sector, Amount)

-- | Read each other good's opening balance. The buyer pays for the full shortfall.
-- This economy records purchases at delivery, so its gross profit uses Purchases.
purchases :: Act FixedPrice ()
purchases = do
  buyer  <- me
  firms  <- population
  ledger <- accounts

  let purchase :: (SectorId, Good) -> Entries AccountBase
      purchase (seller, good) =
        let customer = ownerOf buyer
            supplier = ownerOf seller
            material = (RawMaterials, good, customer, Amount)

            shortage :: Quantity
            shortage = max 0
                     $ negate
                     $ getSigned
                     $ readNet ledger material
        in    shortage .@ Not :< material
           .+ shortage .@ Hat :< (Cash,      (.#), customer, Yen)
           .+ shortage .@ Not :< (Purchases, (.#), customer, Yen)
           .+ shortage .@ Not :< (Cash,      (.#), supplier, Yen)
           .+ shortage .@ Not :< (Sales,     (.#), supplier, Yen)
           .+ shortage .@ Hat :< (Products,  good, supplier, Amount)

  let sellers = Map.toAscList $ Map.delete buyer firms
  post $ sigma sellers purchase

-- | The template takes self inputs from Products and other inputs from RawMaterials.
-- Any resulting shortage of the latter is visible at the next SalesPurchase.
production :: Act FixedPrice ()
production = do
  sector <- me
  good   <- own id
  policy <- param technology
  plan   <- param steadyProduction
  post $ output policy SelfInputInProducts (located sector ()) good plan

------------------------------------------------------------------
-- * Term reports
------------------------------------------------------------------

-- | Net units of each firm's own product after sales, self inputs, and production.
stocks :: Observation FixedPrice
stocks = observeFirms TermEnd "stock" $ \sector good ledger ->
  getSigned $ readNet ledger (Products, good, ownerOf sector, Amount)

-- | Gross profit in yen. Only Sales and Purchases contribute to the gross profit
-- transfer in this model. Both occur on the Not side in this term's entries.
grossProfit :: Journals FixedPrice -> SectorId -> Double
grossProfit journals sector = amount Sales - amount Purchases
  where
    amount :: AccountTitles -> Double
    amount title = Journal.norm
                 $ Journal.projWithBase [Base.Not Base.:< (title, (.#), ownerOf sector, Yen)]
                 $ accountJournal journals

-- | Write the period number and one numeric field per firm in sector order.
writeTerm :: Handle -> Term -> [Double] -> IO ()
writeTerm handle term values =
  hPutStrLn handle $ show (unTerm term) <> concatMap ((',' :) . show) values

-- | Write balances from the observation and flows from the current term alone.
writeResults :: Handle -> Handle -> TermChunk FixedPrice -> IO ()
writeResults stockFile profitFile chunk = do
  journals <- maybe (die "Missing term entries") pure (chunkJournals chunk)
  let term = chunkTerm chunk
  writeTerm stockFile term (map obsValue (chunkRows chunk))
  writeTerm profitFile term (map (grossProfit journals) sectors)

------------------------------------------------------------------
-- * Scenarios and output
------------------------------------------------------------------

-- | Producer numbers also give the order of the columns in all three tables.
sectors :: [SectorId]
sectors = map SectorId [1 .. 6]

-- | The two scenarios share the coefficient file in this directory.
csvDirectory :: FilePath
csvDirectory = "examples/basic/result/csv/fixedPriceIO/"

-- | Input goods by row, consuming firms by column. Missing coefficients are zero.
writeTable :: Coefficients -> IO ()
writeTable table = writeCSV (csvDirectory <> "io.csv") (header : rows)
  where
    header :: [Text.Text]
    header = "" : [Text.pack (show number) | SectorId number <- sectors]

    rows :: [[Text.Text]]
    rows = [ Text.pack (show number) : map (Text.pack . show . coefficient table good) sectors
           | SectorId number <- sectors
           , let good = Good number ]

-- | Run one production plan and write the two series before discarding each term.
runScenario :: Run Term -> String -> Setup FixedPrice -> IO ()
runScenario run name economy =
  withFile (directory <> "stock.csv") WriteMode $ \stockFile ->
  withFile (directory <> "profit.csv") WriteMode $ \profitFile -> do
    hPutStrLn stockFile (header "Stock")
    hPutStrLn profitFile (header "Profit")
    result <- streamModelWith @FixedPrice (withRetention (CarryoverAfter singleTermWindow))
                                          economy
                                          run
                                          stocks
                                          RowsAndEntries
                                          (writeResults stockFile profitFile)
    either (die . show) (const (pure ())) result
  where
    directory = csvDirectory <> name <> "/"

    header :: String -> String
    header label = "Time" <> concat ["," <> label <> "_" <> show i | SectorId i <- sectors]

-- | Draw the coefficients once. The input ratio includes self inputs in each column.
-- A missing uv executable or a failed plot leaves both scenarios' CSVs available.
main :: IO ()
main = do
  products <- either (die . show) pure $ identityProducts (Set.fromList sectors)
  let inhouseRatio = 0.4
  specification <- either (die . show) pure $ randomTable products inhouseRatio 0.1

  let run   = Run (toTerm 1, toTerm 100) 2025
      table = randomCoefficients (runSeed run) specification

      economy :: Quantity -> Setup FixedPrice
      economy = initialEconomy (producers products) table

  writeTable table
  runScenario run "default-prod" (economy 10)
  runScenario run "plus-prod" (economy 12)

  result <- tryIOError
          $ rawSystem "uv" ["run", "--script", "examples/basic/visualize_fixedPriceIO.py"]
  case result of
    Left problem             -> putStrLn ("Plotting failed: " <> show problem)
    Right (ExitFailure code) -> putStrLn ("Plotting failed with exit code " <> show code)
    Right ExitSuccess        -> putStrLn "Python plots written."
