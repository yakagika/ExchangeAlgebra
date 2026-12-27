module Main (main) where

import Test.Hspec (hspec)

import AllocationSpec (allocationSpec)
import CapitalValidationSpec (capitalValidationSpec)
import CarryIntervalSpec (carryIntervalSpec)
import IndexedLedgerSpec (indexedLedgerSpec)
import LedgerReferenceSpec (ledgerReferenceSpec)
import ObservedRowsSpec (observedRowsSpec)
import OrderSpec (orderSpec)
import SubRecordSpec (subRecordSpec)
import CoefficientTableSpec (coefficientTableSpec)
import ComponentsKitSpec (componentsKitSpec)
import ContinuationSpec (continuationSpec)
import ContractEconomySpec (contractEconomySpec)
import ContractSpec (contractSpec)
import FixedPriceIOSpec (fixedPriceIOSpec)
import SampleModelSpec (sampleModelSpec)
import SpillSpec (spillSpec)
import TemplatePolySpec (templatePolySpec)
import qualified TermPurposeSpec
import TradersSpec (tradersSpec)
import ParallelAgentsSpec (parallelAgentsSpec)
import U14TemplateSpec (u14TemplateSpec)

main :: IO ()
main = hspec $ do
  allocationSpec
  capitalValidationSpec
  carryIntervalSpec
  indexedLedgerSpec
  ledgerReferenceSpec
  observedRowsSpec
  orderSpec
  subRecordSpec
  coefficientTableSpec
  componentsKitSpec
  continuationSpec
  contractEconomySpec
  contractSpec
  fixedPriceIOSpec
  sampleModelSpec
  spillSpec
  templatePolySpec
  TermPurposeSpec.spec
  tradersSpec
  parallelAgentsSpec
  u14TemplateSpec
