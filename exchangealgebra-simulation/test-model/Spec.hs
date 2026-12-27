module Main (main) where

import Test.Hspec (hspec)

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
import TreeCommitSpec (parallelAgentsSpec, treeCommitSpec)
import U14TemplateSpec (u14TemplateSpec)

main :: IO ()
main = hspec $ do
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
  treeCommitSpec
  parallelAgentsSpec
  u14TemplateSpec
