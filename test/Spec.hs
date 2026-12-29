-- | Assemble the existing suites and the seven domain suites.
module Main (main) where

import qualified Value.MoneyParseSpec as MoneyParseSpec
import qualified Value.MoneyDoubleBinarySpec as MoneyDoubleBinarySpec
import qualified Algebra.ExactReadoutSpec as ExactReadoutSpec
import qualified Algebra.AccumSpec as AccumSpec
import qualified Algebra.ExactSumSpec as ExactSumSpec
import qualified Admission.Spec as AdmissionSpec
import qualified Transfer.RuleSpec as TransferRuleSpec
import qualified Transfer.EntriesOracleSpec as TransferEntriesOracleSpec
import qualified Transfer.BalanceSpec as TransferBalanceSpec
import qualified Algebra.ProjWildcardSpec as ProjWildcardSpec
import qualified Algebra.QueryIndexSpec as QueryIndexSpec
import qualified Algebra.HiddenBaseSpec as HiddenBaseSpec
import qualified Algebra.QueryOracleSpec as QueryOracleSpec
import qualified Algebra.ElementSpec as ElementSpec
import qualified Algebra.UserElementSpec as UserElementSpec
import qualified Algebra.DefinitionSpec as DefinitionSpec
import qualified Posting.PostingSpec as PostingSpec
import qualified Posting.SettleSpec as SettleSpec
import qualified Journal.CarrySpec as CarrySpec
import qualified Journal.SideTotalsSpec as SideTotalsSpec
import qualified Golden.WireFormat as WireFormat
import qualified Algebra.CoreSpec as CoreSpec
import qualified Algebra.PairSpec as PairSpec
import qualified Journal.JournalSpec as JournalSpec
import qualified Journal.NormalFormSpec as NormalFormSpec
import qualified Journal.NormOracleSpec as NormOracleSpec
import qualified Accounting.AdjustmentSpec as AdjustmentSpec
import qualified Accounting.AuditSpec as AuditSpec
import qualified Accounting.VocabularyLawSpec as VocabularyLawSpec
import qualified Accounting.ClosingTargetSpec as ClosingTargetSpec
import qualified Accounting.ClosingOracleSpec as ClosingOracleSpec
import qualified Accounting.ExBaseDefaultSpec as ExBaseDefaultSpec
import qualified Accounting.JcciGrade1Spec as JcciGrade1Spec
import qualified Accounting.JcciSpec as JcciSpec
import qualified Accounting.UsGaapSpec as UsGaapSpec
import qualified Accounting.ConsolidationVocabularySpec as ConsolidationVocabularySpec
import qualified Accounting.RegistrySpec as RegistrySpec
import qualified Accounting.ProcedureLawSpec as ProcedureLawSpec
import qualified IO.InputOutputSpec as InputOutputSpec
import qualified IO.AccountNamesSpec as AccountNamesSpec

main :: IO ()
main = do
    QueryOracleSpec.runTests
    ElementSpec.runTests
    UserElementSpec.runTests
    DefinitionSpec.runTests
    ExactReadoutSpec.runTests
    AccumSpec.runTests
    MoneyParseSpec.runTests
    MoneyDoubleBinarySpec.runTests
    ExactSumSpec.runTests
    AdmissionSpec.runTests
    TransferEntriesOracleSpec.runTests
    TransferRuleSpec.runTests
    TransferBalanceSpec.runTests
    ProjWildcardSpec.runTests
    QueryIndexSpec.runTests
    HiddenBaseSpec.runTests
    PostingSpec.runTests
    SettleSpec.runTests
    CarrySpec.runTests
    SideTotalsSpec.runTests
    WireFormat.checkFixture
    CoreSpec.runTests
    PairSpec.runTests
    JournalSpec.runTests
    NormalFormSpec.runTests
    NormOracleSpec.runTests
    AdjustmentSpec.runTests
    AuditSpec.runTests
    VocabularyLawSpec.runTests
    ClosingTargetSpec.runTests
    ClosingOracleSpec.runTests
    ExBaseDefaultSpec.runTests
    JcciSpec.runTests
    JcciGrade1Spec.runTests
    UsGaapSpec.runTests
    ConsolidationVocabularySpec.runTests
    RegistrySpec.runTests
    ProcedureLawSpec.runTests
    InputOutputSpec.runTests
    AccountNamesSpec.runTests
