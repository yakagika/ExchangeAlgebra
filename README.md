# exchangealgebra

`exchangealgebra` is a Haskell library for [Exchange Algebra](https://www.springer.com/gp/book/9784431209850),
an algebraic description of bookkeeping systems developed by Hiroshi Deguchi. It treats bookkeeping entries
as members of a redundant algebra, so journaling, closing, transfer, and simulation can be written as
function composition and projection.

The library is used in the preprint
[*Accounting State Space as the Minimal Unit for Economic Agent-Based Modeling*](https://doi.org/10.21203/rs.3.rs-8485050/v1)
(Akagi, 2026) as the minimal unit for economic agent-based simulation and
ripple-effect analysis. See the [Publications section](#publications-using-this-library) for citation details.

- Book: <https://www.springer.com/gp/book/9784431209850>
- Paper: <https://repository.kulib.kyoto-u.ac.jp/dspace/bitstream/2433/82987/1/0809-7.pdf>
- Haddock: <https://hackage.haskell.org/package/exchangealgebra>
- Manual (English and Japanese): <https://yakagika.github.io/ExchangeAlgebra/>

## Installation

The package is on Hackage. Pin a specific version in your Stack project:

```yaml
# stack.yaml
extra-deps:
  - exchangealgebra-0.8.1.0
```

```yaml
# package.yaml (your project)
dependencies:
  - exchangealgebra
```

If you need an unreleased revision, you can also point `extra-deps` at a
specific Git commit instead:

```yaml
extra-deps:
  - git: https://github.com/yakagika/ExchangeAlgebra.git
    commit: <commit-sha>
```

Requirements:
- GHC 9.8 or 9.10 (tested with Stackage `lts-23.28` and `lts-24.65`)
- Cabal 3.0 or later

To write simulation models, also add `exchangealgebra-simulation-0.1.0.0` to
`extra-deps`. For an unreleased revision, take both packages from the same
commit. Add the following lines under `commit` at the same indentation as
`commit`:

```yaml
    subdirs:
      - .
      - exchangealgebra-simulation
```

Add `exchangealgebra-simulation` to the dependencies of each component that
imports simulation modules. Bookkeeping alone requires only `exchangealgebra`.

## How to consume this package

Three common use cases:

### 1. Use it as a library dependency

Add `exchangealgebra` to your project's `build-depends` via the Hackage
`extra-deps` pin above (or the Git pin for unreleased revisions). The
`examples/` directory is **not** needed for this; it is only shipped in
this Git repository.

### 2. Run the bundled examples

Clone the repository and build from the root:

```bash
git clone https://github.com/yakagika/ExchangeAlgebra.git
cd ExchangeAlgebra
stack build
stack exec -- contract-economy-spill  # compare restored journals with KeepAll
```

See the [examples directory](https://github.com/yakagika/ExchangeAlgebra/tree/master/examples)
for the full catalog and runtime prerequisites (uv for Python plots,
output directories, etc.).

### 3. Copy or fork a single example

If you want to start from one example without pulling the whole repository,
[`degit`](https://github.com/Rich-Harris/degit) (or its maintained successor `tiged`)
lets you grab just the subtree without git history:

```bash
npx degit yakagika/ExchangeAlgebra/examples my-examples
cd my-examples
# then edit freely as a starting point
```

Check [Versions that build each example](examples/README.md#versions-that-build-each-example)
for the versions and dependencies of each example. In a full clone, build the
simulation examples from the repository root. In a copy made with `degit`,
run `stack build` in the copy, such as `my-examples`. It uses the commit pinned
in the copied `stack.yaml`.

## Module Overview

The core package provides Algebra, Journal, Accounting, and IO. The separate
`exchangealgebra-simulation` package provides the simulation modules.

### Umbrella

The recommended entry point collects the common single-period bookkeeping API.

- `ExchangeAlgebra` — exports named selections of generic algebra, account
  vocabulary and exchange operations, transfers and closing, trial-balance
  balances and findings, financial-statement presentation, CSV and bookkeeping
  output, and value types.
- `ExchangeAlgebra.Accounting` — re-exports the
  Definitions 7-9 accounting bases, exchange decomposition, and transfer core.

### Account vocabulary

These modules define element types for bases and the canonical account metadata vocabulary.

- `ExchangeAlgebra.Accounting.Account` — defines account titles, classifications,
  registry metadata, posting eligibility, and PIMO direction helpers.
- `ExchangeAlgebra.Accounting.Exchange` — defines `ExBaseClass`, `AccountBase`,
  `Exchange`, debit/credit decomposition, balance checks, and account projections.
- `ExchangeAlgebra.Algebra.Element` — defines element types with wildcard matching.
- `ExchangeAlgebra.Algebra.Base` — defines base classes, hat bases, and display helpers for bases.

### Core algebra

These modules implement exchange-algebra values, transformations, and selectable numeric representations.

- `ExchangeAlgebra.Algebra` — defines `Alg`, exchange-algebra operations, projections, and aggregation.
- `ExchangeAlgebra.Algebra.Internal` — exposes the representation behind `Alg`
  for advanced use (all constructors, cache fields, rebuild helpers), but
  carries no stability guarantee.
- `ExchangeAlgebra.Algebra.Transfer` — generic base-rewriting rules that return
  additional entries to add to the original algebra.
- `ExchangeAlgebra.Algebra.Value` — provides fast typed and exact non-negative value types for `Alg` and `Journal`.

### Wildcards: queries versus ledger entries

In a ledger entry's base, `#` is an element that marks a component as
inapplicable. For example, a Cash entry can have `#` in its product component.
In a projection query or a transfer's `from` pattern, `#` matches any value,
including `#` in a ledger entry. In a transfer's `to` pattern, `#` preserves
the source element at that position. Use `mapBasePart` or another mapping
function to replace elements at a component position with a common element.

Matching is one way: a pattern `p` matches a ledger value `e` when `p = #`
or `p = e`. Apply this rule at each component position of the base.
A concrete query does not select a ledger `#`:

```haskell
import ExchangeAlgebra

ledger = 10 .@ Not :< (Cash, (.#)) :: Alg Double (HatBase (AccountTitles, CountUnit))
concreteAmount = norm (proj [Not :< (Cash, Yen)] ledger)  -- 0.0
wildcardAmount = norm (proj [Not :< (Cash, (.#))] ledger) -- 10.0
```

Canonical ordering treats `#` as an ordinary value. The `.==` operator remains
symmetric; use projection or `ExchangeAlgebra.Algebra.Transfer` for one-way
matching against ledger entries.

### Journal

These modules attach notes to terms.

- `ExchangeAlgebra.Journal` — defines metadata-bearing `Journal` values, indexed projections, and journal aggregation.
- `ExchangeAlgebra.Journal.Transfer` — carries entries across notes and reads
  side totals. Use `Accounting.Transfer.transferEntriesBy` for accounting transfers.

### Bookkeeping and reporting

These modules build adjustments, validate reporting boundaries, and produce statements and output.

- `ExchangeAlgebra.Accounting.Entries` — builds period-end adjustment terms from explicit external amounts.
- `ExchangeAlgebra.IO.Output.Statements` — writes journals, account ledgers, trial balances, worksheets, and financial statements as CSV.
- `ExchangeAlgebra.IO.Output.Csv` — provides CSV
  serialization independently of document layouts.
- `ExchangeAlgebra.Accounting.Statements.Group` — defines presentation groups and contra-account netting policy.
- `ExchangeAlgebra.Accounting.TrialBalance.Balance` — the shared `AccountBalance` type and debit-then-credit netting primitives.
- `ExchangeAlgebra.Accounting.TrialBalance.Validation` — reports trial-balance findings and reclassification instructions.
- `ExchangeAlgebra.Accounting.Statements.Metric` — derives typed, read-only metrics without adding terms to the ledger.
- `ExchangeAlgebra.Accounting.Statements.Presentation` — presents a trial balance and its stage as JGAAP financial statements.
- `ExchangeAlgebra.Accounting.Consolidation` — validates consolidation adjustments and preserves worksheet provenance.

### Conversion and assistance

These modules convert external postings safely and expose deterministic account-selection guidance.

- `ExchangeAlgebra.IO.Input` — converts side, account-name, and amount data,
  and validates externally generated entries before constructing journals.
- `ExchangeAlgebra.IO.Input.Csv` — reads a fixed journal CSV schema into normalized external postings.
- `ExchangeAlgebra.IO.Input.Assist` — provides LLM-facing account metadata, suggestions, and validation explanations.

### Optimization

On the development branch, add `exchangealgebra-simulation` to your dependencies
to use the following modules. In version 0.7, `exchangealgebra` provides all three.

- `ExchangeAlgebra.Simulation.Optimize` — defines the strategy-agnostic, monadic `Solver` interface.
- `ExchangeAlgebra.Simulation.Optimize.Annealing` — implements simulated annealing over arbitrary candidate types.
- `ExchangeAlgebra.Simulation.Optimize.GA` — implements a real-coded genetic algorithm over numeric vectors.

Importing both `ExchangeAlgebra` and `ExchangeAlgebra.Journal` unqualified causes name
collisions on `sigma`, `fromList`, `map`, `filter`, and friends. See the recommended import
patterns below.

## Choosing a value type

The value parameter `v` in `Alg v b` / `Journal n v b` is selectable. Pick per
workload. The bare `Double` is the default; `ExchangeAlgebra.Algebra.Value` adds two
`newtype` money types — `MoneyDouble` (fast, FP) and `MoneyDecimal` (exact).

| | `Double` (default) | `MoneyDouble` (`…Value`) | `MoneyDecimal` (`…Value`) |
|---|---|---|---|
| Representation | IEEE-754 binary float | `newtype` over `Double` (identical bits) | exact non-negative base-10 decimal (wraps `Data.Decimal`) |
| Distinct money type | ✗ — a bare numeric type | ✓ — can't be silently mixed with coefficients / draws | ✓ |
| Decimal prices / ratios | approximate | approximate | **exact** |
| Tax / proration (`*`, `/`) | rounding noise | rounding noise | exact intermediates; round explicitly with `bankersRound` / `ceilingRound` |
| Construction-order independence | ✓ for `norm` / `bar` / balance on finite terms, which work from exact sums (`norm` and `bar` round once; balance compares the exact sums); ✗ for the sequential sums of `barWithin` / `balanceWithin` / `diffRLWithin`, whose last digit can shift with the order same-base terms were added | identical to `Double` | ✓ — addition is exact & associative, so every readout, including the sequential sums, is identical regardless of build order |
| Determinism / auditability | `norm` / `bar` / balance are bit-reproducible across reorderings; the sequential sums are not | identical to `Double` | bit-reproducible |
| Memory per value | ~16 B | ~16 B (zero-cost wrapper) | ~40 B + indirection (~2.5×) |
| Speed | fastest | fastest (= `Double`) | slower (boxed `Integer` mantissa arithmetic) |
| Typical use | numeric methods (Leontief inverse, optimization), quick ABM | ABM where you want a *typed* money value distinct from raw `Double` | audited ledgers, bookkeeping, anywhere a total must match decimal arithmetic exactly |

```haskell
import ExchangeAlgebra

entry :: Alg MoneyDecimal (HatBase AccountTitles)
entry = 10.5 .@ Not :< Cash .+ 10.5 .@ Not :< Sales
```

**Measurements with the classic engine.** The six-firm measurements and the
boundary pattern described here refer to the 0.7 examples. The current
`fixed-price-io` uses `Double` throughout and a different random sequence.
In the classic model, `stock(t=1, c=6) = 30.0` with both value types.
At `stock(t=100, c=6)`, the results were `767.960563480499` with `MoneyDouble`
and `767.9605634804993` with `MoneyDecimal`.

The earlier 200-firm benchmark compared `fixed-price-io-spill` with its
`MoneyDecimal` counterpart `sim2` (removed in 0.6.0.0). In those runs,
`MoneyDecimal` ran **~5–7× slower** in wall-clock and used **~15% more memory**
than `MoneyDouble` (consistent at `EA_LASTC`/`EA_LASTTERM` of 40/30 and 80/50 —
e.g. 23.3 s → 4.4 s and 1.42 GB → 1.19 GB at 80/50). The boxed `Integer`-mantissa
decimal arithmetic dominates the runtime, so this is the exactness ↔ speed
trade-off in concrete numbers. `MoneyDouble` is exactly as fast as
bare `Double` (a zero-cost wrapper) and runs everywhere `Double` does — its
subtraction is *signed*, so the negative intermediates that arise inside
`bar` / `(.-)` are fine. (`Number.NonNegative.Double` is **not** a usable value
type for this reason: its `(-)` *errors* on a negative result, which the algebra's
netting produces constantly. Its `HatVal` instance was deprecated in 0.5.0.0
and **removed in 0.6** — use `MoneyDouble` for a non-negative-by-convention
FP money type instead.)

**Boundary pattern (simulations).** Keep ABM parameters, input coefficients and
random draws as `Double`, and convert (`realToFrac`) only where a value *enters
the ledger*; convert reported stocks/profits back to `Double` for visualization.
This pattern applies to a decimal ledger. The current six-firm simulation
uses `Double` throughout.

**Memory use.** Retaining all entries takes space proportional to the number
of entries. A [spill file](#save-and-restore-journal-history) lets you
save completed terms while keeping a shorter window in memory. Restoring
the full journals requires memory for the entire history.

**`fromList` ordering contract.** `EJ.fromList` is a strict `O(N)` left fold. When
two terms share the same note **and** base, they land in one sequence in input
order. `Eq` on the results of `toMap` and `toAlg`, `Binary`, and the sequential sums
of `barWithin`, `balanceWithin`, and `diffRLWithin` observe that order; `Show`
displays sorted terms. For finite terms,
`norm`, `bar`, and balance do not depend on the order for any value type. For
`MoneyDecimal`, the sequential sums do not depend on it either. (`Integer` is
intentionally not offered — it cannot represent the fractional relative prices the
ABM work depends on.)

## Recommended import patterns

`Alg` and `Journal` are abstract: construct them with `(.@)`, `(.+)`,
`fromList`, `mkJournal`, and `(.|)`, and match `Alg` on `Zero` / `(:@)` only.
The representation for multiple terms and its cache fields live in the exposed
`ExchangeAlgebra.Algebra.Internal` module, which carries no stability guarantee.

### Simple single-period bookkeeping

```haskell
import ExchangeAlgebra

main :: IO ()
main = do
    let entry = 100 .@ Not :< Cash .+ 100 .@ Not :< Sales
            :: Alg MoneyDecimal (HatBase AccountTitles)
        context = jcciSecondGradeContext Standalone
    case present context BeforeClosing entry of
        Left issues -> print issues
        Right statements ->
            print (financialStatementRows [CurrentAssetsSection, RevenueSection] statements)
```

### Journal-based work (multi-period, notes, simulation)

```haskell
import           ExchangeAlgebra.Journal
import           ExchangeAlgebra.Accounting.Account
import           ExchangeAlgebra.Accounting.Exchange
import qualified ExchangeAlgebra.Algebra           as EA
import qualified ExchangeAlgebra.Journal           as EJ
import qualified ExchangeAlgebra.Accounting.Transfer as Transfer
```

Even in Journal-centric code you will frequently reach into the Algebra layer (for the `Alg`
type or `EA.proj`, for example). **Using Journal as the unqualified umbrella and pulling the
Algebra layer in as `EA` qualified is the idiomatic style for this library.**

### Modules to import directly (not re-exported by the umbrellas)

Import adjusting and closing entries directly from the core package.
For a simulation, import the model and evaluator from `exchangealgebra-simulation`.

```haskell
import qualified ExchangeAlgebra.Accounting.Entries as Entries
import qualified ExchangeAlgebra.Simulation.Model as Model
import qualified ExchangeAlgebra.Simulation.Eval as Eval
```

## Examples

Runnable usage examples are collected in the `examples/` sub-package on GitHub.
See the [examples directory](https://github.com/yakagika/ExchangeAlgebra/tree/master/examples)
and its [README](https://github.com/yakagika/ExchangeAlgebra/blob/master/examples/README.md) for details.

```bash
stack build
stack exec -- ebex1      # Introductory bookkeeping example
# Create the output directories listed in examples/README.md before running fixed-price-io.
stack exec -- fixed-price-io          # six firms, 100 terms, CSV files and optional Python plots
stack exec -- contract-economy-spill  # restore the journals and compare them with a KeepAll run
```

The repository also keeps short executable samples under `test/api-samples/`; CI compiles and
runs each of them and checks their hand-computed results. Two of them show the core accounting
features in a few dozen lines:

- `test/api-samples/Consolidation.hs`: a consolidation worksheet for a parent and its wholly
  owned subsidiary, with the investment-capital and intercompany-sale eliminations.
- `test/api-samples/InvoiceJournal.hs`: a buyer's journal entry from a Japanese qualified invoice
  with 10% and 8% tax-rate summaries.

## Simulation

Use `exchangealgebra-simulation` from the same revision as the core library.
Import the modules you need directly. The `ExchangeAlgebra.Simulation`
module itself exports no names.

| Task | Module under `ExchangeAlgebra.Simulation` | Entry points |
|---|---|---|
| Define and run a model | `Model` | `mkModel`, `runModel` |
| Advance one term | `Eval` | `runTerm` |
| Build a trade network | `Network` | `tradeNetwork`, `inputCoefficients` |
| Analyze an input-output matrix | `Analysis` | `leontiefInverse`, `rippleEffect` |
| Write a matrix or time series to CSV | `Output` | `writeIOMatrix`, `writeTermIO`, `writeFuncResults`, `writeFuncResultsWithContext` |
| Save and restore journal history | `Spill` | `spillChunk`, `restoreSpill`, `restoreJournals` |

For matrix analysis, use a square array with lower bounds `(1, 1)`.
Pass an industry index within the array bounds to `rippleEffect`.
For `writeFuncResults` and `writeFuncResultsWithContext`, pass a formatter
for the `Time` column and a list of terms in the order you want the rows to appear.

### Save and restore journal history

Open a new binary file for each run. Call `streamModelWith` with
`RowsAndEntries` and pass `spillChunk h` as the sink, where `h` is the
handle of that file. Each completed term contributes one record containing
entries from the accounting and contract journals.
The first record includes the opening entries. The file excludes the
carryover entries that the evaluator generates.

After closing the file, call `restoreSpill` with its path and the original
run settings. It checks that records cover the requested terms in order
and that notes belong to their records. Keep the model and input settings
with the file. The file has no run identifier, so these checks cannot
distinguish runs with the same term range. Restoration reconstructs the
journals in memory. It does not resume the simulation.

From the repository root, run the [contract economy example](examples/simulation/spillContractEconomy.hs):

```bash
stack build exchangealgebra-examples
stack exec -- contract-economy-spill
```

The example writes `examples/simulation/result/open.bin` with a two-term
window, compares both restored journals with a `KeepAll` run, and prints
cumulative imports by producer. It exits with an error if either journal differs.

### Plot the results

`fixed-price-io` writes stock and profit CSV files for six firms before it
calls Python through `uv`. From the repository root, follow the
[output directory instructions](examples/README.md#output-directories-must-exist-before-running),
then run `stack exec -- fixed-price-io`. If plotting fails, the CSV files
remain available. To [regenerate the plots](examples/README.md#python-visualization)
after installing `uv`, run:

```bash
uv run --script examples/basic/visualize_fixedPriceIO.py
```

## Migrating between major versions

### Migrating to 0.8

- Version 0.8 removes `ExchangeAlgebra.Simulate` and its submodules.
  Port classic and Lite models to `ExchangeAlgebra.Simulation.Model` and
  `ExchangeAlgebra.Simulation.Eval`. Use `ExchangeAlgebra.Simulation.Random`
  for named draws, `ExchangeAlgebra.Simulation.Ledger` for retention, and
  `ExchangeAlgebra.Simulation.Spill` for journal history files. Read files
  written by `ExchangeAlgebra.Simulate.Spill` with the version that wrote them.
- Add `exchangealgebra-simulation` for analysis, CSV output, networks, and
  optimization. Keep existing imports under `ExchangeAlgebra.Simulation`.
  Replace the removed `ExchangeAlgebra.Render.Simulation` with
  `ExchangeAlgebra.Simulation.Output` and use `ExchangeAlgebra.Simulation.Analysis`
  for `leontiefInverse` and `rippleEffect`. In calls to `writeFuncResults`
  and `writeFuncResultsWithContext`, import `Data.Text` qualified as `T` and
  replace the argument `(first, lastTerm)` with the two arguments
  `(T.pack . show)` and `[first .. lastTerm]`.
- Rename imports of the five deprecated compatibility modules.
  `ExchangeAlgebra.Simulate.Analysis` and `ExchangeAlgebra.Simulate.Network`
  become `ExchangeAlgebra.Simulation.Analysis` and
  `ExchangeAlgebra.Simulation.Network`. In imports of `ExchangeAlgebra.Optimize`,
  `ExchangeAlgebra.Optimize.Annealing`, and `ExchangeAlgebra.Optimize.GA`,
  replace the prefix `ExchangeAlgebra.Optimize` with
  `ExchangeAlgebra.Simulation.Optimize`.
- Remove the `visualize` flag from your build settings. Version 0.8 removes
  the Chart plotting functions. Write CSV files and
  [plot the results with Python](#plot-the-results).

### Migrating to 0.7.0.0

`0.7.0.0` is a major (breaking) release. It lets closing, audits, financial
statements, and consolidation worksheets take your own account title type.
Update renamed names, error-type imports, and exhaustive matches as described
here. See the
[changelog](https://hackage.haskell.org/package/exchangealgebra/changelog) for
the full per-name migration tables.

- **Renamed names.** `AxisKey` becomes `ElementKey`, `filterByAxis` becomes
  `filterByNoteField`, `HasTermAxis` and `termOf` become `HasNotePeriod` and
  `periodOf`, and `projCapitalStock` becomes `projNonContraCreditEquity`. The
  changelog lists all 16 renamed names.
- **Account title types.** `ExBaseClass` has an associated type `TitleOf`
  (default `AccountTitles`). Instances that keep the default need no change.
  Error, audit, worksheet, and statement types have `*Of` versions over the
  title type. Import constructors through the `*Of(..)` name next to the old
  type name, for example `import ExchangeAlgebra.IO.Input (ConvErrorOf(..), ConvError)`.
- **Closing errors.** `closingEntries` returns `Either (ClosingError v b) (Alg v b)`.
  Match a transfer failure as `Left (ClosingTransferError e)` and add a case
  for `Left (InvalidClosingTarget title violation)`.
- **Note operator.** `(.|)` is `infix 5` and binds more tightly than `(.+)`.
  Put parentheses around an algebra sum before its note, as in
  `(10 .@ Not :< Cash .+ 10 .@ Not :< Sales) .| "sale"`. An expression written
  for the old fixity that no longer parses as intended is a type error.
- **Dates in bases.** Replace `Day` with `Wild Day` in base types and write a
  concrete date as `Exactly d`.
- **Account titles.** Exhaustive `case` expressions on `AccountTitles` need a
  case for the new `DirectorsCompensations`. Replace `Commutation` with
  `CommunicationExpenses`.
- **Removed modules and audits.** The deprecated accounting and algebra
  compatibility modules are removed; the changelog maps each to its
  replacement. Replace `trialBalanceFindings` with the audits in
  `ExchangeAlgebra.Accounting.Audit`.
- **Output changes.** Twelve English account names change, for example
  `Retained earnings` becomes `Retained earnings brought forward`. Addition
  keeps terms on the same base in input order, so `Eq` and the `Binary` bytes
  can differ from 0.6. `norm`, `bar`, and closing return the same values for
  finite terms.

For the changes after 0.7, see [Migrating to 0.8](#migrating-to-08).

### Migrating to 0.6.0.0

`0.6.0.0` is a major (breaking) release. Update imports, transfer composition,
and value instances as described here. See the
[changelog](https://hackage.haskell.org/package/exchangealgebra/changelog) for the full per-name migration tables.

- **Transfers add entries.** Transfer and closing functions return additional
  entries without rewriting the original terms. Add the returned entries
  with `(.+)`. `ExchangeAlgebra.Algebra.Transfer` and
  `ExchangeAlgebra.Journal.Transfer` replace their contents under the same
  module names; see **Removed** in the changelog.
- **Root exports are explicit.** `ExchangeAlgebra` has an explicit export
  list. Import names such as `writeTermIO` from their owning modules; see
  **Breaking changes without a compatibility shim** in the changelog.
- **Accounting names moved.** `ExchangeAlgebra.Algebra`,
  `ExchangeAlgebra.Algebra.Base`, `ExchangeAlgebra.Algebra.Internal`, and
  `ExchangeAlgebra.Journal` no longer re-export accounting names. Import their
  accounting owners, or use `import ExchangeAlgebra`, which still provides
  all these accounting names.
- **Module moves.** Version 0.7.0.0 removes the deprecated accounting and
  algebra compatibility modules. See [Removed in the changelog](ChangeLog.md#removed-1)
  for replacement imports. Version 0.8 removes the five deprecated simulation
  compatibility modules: `ExchangeAlgebra.Simulate.Analysis`,
  `ExchangeAlgebra.Simulate.Network`, `ExchangeAlgebra.Optimize`,
  `ExchangeAlgebra.Optimize.Annealing`, and `ExchangeAlgebra.Optimize.GA`. See [Migrating to 0.8](#migrating-to-08).
- **Exact variants are merged.** The `*Exact` functions and
  `ExchangeAlgebra.Algebra.Exact` and `ExchangeAlgebra.Journal.Exact` modules
  are removed. Ordinary functions provide the same readouts; for example,
  replace `normExact` with `norm`, which returns the value directly.
- **Text instead of String.** Public API fields carrying human-readable text
  now use `Text`. Enable `OverloadedStrings` or pass text with `Data.Text.pack`;
  see the changelog for the affected fields and the exceptions.
- **Custom `HatVal` instances.** Implement `valueError`, `Accum`, all eight
  accumulator methods, and `roundRational`. Missing methods fail at run time.
  See the **Custom `HatVal` instances implement** item in the changelog for
  the signatures, helper functions, and laws.

### Migrating to 0.5.0.0

`0.5.0.0` is a major (breaking) release. Most users need no changes — `Double`
ledgers keep working and render identically. Four things to know:

- **Custom `HatVal` instances**: `HatVal` dropped its `RealFloat` superclass and
  added `showValue :: n -> String`. If you defined your own `HatVal` instance, add
  a `showValue` (how the value prints inside `Alg`'s `Show`). If you relied on
  `HatVal n => RealFloat n` in a signature, add the `RealFloat` constraint
  explicitly. The built-in `Double` / `NN.Double` instances are unchanged.
- **`fromList` accumulation order**: now a strict left fold. The multiset is
  preserved, but if you compared `Show` / `Eq` / serialized output of a
  `fromList`-built journal byte-for-byte, the same-(note,base) sequence order may
  differ. Switch such ledgers to `MoneyDecimal` for order-independent results, or
  compare via `norm` / `bar` / `balanceBy` rather than raw structure.
- **Abstract `Alg` / `Journal`**: pattern-match `Alg` on `Zero`
  and `(:@)` only and build values with `(.@)`, `(.+)`, `fromList`, `mkJournal`,
  and `(.|)`. Code that constructed `Liner` directly must import
  `ExchangeAlgebra.Algebra.Internal` (the exposed `Alg` representation module,
  which carries no stability guarantee). Rebuild journals with `mkJournal`,
  `(.|)`, or `fromList`.

(`0.5.0.0` also includes the `union` zero-base correctness fix first shipped in
`0.4.1.1`; see the changelog.)

## Documentation

- Haddock: <https://hackage.haskell.org/package/exchangealgebra>
- Manual (English and Japanese): <https://yakagika.github.io/ExchangeAlgebra/>. It records a journal entry in exchange algebra
  step by step and covers the Algebra, Journal, Accounting, and IO layers of the Hackage release named in its title.

## License

Licensed under the MIT license. See [LICENSE.txt](LICENSE.txt) for the full text.

## Publications using this library

- Kaya Akagi.
  *Accounting State Space as the Minimal Unit for Economic Agent-Based
  Modeling: Advancing Ripple Effect Analysis in Real-Time Economy.*
  Research Square, preprint (Version 1), posted 5 January 2026.
  DOI: [10.21203/rs.3.rs-8485050/v1](https://doi.org/10.21203/rs.3.rs-8485050/v1)

  The preprint used the classic engine and the ripple examples preserved in tag
  [archive/research-examples-pre-p4](https://github.com/yakagika/ExchangeAlgebra/tree/archive/research-examples-pre-p4/examples).

If you use this library in academic work, please cite the preprint above.
A `CITATION.cff` file at the repository root provides BibTeX and
plain-text forms via GitHub's "Cite this repository" button.

## References

- Hiroshi Deguchi and Bunpei Nakano.
  *Axiomatic Foundations of Vector Accounting.*
  Systems Research, Vol. 3, No. 1, pp. 31–39, 1986.
  Pergamon Press.
  DOI: [10.1002/sres.3850030105](https://doi.org/10.1002/sres.3850030105)

  The axiomatic origin of Exchange Algebra. This paper formalizes double-entry
  bookkeeping as an accounting vector space over `Γ = Λ ∪ Λ̂` (account titles
  and their dual hats). It introduces the five transaction axioms and derives
  the debit/credit partition and the balance
  principle (`|y_L| = |y_R|`) purely algebraically.

- Hiroshi Deguchi. *Economics as an Agent-Based Complex System:
  Toward Agent-Based Social Systems Sciences.* Springer, 2004.
  ISBN 978-4-431-20985-0.
  <https://openlibrary.org/isbn/9784431209850>
- Hiroshi Deguchi. Exchange Algebra (PDF).
  <https://repository.kulib.kyoto-u.ac.jp/dspace/bitstream/2433/82987/1/0809-7.pdf>
