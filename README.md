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
  - exchangealgebra-0.7.0.1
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
- The plotting module `ExchangeAlgebra.Simulate.Visualize` is off by default.
  To use it, install the Cairo / Pango / Freetype system libraries (on macOS:
  `brew install cairo pango`) and enable `visualize` with
  `stack build --flag exchangealgebra:visualize` or set `visualize: true`
  under `flags` → `exchangealgebra` in `stack.yaml`. The `fixed-price-io`
  example uses Python for plots and runs without this module.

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

A standalone `examples/stack.yaml` (pinned to the Hackage release) is checked in,
so `cd examples && stack build` works after a sparse-clone or `degit` without
needing the rest of the repository.

## Module Overview

The following entry points describe the 0.6 API. The layers are Algebra, Journal, Accounting, IO, and Simulation.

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

Spill writing, checked reading, and ledger restoration live in `Simulate.Spill`.
Import `Simulation.Output` for simulation writers; these functions are separate
from the root bookkeeping API.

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

The earlier 200-company benchmark compared `fixed-price-io-spill` with its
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
The ledger arithmetic in between is then exact. The bundled bookkeeping and
simulation examples follow this pattern.

**Large scale: precision × memory trade-off.** Retaining every term is `O(n)`
regardless of value type; `MoneyDecimal` adds a constant factor (~2.5× per value box)
on top. For very large simulations weigh exactness against that overhead — or use
the spill-to-disk path (below) to keep memory constant.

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
import qualified ExchangeAlgebra.Simulate          as ES
import           ExchangeAlgebra.Simulate          -- unqualified, for StateSpace, Updatable, etc.
import           ExchangeAlgebra.Simulation.Output -- writeTermIO / writeIOMatrix
```

Even in Journal-centric code you will frequently reach into the Algebra layer (for the `Alg`
type or `EA.proj`, for example). **Using Journal as the unqualified umbrella and pulling the
Algebra layer in as `EA` qualified is the idiomatic style for this library.**

### Modules to import directly (not re-exported by the umbrellas)

`ExchangeAlgebra.Accounting.Entries`, `ExchangeAlgebra.Simulate.Lite`,
`ExchangeAlgebra.Simulation.Network`, and `ExchangeAlgebra.Simulate.Policy` are **by design
imported directly** rather than re-exported from the `ExchangeAlgebra` umbrella. They
introduce names that would otherwise collide with the Algebra layer (or with one another),
so the package keeps them off the umbrella and expects an explicit (usually qualified)
import:

```haskell
import           ExchangeAlgebra
import qualified ExchangeAlgebra.Accounting.Entries     as BK
import qualified ExchangeAlgebra.Simulate.Lite   as Lite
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
stack exec -- contract-economy-spill  # restore both journals and compare them with KeepAll
```

The repository also keeps short executable samples under `test/api-samples/`; CI compiles and
runs each of them and checks their hand-computed results. Two of them show the core accounting
features in a few dozen lines:

- `test/api-samples/Consolidation.hs`: a consolidation worksheet for a parent and its wholly
  owned subsidiary, with the investment-capital and intercompany-sale eliminations.
- `test/api-samples/InvoiceJournal.hs`: a buyer's journal entry from a Japanese qualified invoice
  with 10% and 8% tax-rate summaries.

## Simulation

The core accounting layers above do not depend on the simulation modules. This section
describes the simulation entry points, their planned move in 0.8, and how to run large simulations.

### Simulation: `Simulation.*` and `Simulate.*`

Simulation code lives under two module prefixes with different futures.

- `ExchangeAlgebra.Simulation.*` holds components that a model uses besides
  the runner. On the development branch, `exchangealgebra-simulation` provides
  trade networks and optimization. Matrix analysis and CSV output of results
  remain in `exchangealgebra`.
- `ExchangeAlgebra.Simulate.*` holds the simulation runners and their support:
  the classic state-space engine, the Lite front-end, ledger policies, spill
  files, random helpers, and Chart plotting.

Components (`Simulation.*`):

- `ExchangeAlgebra.Simulation.Network` (in `exchangealgebra-simulation` on
  the development branch, in `exchangealgebra` for 0.7) separates sparse trade-network topology from input coefficients;
  `.Flows`, `.Csv`, and `.Journal` generate industrial flows, read network CSV
  files, and sum flows into a `Journal`.
- `ExchangeAlgebra.Simulation.Analysis` — computes a Leontief inverse and ripple effects.
- `ExchangeAlgebra.Simulation.Output` — writes simulation results as CSV
  without Chart. Pass a formatter (`t -> Text`) for the `Time` column and a
  list of terms (`[t]`) to `writeFuncResults` or `writeFuncResultsWithContext`.
  Both functions write one row per entry in list order. An empty list
  produces only the header.
- `ExchangeAlgebra.Simulation.Optimize` and its `.Annealing` and `.GA` modules
  provide [optimization solvers](#optimization) in `exchangealgebra-simulation`.

Runners (`Simulate.*`):

- `ExchangeAlgebra.Simulate` — provides the classic state-space engine, spill support, and scenario execution, and re-exports the ripple utilities.
- `ExchangeAlgebra.Simulate.Engine` — re-exports the
  classic state-space protocol and runners without spill configuration or
  analysis helpers.
- `ExchangeAlgebra.Simulate.Lite` — provides the product-HKD, BSP front-end with declarative field rules and stages.
- `ExchangeAlgebra.Simulate.Policy` — declares retention, spill, and compaction policy for long simulations.
- `ExchangeAlgebra.Simulate.Spill` — provides spill chunk writers, checked readers, and ledger restoration shared by simulation and reporting layers.
- `ExchangeAlgebra.Simulate.Random` — re-exports
  simulation random-number helpers.
- `ExchangeAlgebra.Simulate.Visualize` — renders simulation grids and time series with Chart/Cairo.

### Planned changes to simulation modules

Version 0.8 is planned to move simulation into a separate
package, `exchangealgebra-simulation`, whose runner is a new model evaluator.
The move was planned for 0.7 until November 2026; 0.7 keeps the simulation
modules of 0.6. The plan affects these modules as follows:

- `Simulation.*` and `Simulate.Spill` move to the new package.
  `writeFuncResults` and `writeFuncResultsWithContext` no longer require
  a `StateTime` instance.
- The classic engine (`Simulate`, `Simulate.Engine`, `Simulate.Random`),
  `Simulate.Lite`, and `Simulate.Policy` are removed and not moved. Their
  successor is the model evaluator.
- `Simulate.Visualize` either moves to the new package behind Chart or is
  removed; the choice is made in 0.8.

The simulation modules do not emit deprecation warnings in 0.6 or 0.7, because
the successor package has not been released. Changes to this plan will be recorded in the changelog.

### Which simulation runner to use in 0.6

`ExchangeAlgebra.Simulate.Lite` provides `Generic`-derived world records,
term-boundary field rules, stages, and `runLite` / `runLiteWithPolicy`.
`ExchangeAlgebra.Simulate.Engine` is the lower-level classic state-space API
(`StateTime`, `Updatable`, `UpdatePattern`, and the `runSimulation` family),
retained for existing models and reproducibility. Both runners are planned for
removal in 0.8 (see above). For a new model built on 0.6, Lite needs less code;
keep model logic separate from runner code so that it can be moved to the
successor evaluator.

### Large-scale simulations (constant memory)

For new Lite simulations, set `spillTo` in a `LedgerPolicy` and run with `runLiteWithPolicy`.

`runSimulation` keeps the entire world state in memory for the whole run, so peak memory
grows with the number of terms. For long horizons or large agent populations, use the
**spill-to-disk** variants instead — they periodically write ledger chunks to disk and evict
old terms, so peak memory becomes **independent of the number of terms**:

```haskell
import qualified ExchangeAlgebra.Simulate as ES

opts :: ES.SpillOptions Term World Transaction
opts = (ES.mkBinarySpillOptions everyNTerms spillPath extractPayload)
         -- keep only the most recent N terms resident; older terms live on disk
         { ES.spillDeletePolicy = ES.KeepRecentTerms 2 }

main = do
    _world <- ES.runSimulationWithSpill opts gen env
    -- restore with ES.readBinarySpillFile, or import
    -- restoreJournalFromBinarySpill from ExchangeAlgebra.Simulate.Spill
    pure ()
```

- `ES.runSimulationWithSpill` / `ES.runScenariosWithSpill` are drop-in replacements for
  `runSimulation` / `runScenarios` that add periodic spilling.
- `ES.SpillDeletePolicy` bounds resident memory: `KeepRecentTerms n` keeps a sliding window,
  `DeleteSpilledChunk` evicts each chunk right after it is written, `NoDelete` keeps everything.
- Restore spilled data with `ES.readBinarySpillFile` (binary format) or the
  `restoreJournalFromBinarySpill` helper from `ExchangeAlgebra.Simulate.Spill`.

For policy-driven long runs, `ExchangeAlgebra.Simulate.Policy` keeps `FullAudit` as the
default to preserve the full audit trail, but a declared `LedgerPolicy` can opt into
`CompressClosedTerms` so only closed terms are compressed; `norm` / balance stay unchanged,
the in-progress term keeps its full history, and because the choice is explicit it is not
the forbidden implicit `bar` / `compress` shortcut. Pair it with `RetainRecent 2` and
`spillTo = Just ...` to keep recent terms resident while older terms are restorable from
disk; local measurements of that pattern reduced residency by about 15x. See the
`Tuning long simulations` Haddock section in `ExchangeAlgebra.Simulate.Policy` for the
`LedgerPolicy` record-syntax example.

For the new evaluator, run `contract-economy-spill`
([`spillContractEconomy.hs`](examples/simulation/spillContractEconomy.hs)).
It keeps two recent terms, restores both journals from disk, and compares them
with a `KeepAll` run. The comparison loads the full history into memory.

### A note on visualization

`ExchangeAlgebra.Simulate.Visualize` provides Chart-based PNG rendering, but **we recommend
writing CSV output and visualizing it from a separate Python script** for production-quality
plotting.

#### Why

- Chart / Chart-cairo transitively pull in cairo / pango / freetype system libraries, which
  makes the build environment heavier to set up.
- For academic work, matplotlib / seaborn / pandas are more flexible than Chart.
- Using CSV as an intermediate format cleanly separates "compute" from "plot".
- The same CSVs can be reused with R / Julia / Excel if you need them.

#### Recommended workflow

```haskell
-- Haskell side: write the simulation outputs to CSV
import qualified Data.Text as T
import ExchangeAlgebra.Simulation.Output (writeFuncResults, writeIOMatrix)

main = do
    -- ... run the simulation ...
    writeIOMatrix "result/io.csv" matrix
    writeFuncResults header (T.pack . show) [initTerm .. lastTerm]
        world "result/profit.csv"
```

```bash
# Plotting side: run a standalone script with uv + PEP 723 inline deps
uv run --script visualize.py
```

```python
# visualize.py
# /// script
# requires-python = ">=3.10"
# dependencies = ["pandas>=2.0", "matplotlib>=3.7"]
# ///
import pandas as pd, matplotlib.pyplot as plt
df = pd.read_csv("result/profit.csv")
df.plot(); plt.savefig("result/profit.png")
```

Concrete runnable examples of this pattern live under the `examples/` sub-package
(see [the examples directory on GitHub](https://github.com/yakagika/ExchangeAlgebra/tree/master/examples)).

#### If you still want to plot from Haskell

If keeping everything in Haskell is important to your workflow, `plotLineVector`,
`plotMultiLines`, and `plotWldsDiffLine` in `ExchangeAlgebra.Simulate.Visualize` write PNGs
directly and work without any Python setup.

## Migrating between major versions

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

The simulation modules of 0.6 are unchanged in 0.7; see
[Planned changes to simulation modules](#planned-changes-to-simulation-modules).

### Migrating to 0.6.0.0

`0.6.0.0` is a major (breaking) release. Update imports, transfer composition,
value instances, and plotting configuration as described here. See the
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
  algebra compatibility modules. See [Removed in the changelog](ChangeLog.md#removed)
  for replacement imports. The five deprecated simulation compatibility
  modules remain until simulation moves to a separate package in 0.8.0.0.
- **Exact variants are merged.** The `*Exact` functions and
  `ExchangeAlgebra.Algebra.Exact` and `ExchangeAlgebra.Journal.Exact` modules
  are removed. Ordinary functions provide the same readouts; for example,
  replace `normExact` with `norm`, which returns the value directly.
- **Text instead of String.** Public API fields carrying human-readable text
  now use `Text`. Enable `OverloadedStrings` or pass text with `Data.Text.pack`;
  see the changelog for the affected fields and the exceptions.
- **Plotting is opt-in.** The `visualize` flag is off by default. Enable it to
  use `ExchangeAlgebra.Simulate.Visualize` as described in **Installation**.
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
- **Spill files are validated**: `readBinarySpillFile` and
  `restoreJournalFromBinarySpill` now raise on a truncated, stale or gapped
  file instead of merging a partial ledger; use the `...Checked` variants for an
  `Either`. `Simulate.Lite` truncates its spill file when a run opens it.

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

  The ripple-effect simulations reported in this preprint are driven by
  `ExchangeAlgebra.Simulate` and the ripple examples preserved in tag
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
