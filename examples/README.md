# exchangealgebra-examples

A collection of runnable examples that demonstrate the `exchangealgebra` library.
This sub-package is **not** published to Hackage; it ships only via this repository.

## What belongs here

This directory keeps only general examples, which show how to use the library
without depending on any particular study:

- teaching examples of introductory bookkeeping (`ebex1`–`ebex9`),
- a fixed-price input-output economy (`fixed-price-io`),
- trade under contracts (`contract-economy`) and recovery of the full history
  from disk (`contract-economy-spill`),
- micro-benchmarks of the core operations (`benchmark/`).

Models built for a particular research study do not live here. Each study
publishes its models as a separate repository, which pins the `exchangealgebra`
version the study used and carries its own reproduction instructions. The
research examples that used to live here are listed under
[Example catalog](#example-catalog), together with the tags that preserve their
last version in this repository.

## Requirements

- Same GHC / Stackage resolver as the main library (`lts-24.65`, GHC 9.10.3).
- **[uv](https://docs.astral.sh/uv/) is required for the examples that produce Python plots.**
  - macOS: `brew install uv`
  - Linux / Windows: <https://docs.astral.sh/uv/getting-started/installation/>
  - Target version: 0.5 or later (for PEP 723 inline script metadata support).

## Obtaining the code

Pick whichever clone strategy fits your workflow.

### Full clone (simplest, recommended)

```bash
git clone https://github.com/yakagika/ExchangeAlgebra.git
cd ExchangeAlgebra
```

The repository is lightweight now that generated outputs are `.gitignore`d. With
a full clone the root `stack.yaml` is used, which treats `..` and `examples/` as
local packages — convenient for developers who also want to edit the library source.

### Sparse checkout (fetch only the `examples/` subtree)

Requires Git 2.25+. History-preserving.

```bash
git clone --no-checkout --filter=blob:none https://github.com/yakagika/ExchangeAlgebra.git
cd ExchangeAlgebra
git sparse-checkout set --cone examples
git checkout master
```

### Snapshot only (no Git history) via `degit`

Fastest if you do not need history; produces a clean directory.

```bash
npx degit yakagika/ExchangeAlgebra/examples my-examples
cd my-examples
```

### Standalone builds

A companion `examples/stack.yaml` is checked in. The simulation examples use
`exchangealgebra-simulation`, which is not yet on Hackage. Until
`exchangealgebra-simulation` and `exchangealgebra` 0.8 are released, the file
pins a commit of this GitHub repository, takes both library packages from that
commit, and enables the `split-network` flag. After a sparse checkout or
`degit`, the following commands build every example:

```bash
cd examples       # or my-examples in the degit case
stack build
stack exec -- ebex1
```

Inside the full repository, building from the root (`/stack.yaml`) treats
`exchangealgebra` at the root, `examples/`, and `exchangealgebra-simulation/` as
local packages and ignores `examples/stack.yaml`. Use the standalone build only
to check what a user outside the repository builds.

## Building & Running

From the repository root (full-clone case):

```bash
stack build
stack exec -- <executable-name>
```

Regenerate the catalog and layout with `python3 examples/scripts/gen_catalogue.py --write`.
Use `python3 examples/scripts/gen_catalogue.py --check` in verification and CI.
The generator reads `family.yaml` plus `examples/exchangealgebra-examples.cabal`.

See the list below for the available executables. The first `stack build` compiles all
of them at once.

### Output directories must exist before running

From the repository root, create the directories for the bookkeeping CSVs
and for the two production plans of `fixed-price-io` (`default-prod` and
`plus-prod`). An example whose CSV directory is missing stops with an error.
A missing figure directory prevents Python from saving the plots.

```bash
mkdir -p examples/basic/result/csv
mkdir -p examples/basic/result/csv/fixedPriceIO/default-prod examples/basic/result/csv/fixedPriceIO/plus-prod
mkdir -p examples/basic/result/fig/fixedPriceIO/default-prod examples/basic/result/fig/fixedPriceIO/plus-prod
mkdir -p examples/simulation/result
```

`contract-economy-spill` also creates its output directory if needed.
Each run replaces `examples/simulation/result/open.bin`. The program writes
the entries of the accounting and contract journals to this file after each
term, then reads the full history into memory. It prints the carryover terms,
cumulative imports by producer, and `Restored journals == KeepAll: True` when
both restored journals match the `KeepAll` run.
Use the same build to write and read the binary file.

The generated artifacts (`examples/**/result/**`) are git-ignored and regenerated on every
run.

## Versions that build each example

Run the commands from the root of a full clone. The standalone
`examples/stack.yaml` uses Stackage `lts-24.65`. At a release tag it pins the
Hackage release of that tag; on the development branch it pins a commit of this
repository. The table distinguishes the current simulations from earlier versions.

| Example | Kind | Builds with | How to reproduce | Notes |
|---|---|---|---|---|
| `basic/elementaryBookkeepingEx*` | teaching | Hackage `exchangealgebra-0.7.0.1`; tag `v0.7.0.1` | `git checkout v0.7.0.1 && cd examples && stack build` | Uses the 0.7 API. Use tag `v0.6.1.1` for the 0.6 API. |
| `fixed-price-io`, `contract-economy`, `contract-economy-spill` | simulation | Local `exchangealgebra-simulation`, or the commit pinned in `examples/stack.yaml` | `stack build exchangealgebra-examples` from the repository root, or `cd examples && stack build` | `fixed-price-io` uses `Double` and a new random sequence. Its results differ from those in 0.7. |
| Earlier `basic/fixedPriceIO`, `fixedPriceIOSpill` (named `simulateEx1`, `simulateEx2Fast` before 0.6.0.0) | simulation | Hackage `exchangealgebra-0.7.0.1`; tag `v0.7.0.1`. SICE reproduction: commit `543e268` (`0.5.0.0` release). | `git checkout v0.7.0.1 && cd examples && stack build`<br>`git checkout 543e268 && cd examples && stack build` | General simulation examples using the 0.7 API (executables `sim1` → `fixed-price-io`, `sim2fast` → `fixed-price-io-spill`). `simulateEx2` (`sim2`), the `MoneyDecimal` version of `simulateEx2Fast`, is removed in 0.6.0.0; use tag `v0.5.3.0` or commit `543e268` to build it. |
| `benchmark/` | benchmark | Hackage `exchangealgebra-0.7.0.1`; tag `v0.7.0.1` | `git checkout v0.7.0.1 && cd examples && stack build` | Remains in this repository. |

## Research using exchangealgebra

Each study publishes its models and reproduction materials in its own
repository (see [What belongs here](#what-belongs-here)). The repository's HEAD
keeps only the general examples.

| Research | EA version | Publication location |
|---|---|---|
| SICE simulation paper | `0.5.0.0` release commit `543e268` | To be announced |
| TOMACS scaling study | Experiment commit `8a3a36e` (tag `experiment/round5-overnight-8a3a36e`); public reference commit `543e268` | To be announced |
| LLM accounting evaluation | To be announced with the study | To be announced |

## Example catalog

The research examples (industrial, invoice, cge-lite, ripple, and market) have moved
to their respective research repositories. The pre-move version is preserved in tag
[archive/research-examples-pre-p4](https://github.com/yakagika/ExchangeAlgebra/tree/archive/research-examples-pre-p4/examples).
The standard CGE example will move to the general-equilibrium repository. Its
pre-move version is preserved in tag
[landed/p4-w4](https://github.com/yakagika/ExchangeAlgebra/tree/landed/p4-w4/examples/optimization/CGE).

<!-- CATALOGUE-BEGIN -->

This catalog is generated from `family.yaml` files and the Cabal component
stanzas. Run benchmark and harness components with their dedicated commands
rather than `stack run`.

### `basic/` — Introductory bookkeeping exercises and a fixed-price input-output economy.

| executable | main | kind | notes |
|---|---|---|---|
| `ebex1` | `basic/elementaryBookkeepingEx1.hs` | executable | Introductory-bookkeeping lecture, chapter 3. Plain journal + BS / PL output using only `AccountTitles` |
| `ebex2` | `basic/elementaryBookkeepingEx2.hs` | executable | `ebex1` extended with a time axis |
| `ebex3` | `basic/elementaryBookkeepingEx3.hs` | executable | Introduces a custom `Element` (currency unit `Unit`) for multi-currency bookkeeping |
| `ebex4` | `basic/elementaryBookkeepingEx4.hs` | executable | `Journal` carrying `Note = Day`, i.e. date-annotated entries |
| `ebex5` | `basic/elementaryBookkeepingEx5.hs` | executable | Uses `sigma` to aggregate 100 companies |
| `ebex6` | `basic/elementaryBookkeepingEx6.hs` | executable | Lecture ch.9-15: cash over/short, petty cash, bank overdraft, 3-account-method trade (with returns), advances, credit-card receivables, notes, electronically-recorded claims/obligations, sundry receivables/payables. Trial-balance CSV |
| `ebex7` | `basic/elementaryBookkeepingEx7.hs` | executable | Lecture ch.16-18: bad debts / allowance for doubtful accounts (replenishment & reset methods), fixed-asset acquisition & disposal (gain/loss, indirect method), depreciation (indirect/direct, monthly proration). Uses the closing-entry builders in `ExchangeAlgebra.Accounting.Entries` |
| `ebex8` | `basic/elementaryBookkeepingEx8.hs` | executable | Lecture ch.19-23: share issuance, dividends + legal reserve, correction entries via `reversingEntry` (the seq audit trail is shown with `writeAccountOf`), the four deferral/accrual accounts + next-period reversal, consumption-tax & corporate-income-tax settlement |
| `ebex9` | `basic/elementaryBookkeepingEx9.hs` | executable | Lecture ch.24-25: full accounting cycle: period transactions → closing adjustments (COGS / depreciation / allowance / deferral) → 8-column worksheet (`writeWorksheet`) → income-summary closing → post-closing trial balance (`writePostClosingTrialBalance`) → B/S & P/L |
| `fixed-price-io` | `basic/fixedPriceIO.hs` | executable | Runs six firms for 100 terms under two production plans, with output of 10 (`default-prod`) or 12 (`plus-prod`) units per firm. Both plans use the same random input coefficients. Writes stocks and gross profits to CSV and calls Python to plot them. Requires the `split-network` flag. |

**Papers:** SICE Japanese paper

**Ownership:** `dual-use`. **Methods:** deterministic, stochastic, fixed-price input-output

**Notes:** The bookkeeping sequence starts with chapter 3 journal and BS/PL output, then adds a time axis, custom currency units, dated notes, and sigma aggregation across 100 companies. Chapters 9-15 cover cash over/short, petty cash, overdrafts, trade returns, advances, cards, notes, and sundry balances; chapters 16-18 cover doubtful debts, fixed assets, and depreciation; chapters 19-23 cover shares, dividends, reserves, correction audit trails, accruals, deferrals, and tax; chapters 24-25 cover the full accounting cycle, worksheet, closing, and final statements.

### `benchmark/` — Criterion micro-benchmarks for core algebra and journal operations. They expose scaling behavior for construction, netting, projection, and journal workloads.

| executable | main | kind | notes |
|---|---|---|---|
| `bench-core` | `benchmark/Bench.hs` | bench | Core micro-benchmarks for exchangealgebra construction, bar, projection, and `BasePart` key hashing. |
| `repr-baseline` | `benchmark/reprBaseline.hs` | executable | Measure time, allocation, and build residency for the current `Alg` representation on a synthetic purchase network. |
| `sparse-trade-model` | `benchmark/sparseTradeModel.hs` | executable | Measure per-term time, allocation, and journal residency for a sparse production and trade model. |

**Papers:** None.

**Ownership:** `in-tree-regression`. **Methods:** deterministic

**Notes:** Run bench-core with stack bench; an optional Criterion HTML report can be written under the gitignored result directory.

### `simulation/` — Contract economies with the fixed-price input-output template from `exchangealgebra-simulation`. Both examples require the `split-network` flag.

| executable | main | kind | notes |
|---|---|---|---|
| `contract-economy` | `simulation/runContractEconomy.hs` | executable | Runs the closed economy first and then the open economy for terms 0 through 3, passing 1729 as the seed for each run. Prints stock levels, the number of distinct notes in each journal, and cumulative import quantities in producer order to standard output. Pass `closed` or `open` to run just one economy. |
| `contract-economy-spill` | `simulation/spillContractEconomy.hs` | executable | Runs the open economy for terms 0 through 11 with a two-term window. Writes the accounting and contract journals to `examples/simulation/result/open.bin`, restores the full history, and prints cumulative imports by producer. Exits with an error if no carryover occurred or either restored journal differs from the `KeepAll` run. |

**Papers:** None.

**Ownership:** `in-tree-educational`. **Methods:** deterministic

<!-- CATALOGUE-END -->

## Python visualization

`fixed-price-io` writes the CSV files for both production plans before it runs
`examples/basic/visualize_fixedPriceIO.py` with `uv`. The script uses pandas,
NumPy, and Matplotlib. Its inline metadata
specifies the dependencies, which `uv` installs in an isolated environment.

For each production plan, look for `stock_python.png` and `profit_python.png` under
`examples/basic/result/fig/fixedPriceIO/<plan>/`, where `<plan>` is
`default-prod` or `plus-prod`. If `uv` is missing or the script fails, the
executable reports the failure and exits successfully with the CSV files intact.

To regenerate the plots from the CSV files, run this command from the repository root.

```bash
uv run --script examples/basic/visualize_fixedPriceIO.py
```

The bookkeeping and contract examples run without Python.

## Troubleshooting

|Symptom|Cause / Fix|
|---|---|
|`python: rawSystem: posix_spawnp: does not exist`|Old revision that still calls `"python"` directly. Update to the current master branch|
|`uv: command not found`|uv is not installed. Run `brew install uv` or install the binary|
|`openFile: does not exist`|One of the `examples/**/result/…` output directories is missing. See "Output directories must exist before running" above|
|The simulation runs but produces no plots|Install `uv` and follow [Python visualization](#python-visualization) to plot the CSV files|

## Layout

<!-- LAYOUT-BEGIN -->

```text
examples/
├── basic/ [family]
├── benchmark/ [bench]
├── simulation/ [family]
└── **/result/ [runtime output, gitignored]
```

<!-- LAYOUT-END -->
