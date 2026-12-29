# Benchmarks

Criterion micro-benchmarks for the `exchangealgebra` core operations. This is the
benchmark baseline for the performance roadmap: it measures construction via
`fromList`, `sigma`, and `unionsMerge`, as well as `bar`, projection, and Journal
construction and projection at several input sizes. The gate groups fix the
workloads used to compare the 0.5.x readouts with the EA 0.6 accumulator
implementation.

`criterion` is declared only on the benchmark component, so the library and
the example executables do not gain the dependency.

## Run

Run these commands from the repository root:

```bash
# all benchmarks
stack bench exchangealgebra-examples:bench-core

# quick smoke run (short time budget per benchmark)
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--time-limit 1'

# write an HTML report (result/ is gitignored)
mkdir -p examples/benchmark/result
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--output benchmark/result/report.html'
```

Filter to a subset with a Criterion pattern, for example, the existing Journal
group:

```bash
stack bench exchangealgebra-examples:bench-core --benchmark-arguments 'Journal'
```

## Notes

- The older scalar-producing pipelines end in `norm` or `projWithBaseNetNorm`,
  where `whnf` forces the scalar computation. The readout gate uses `nf` and
  explicitly traverses algebra and journal posting values. Inputs for those
  groups are built inside `env`, outside the timed region.
- `Alg/bar/short/2` and `Alg/bar/short/8` time `bar` and full result evaluation on prebuilt rows of 2 and 8 terms in canceling `Not` and `Hat` pairs.
- For representative numbers, build the library with optimization enabled;
  `stack bench` uses the project's build settings.
- Results in `examples/benchmark/result/` are gitignored.

## Element matching and projection

`Element/N=<N>/<operation>` uses 64, 1,024, or 16,384 distinct hat bases.
Each combines an account title, a good, an owner, and a unit. The first good
is a stored wildcard. Each iteration visits all bases once per operation.
The mix also changes with N: the largest input has eight titles instead of
four, so `match` selects a smaller share of it. Compare versions at the same
N rather than the time per base across N.

- `match` counts matches for `Sales` in `Yen` on either side. `fill` fills a
  transfer target that specifies only `Cash` and hashes the resulting base.
- `keys` counts wildcard components after decomposition. `wild` counts bases
  with a wildcard. `hash` sums the hashes of the bases without their sides.
- `eq` and `ord` count equal and ascending neighbors, respectively. `side`
  reads the reversed side and the side of a base rebuilt with `Not`.
- `all` runs all eight operations once.

`Element/query/<name>` uses 1,024 hat bases. `owner` specifies owner 3, `any`
uses only wildcards, and `concrete` specifies `Not`, `Sales`, good 3, owner 3,
and `Yen`. `fresh` builds a `Sales` and `Yen` query with each entry's owner,
then tests that entry. `part` and `part-any` match without sides using the
`match` and `any` queries. The `special-*` cases compile the corresponding
loops for the concrete type.
`special-fill` and `special-keys` use bases with the `Hat` or `Not` side
removed before the loop, so their inputs also differ from those of
`fill` and `keys`.

`Element/ledger/<name>` calls `projNetNorm` once on an indexed ledger with
1,024 bases and one unit of value per base. Each query accepts either side.
`owner` selects owner 3. `title-unit` selects `Sales` in `Yen`.
`title-owner-unit` selects `Sales` in `Yen` for owner 3. The first query
builds the index of each component that it reads, and later iterations reuse
that index.

`Alg/projNetNorm/short/<N>/<name>` calls `projNetNorm` once on the same
2 or 8 terms as `Alg/bar/short`. `concrete` selects `Not` for `Deposits` and
owner `"1"`. `title` selects both sides for `Deposits` across all owners.
`overlapping` passes both queries together. Only owner `"1"` holds `Deposits`,
so the longer ledger adds six terms that no query selects.

## Readout gate

`exact/gate/I/<function>/K=<K>/n=<n>` uses integer valued `Double` postings.
`exact/gate/D2/<function>/K=<K>/n=<n>` uses `Double` postings with two decimal places.
Both use `K=200` and `K=1000`, with `n=10` and `n=100` postings per base.
Each posting uses a fixed formula and order. The base includes an account title
and a synthetic owner name. `env` constructs and forces the input before timing.
Each result is evaluated with `nf`; algebra and journal outputs also traverse
their posting values because the library's `NFData` instances are shallow.
Projection readouts use one wildcard pattern covering all populated bases;
the note-aware projection selects all 32 fixture notes. `balanceBy` selects
all populated bases on each side with separate wildcard patterns.

Both series cover algebra `bar`, `norm`, `balance`, `diffRL`, `balanceMapBy`, and
`netPairMapBy`. The I series additionally covers algebra `compress`,
`postFromNetBy`, `projNetNorm`, `balanceBy`, `closingEntries`,
`Accounting.TrialBalance.Balance.accountBalances`, and
`Accounting.Statements.Metric.periodResultOfAlg`.
It covers journal `bar`, `compress`, `projWithBaseNetNorm`, and
`projWithNoteBaseNetNorm`. Use `impossibleBalances`, `abnormalBalances`,
`temporaryAccountBalances`, and `closingResiduals` from
`ExchangeAlgebra.Accounting.Audit` for account balance audits. These functions
take trial balances over account titles and have no gate group. The
`gate-ref/checked-acceptance/checkedJournal` series observes checked acceptance
with `K` distinct notes and balanced entries; its `K` counts notes, not bases.

Each gate group has a `normal` child that calls the ordinary function with
exact accumulation. There is no separate `exact` child: the `*Exact` functions
are removed. The `exact/norm`, `exact/bar`, `exact/balanceMapBy`, and
`exact/netPairMapBy` groups also call ordinary functions, with their own inputs.

`exact/stress/<series>/<function>` separates numerical stress observations from
performance acceptance. The series are `exponent-gap`, `cancellation`,
`subnormal`, and `many-bases-K=10000`. `norm` and `bar` are included there; all
their inputs are finite. The separate
`checked-acceptance` series has only the ordinary checked loader.

### Journal settlement by input shape

Each `Journal.bar/shape/<name>` benchmark builds and evaluates the input before
measurement. Except for `query`, one iteration applies `bar`, calls `toAlg`,
and evaluates every term of the result. The inputs use `Double` unless the
name specifies another value type.

| Name | Input |
|---|---|
| `large` | 32 maps, 10,000 bases with 10 terms each |
| `short` | 1,000 short rows of four terms across 200 bases |
| `tiny-maps-K200` | The same terms as `short` in 1,000 four-base maps |
| `tiny-maps-K4000` | 1,000 four-base maps with no overlap |
| `columns` | 32 notes built with `sigma`, 1,000 bases with 10 terms each |
| `mixed` | The same terms as `columns`, with 16 notes stored as maps |
| `one-note`, `two-notes` | 1,000 bases with 10 terms each in one map or two maps |
| `big-and-tiny` | One map of 10,000 bases and 1,000 single-base maps of two terms each |
| `money-double`, `money-decimal` | The 32-note integer gate with 200 bases and 10 terms each, using `MoneyDouble` or `MoneyDecimal` |
| `query` | 20 owner queries with a wildcard account on the settled 32-note integer gate with 1,000 bases and 10 terms each. Settlement precedes measurement. |

## Record readout measurements

Use the root `stack.yaml`, which builds the local library and examples together.
Record the GHC version, resolver, `stack.yaml.lock`, library version, CPU, and
RTS settings with each CSV. Keep GHC, resolver, lock, `-O2`, and RTS settings
fixed when comparing measurements. The benchmark component enables `-O2`
and `-rtsopts` in `examples/package.yaml`.

```bash
mkdir -p examples/benchmark/result
stack build --test --bench --no-run-benchmarks
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--list' | grep '^exact/gate/'
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--match prefix exact/gate/ --csv benchmark/result/readouts.csv'
```

Stack executes the benchmark from `examples/`, so paths inside
`--benchmark-arguments` are relative to that directory. The CSV contains the
`normal` measurements. Criterion appends to an existing CSV, so use a fresh
filename for every run. The `result/` directory is ignored; retain the CSV
with the measurement record outside the source tree if needed.

Measure maximum residency in a separate process for each group. Change the
group path and output name for every run; capture the `+RTS -s` block alongside
the matching CSV row. This keeps the reported maximum residency attributable to
one group, although Criterion itself also allocates memory in that process.

```bash
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--match glob exact/gate/I/bar/K=200/n=10/* +RTS -s -RTS' \
  2> examples/benchmark/result/gate-I-bar-K200-n10.rts.txt
```

For a short shape check, select a single small group and lower the time limit:

```bash
stack bench exchangealgebra-examples:bench-core \
  --benchmark-arguments '--match glob exact/gate/I/norm/K=200/n=10/* --time-limit 1'
```

## Measure the current `Alg` representation

Use `repr-baseline` as the reference for comparing ledger representations on the
same synthetic purchase network. Each buyer has 10 suppliers, and each purchase
relationship contributes six terms. The executable accepts `100000` or
`1000000` purchase relationships.

Run these commands from the repository root to build against the local library
and measure the 100,000-relationship workload.

```bash
stack build exchangealgebra-examples:exe:repr-baseline
stack exec repr-baseline -- 100000 +RTS -N1 -T
```

`-N1` fixes the number of runtime capabilities at one, and `-T` enables RTS
statistics. The executable starts three fresh child processes with these flags
so heap from earlier samples cannot affect build residency. Each child forces
the ledger without forcing the lazy query index during construction and checks
the operation results against formulas for the network.

The output starts with `validated current 100000` and reports median elapsed
nanoseconds and median allocated bytes for construction, `norm`, Cash queries
for 1,000 owners, `bar`, and relabeling Sales to Purchases. `query-index` times
the first `Hat` Cash query, which triggers the lazy index; `query` includes that
first query and all remaining `Hat` and `Not` Cash queries.

`build_live_bytes` reports the median live heap size after the post-build major
GC. `build_max_live_bytes` reports the median of the RTS peak live-byte counts
through that collection. `build_ns_per_posting` and `live_bytes_per_posting`
divide the median build time and median post-build live bytes by the number of
terms, respectively.

Tested with exchangealgebra-0.6.1.1 on 2026-11-24.

## Measure a sparse production and trade model

Use `sparse-trade-model` to compare the current `Journal` representation with
other ledger representations on the same four-term model. Each company buys
from ten suppliers. The network and input coefficients stay fixed across
terms, with seeds 0 and 1, respectively. For zero-based company `j` in term
`t`, output is `1 + (7 * j + t) mod 5` units.

From the repository root, build the executable and run the 10,000-company case.
Pass `100000` for the larger case.

```bash
stack build exchangealgebra-examples:exe:sparse-trade-model --no-run-benchmarks
stack exec sparse-trade-model -- 10000 +RTS -N1 -T
```

Each term builds a journal from its opening, production, and trade entries.
The first opening includes 100 units of inventory, 1,000 yen in cash, and
1,000 yen in capital stock per company. Each buyer purchases the quantity it
uses from each supplier at one yen per unit. The executable measures the
journal norm, the transfer of sales and purchases to gross profit, inventory
and gross profit queries for every company, and closing with
`closingEntries` and `bar`. The result of `bar` supplies the next opening.

`-N1` sets one runtime capability, and `-T` enables live-heap statistics.
Each timed operation evaluates its result before the end timestamp and
reports elapsed nanoseconds and allocated bytes from the current thread.
Build traverses the entries under each note through `Journal.toMap` and
`foldEntries`, leaving the lazy query indexes for query operations.
`ledger_live_bytes` is the difference between major collections immediately
before and after build, with the fixed inputs and the opening balance held
live across both collections.

The executable prints `validated sparse-trade-model` and the measurements
after the norm and all company balances pass the reference calculations for
all four terms. It reports medians across terms 2–4, including the median of
each term's live-byte difference divided by the number of postings in that
term's journal (`postings` in the output). The first output line also
names the company count, the number of trade relationships, the number of
terms, and the selected options, for example
`validated sparse-trade-model N=10000 E=100000 T=4 options=none`.

### Read balances in one pass and derive trade terms

Two options change how the model builds and reads its journal. Pass either
option or both. The executable checks the norm and every company balance
against the same reference calculations in every combination.

- `--bulk-query` reads every company's gross profit with one `balanceMapBy`
  call over the transferred ledger instead of one `balanceBy` query per
  company. The inventory query remains per company. Use this approach when a
  model reads one kind of balance, such as gross profit, for many keys.
- `--shared-columns` builds the purchase and sales terms from the trade
  amounts and derives the other four kinds of trade terms from existing
  terms. `mapBasePart` rewrites only the base and keeps each term's direction
  and value, and `.^` swaps `Hat` and `Not`:
  - the buyer's cash payment comes from `mapBasePart` and `.^` applied to the
    purchase terms;
  - the supplier's cash receipt comes from `mapBasePart` applied to the sales
    terms;
  - the supplier's goods shipped come from `mapBasePart` and `.^` applied to
    the sales terms;
  - the buyer's goods received come from `.^` applied to the production input
    terms.

  The resulting journal equals the default journal only because the price is
  one yen per unit, so each yen amount equals the corresponding product
  quantity. At any other price the yen terms and the quantity terms carry
  different values, and the supplier's goods shipped cannot be derived from
  the sales terms.

Pass both options after the company count:

```bash
stack exec sparse-trade-model -- 10000 --bulk-query --shared-columns +RTS -N1 -T
```

The first output line then ends with `options=bulk-query,shared-columns`.

### Enlarge the GC allocation area

The RTS option `-A256m` sets the garbage collector's allocation area to
256 MB. Fewer minor collections run, and each capability keeps about
256 MB more memory. In the table below, build, closing, and the query with
`--bulk-query` take less time with this option. Add it to the other RTS
options:

```bash
stack exec sparse-trade-model -- 10000 +RTS -N1 -T -A256m
```

### Measurements with the options

The table reports the 10,000-company case. Each time is the median of three
runs, and each run reports the median across terms 2–4. The total and the
allocated bytes are sums over the five operations, computed before rounding,
so a total can differ from the sum of the displayed times by 0.1 ms. All runs used an Apple M5 Max with GHC 9.10.3
from the repository root, so they include unreleased library changes after
0.7.0.1. The one-minute load average was 1.91–2.48 at the start of each run.

| RTS | Options | build ms | norm ms | transfer ms | query ms | closing ms | total ms | allocated bytes | live bytes per posting |
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|
| default | none | 357.7 | 12.3 | 97.4 | 185.4 | 146.5 | 799.3 | 2.07 G | 57.02 |
| default | `--bulk-query` | 395.0 | 12.2 | 104.7 | 103.4 | 111.1 | 726.4 | 1.63 G | 57.02 |
| default | `--shared-columns` | 141.5 | 14.2 | 100.7 | 177.5 | 141.6 | 575.5 | 1.56 G | 40.39 |
| default | both | 138.3 | 14.0 | 97.4 | 89.8 | 145.7 | 485.2 | 1.11 G | 40.39 |
| `-A256m` | none | 295.7 | 13.3 | 93.4 | 189.8 | 94.3 | 686.6 | 2.07 G | 57.02 |
| `-A256m` | `--bulk-query` | 312.0 | 13.5 | 98.6 | 36.5 | 96.9 | 557.4 | 1.63 G | 57.02 |
| `-A256m` | `--shared-columns` | 112.0 | 14.6 | 94.6 | 190.3 | 120.3 | 531.8 | 1.56 G | 40.39 |
| `-A256m` | both | 109.6 | 14.7 | 94.9 | 34.2 | 93.2 | 346.5 | 1.11 G | 40.39 |

Compared with no options, `--shared-columns` reduces the allocation of
build in each term from 888 MB to 375 MB and live bytes per posting from
57.02 to 40.39. `--bulk-query` reduces the allocation of the query in each
term from 520 MB to 75 MB.

Some operations take longer with an option. With the default RTS, build takes 395.0 ms with `--bulk-query` against
357.7 ms without it, although build allocates the same bytes. With `-A256m`,
closing takes 120.3 ms with `--shared-columns` against 94.3 ms without it.

Tested with exchangealgebra-0.7.0.1 on 2026-12-01.

## Benchmark the simulation evaluator

Run the `Sim` group from the repository root against the local simulation package.

```bash
stack bench exchangealgebra-examples:bench-core --benchmark-arguments 'Sim --time-limit 1'
```

For a smoke run that executes each case once and skips statistical analysis,
use `Sim --iters 1` as the benchmark arguments.

- `Sim/ledger` uses one indexed component containing 8, 64, or 512 bases. It measures
  exact `queryIn` hits and misses, a wildcard `queryIn` that matches every base,
  an exact `flowIn` hit, and `component`.
- `Sim/carry` runs `carryBeforeClosing` on 64 or 512 contracts across four terms and
  retains the last two terms. The fixture checks that 0%, 50%, or approximately 90%
  of the contracts have zero outstanding balances. The 90% cases close 58 of 64
  or 461 of 512 contracts. Integer cases fulfill one unit in one entry. Decimal
  cases fulfill one unit in two entries of 0.1 and 0.9.
- `Sim/carry-term` closes one period for 8, 32, or 128 producers with four customers
  each. It runs `carryBefore` on the accounting ledger and `carryBeforeClosing` on
  the contract ledger, then evaluates both results. Each input ledger holds a carried
  opening balance, the previous period, and the current period. The carry retains
  only the current period. The fixture checks the number of terms in each note and
  the balances before and after the carry.
- `Sim/post` records 30 periods of orders, sales, and deliveries for 8, 32, or 128
  producers with four customers each in the accounting and contract ledgers. It
  evaluates the indexes of both ledgers and leaves the pending journals unmerged.
  The fixture checks the number of terms in each posting, the final account balances,
  and that every contract is closed.
- `Sim/model` runs a synthetic closed `ContractEconomy` with 8, 32, or 128 producers
  for 10 or 30 terms. Its input-output table has four domestic customers per good,
  with a coefficient sum of 10/32 in every row. Each run uses `KeepAll` or
  `CarryoverAfter 1`, starts with seed 1729, and consumes every `firmSeries`
  observation row. Before timing, each case builds and forces its input, runs
  the model once, and checks for one observation row per producer per term.

Criterion builds and forces the `Sim/ledger`, `Sim/carry`, `Sim/carry-term`, and `Sim/post` fixtures before timing their operations.

### Compare final journals across builds

From the repository root, set `EA_SIM_DUMP` to an absolute directory path and
run `bench-core` on each build. Each dump contains four `.bin` files for the
closed and open inputs with `KeepAll` and `CarryoverAfter 1`. Each run uses eight producers,
12 terms, and seed 1729. Each file contains the final accounting and contract
journals for one condition. The commands below create one `dump_root`. Run the
first `bench-core` command from the baseline checkout root and the second from
the candidate checkout root, with the same `dump_root`. Run the comparison from
either root.

```bash
dump_root=$(mktemp -d)
EA_SIM_DUMP="$dump_root/baseline" stack bench exchangealgebra-examples:bench-core
EA_SIM_DUMP="$dump_root/candidate" stack bench exchangealgebra-examples:bench-core
EA_SIM_COMPARE="$dump_root/baseline:$dump_root/candidate" \
  stack bench exchangealgebra-examples:bench-core
```

For each file pair, `EA_SIM_COMPARE` prints `bytes-equal` for identical files or
decodes both files and compares each journal through `Journal.toMap`. It prints
`map-equal` when both maps match and `differ` when decoding fails or a map differs.
It prints `missing` with the affected directory for an absent expected dump and
`unexpected` for an extra `.bin` file. Any `differ`, `missing`, or `unexpected`
result makes the comparison exit with status 1.

## Roadmap follow-ups (not yet done)

- Wire a CI job to detect regressions automatically.
