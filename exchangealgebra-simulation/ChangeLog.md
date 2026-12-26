# Changelog for exchangealgebra-simulation

## Unreleased

### Added

- Apply `Model.withTreeCommit` to a model to commit its simultaneous stages in
  parallel. The evaluator assigns the agents, in key order, round-robin to 61
  groups, sums the entries of the groups in parallel, and adds the sums along a
  fixed binary tree. The results do not depend on the number of cores, but the
  balances can round differently from those of the default commit, which is
  unchanged. In a benchmark with 16,000 and 64,000 firms on five trade networks,
  a term took 35% to 50% less time on 6 cores than with the default commit. The
  mean peak live memory of repeated runs was up to 9% higher, depending on the
  network.

- Use `Ledger.Indexed.postGroups` to append many postings to a ledger in the
  same way, with a number of groups that you choose.

- Apply `Model.withParallelAgents` to a model to evaluate the agents of its
  simultaneous stages in parallel. The library divides the agents into groups,
  so you choose only the number of cores (`+RTS -N`). The sequential evaluation
  remains the default. With the same commit setting, both give bit-for-bit
  identical results, as long as the computations of the model terminate and
  raise no exception. Combine it with `withTreeCommit` to commit in parallel
  too. On 6 cores and with `withTreeCommit`, a prototype with the same groups
  took from 7.5% less to 5.4% more time per term than the faster of
  `ParChunk 16` and `ParChunk 500`, for 16,000 and 64,000 firms on five trade
  networks. Small models can run slower than with the sequential evaluation: in
  the same setting, a term took 14% more time with 200 firms, and 12% less with
  1,000 firms.

### Changed

- `Ledger.Indexed.post` now hashes each base once instead of three times when it
  updates the balances, side totals, and flows. Posting takes about 16% to 20%
  less time in the contract-economy benchmark. Balances, entry order, and the
  public API are unchanged.

- `Ledger.Indexed.carryBefore` and `Ledger.Indexed.carryBeforeClosing` take less
  time when built with an `exchangealgebra` release later than 0.8.1.0. In the
  contract-economy benchmark with 8 to 128 firms, a period-end carry of the
  accounting and contract ledgers took 35% to 38% less time, and a run that
  carries every period took 13% to 16% less. Balances, entry order, and the
  public API are unchanged.

- `Ledger.Indexed.journal` now merges whole postings instead of splitting them
  into terms first, so reading the journal and carrying balances forward take
  less time. In the same benchmark, compared with a build that already has the
  change above, the period-end carry of the two ledgers took 20% to 24% less
  time, and the run that carries every period took 6% to 10% less. Balances,
  `toList` order, and the public API are unchanged. When bases compare equal but
  differ in a field that `(==)` ignores, the journal can keep a different one
  than before, which can change the `Binary` bytes.

- In `ExchangeAlgebra.Simulation.Eval.Internal`, which is outside the package's
  API stability guarantee, the `msPar` field now has the type `Evaluation`
  instead of `Par`. If your code sets the field, replace `msPar = strategy`
  with `msPar = EvaluateBy strategy`. `Model.withParallel` still takes a `Par`.

## 0.1.0.0 - 2026-12-22

### Added

- Import `ExchangeAlgebra.Simulation.Analysis` for `leontiefInverse` and
  `rippleEffect`, and `ExchangeAlgebra.Simulation.Output` for `Header`,
  `writeFuncResults`, `writeFuncResultsWithContext`, `writeTermIO`, and
  `writeIOMatrix`. Both modules moved from `exchangealgebra`.
  `writeFuncResults` and `writeFuncResultsWithContext` take a time formatter
  and a list of terms in row order.

- Import `ExchangeAlgebra.Simulation.Optimize` for the `Solver` interface,
  `ExchangeAlgebra.Simulation.Optimize.Annealing` for simulated annealing,
  and `ExchangeAlgebra.Simulation.Optimize.GA` for the genetic algorithm.
  All three modules retain their names and APIs from `exchangealgebra` 0.7.
- Import `ExchangeAlgebra.Simulation.Network` for trade networks and input
  coefficients. Its `.Flows`, `.Csv` and `.Journal` modules provide industrial
  flows, CSV input and journal summation. These modules retain their names
  from `exchangealgebra` 0.7.
- Import `ExchangeAlgebra.Simulation.Model` to define a `ModelSig` instance
  and run it with `runModel`. Use `ExchangeAlgebra.Simulation.Eval` to
  advance the model one term at a time with `runTerm`.
- Import `ExchangeAlgebra.Simulation.Template.FixedPriceIO` to build a
  fixed-price input-output model. Choose how to allocate supply with
  `ExchangeAlgebra.Simulation.Template.Trade.Allocation` and track outstanding
  contracts with `ExchangeAlgebra.Simulation.Template.Trade.Contract`.
- Import `ExchangeAlgebra.Simulation.Spill` to keep a run's whole history
  under a carryover policy. Write each term's entries with `spillChunk` from
  the sink of `streamModelWith` with `RowsAndEntries`, then read the file back
  with `restoreSpill`. `restoreSpill` rejects a file whose terms are missing,
  repeated, out of order, or cut short.
- The four modules under `ExchangeAlgebra.Simulation` whose names end in
  `.Internal` fall outside the package's API stability guarantee.
- See `examples/simulation` for a contract economy with two sets of inputs.
  One includes an outside supplier for imports and the other uses only
  domestic producers.

### Changed

- `openWith` rejects an opening entry whose note carries the `Carryover`
  event, which the evaluator reserves for retained balances. The run fails
  with `RunFailed` at its first term.
- `Ledger.Indexed.journal` preserves addition order within each note, base,
  and side. With `KeepAll`, concatenating the journals of successive
  `RowsAndEntries` chunks from a nonempty run reproduces the final accounting
  and contract journals in that order, including opening entries.
- `Ledger.Indexed.queryIn` and `Ledger.Indexed.flowIn` look up a query without
  wildcards directly instead of scanning the component. On a match they return
  the query base, which equals the stored base under `(==)`. Fields that `(==)`
  ignores therefore come from the query. Wildcard queries still return the
  matching stored bases in ascending order.
- `Ledger.Indexed.component` returns the stored balances without copying the
  component, and `Ledger.Indexed.carryBeforeClosing` rebuilds only the notes
  that receive carried balances. Results stay the same.
