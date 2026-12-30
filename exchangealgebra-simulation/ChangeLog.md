# Changelog for exchangealgebra-simulation

## 0.1.1.1 - 2026-12-30

The code of the library is the same as in 0.1.1.0.

### Changed

- The API documentation no longer cites the numbers of definitions and laws in a
  specification that is not public. The descriptions of 32 types and functions
  now link to the
  [definitions in the manual](https://yakagika.github.io/ExchangeAlgebra/en/simulation/definitions.html).

- The installation instructions in the README now list `exchangealgebra-0.8.1.2`.
  Earlier 0.8 releases of `exchangealgebra` can leave out terms that match a
  query with a wildcard and return an incorrect total without an error. The
  dependency bounds of this package have not changed, so update the version of
  `exchangealgebra` in your project to get the fix. For the queries that are
  affected, see the
  [changelog of `exchangealgebra`](https://hackage.haskell.org/package/exchangealgebra-0.8.1.2/changelog).

## 0.1.1.0 - 2026-12-28

### Added

- Apply `Model.withParallelAgents` to a model to evaluate the agents of its
  simultaneous stages in parallel. The library divides the agents into groups,
  so you choose only the number of cores (`+RTS -N`). Sequential evaluation
  remains the default. Both give bit-for-bit identical results, as long as the
  computations of the model terminate and raise no exception. In a benchmark
  with 16,000 firms, a run on 6 cores took 51% less time than with sequential
  evaluation (`+RTS -A256m` for both). When the agents of a stage have little
  to do, a run can take longer: it did in the contract economy with 8 firms.

### Changed

- Models use less memory and time in the benchmarks below. The ledger now stores
  each base once, refers to it by number, and keeps the amounts of the journal
  and of the indexes in unboxed columns that successive versions of the ledger
  share. The evaluator converts the postings of each agent to such columns as
  soon as it has evaluated the agent. Compared with 0.1.0.0, on one core and
  with a ledger that keeps one past term:

  - When each of 16,000 firms posts 20 entries per term, the peak live memory
    fell from 79.5 MB to 19.6 MB, and a run of 8 terms took 81% less time.
  - In the contract economy with 128 firms, the peak live memory of a run of
    100 terms fell from 117 MB to 15.7 MB, and the run took 63% less time.

  The public API, the amounts, the order of entries, and the `Binary` format
  stay the same, except in the following cases:

  - If the base of an entry raises an exception, the run raises it while it
    evaluates the agent, not when it next reads the ledger. If another failure
    ends the run in between, you now get the exception instead of the failure.
  - For a query without wildcards, `Ledger.Indexed.queryIn` and
    `Ledger.Indexed.flowIn` evaluate the base even when the component is absent.
  - If bases, notes, or component keys compare equal but differ in a field that
    `(==)` ignores, the ledger keeps one of them and does not specify which. The
    predicates of `Ledger.Indexed.settle`, `Ledger.Indexed.carryBefore`, and
    `Ledger.Indexed.carryBeforeClosing` must not distinguish equal notes.
  - Bases with the same hash can come in a different order in the `HashMap`
    that `Ledger.Indexed.component` or `Ledger.Indexed.sidesIn` returns.
  - Decoding fails for a ledger whose indexes contradict each other, or whose
    totals or flows are negative or NaN. It drops stored totals and flows of
    zero. The public operations never write any of these.
  - A ledger can hold at most 2^30 bases, and a note fewer than 2^31 amounts.
    Beyond these limits, the library raises an error.

- `Model.runModel` and `Model.streamModel` now evaluate every observed row at
  its observation point, after all checks at that point have succeeded. The rows
  that `runModel` collects therefore no longer keep the ledgers of past terms in
  memory. In the contract economy with 128 firms, with a ledger that keeps one
  past term and one observed value per firm and term, this change alone lowered
  the peak live memory from 15.7 MB to 2.4 MB for a run of 100 terms, and from
  45.3 MB to 5.0 MB for 300 terms.

  - If the computation of a row raises an exception, the run now raises it at
    the observation point, even if you never read the row. Previously, the
    exception could be deferred until you read the field.
  - When every row was read, the measured runs took about the same time or less.
    When no row was read, a model with 1,000 agents and three observed values
    per agent and term took about 10% longer. It also held 81 MB instead of
    62 MB from the operating system, although its peak live memory fell from
    42.5 MB to 36.9 MB.

- Some operations of `Ledger.Indexed` take longer than in 0.1.0.0:

  - `componentsOf` takes 160 to 170 ns per call instead of 29 ns.
  - `queryIn` and `flowIn` take up to 67% longer for a query without wildcards.
  - Reading a component after every single posting takes up to 38% longer.
  - Posting 99,000 single entries without a read, and then reading the ledger
    once, takes about 25% longer.
  - Decoding a ledger and then reading its whole journal takes about 50%
    longer.
  - In a ledger with 10,000 or more components that no longer hold entries,
    posting one entry and then reading a component takes up to 63% longer. With
    100,000 such components, carrying balances forward takes about 24% longer.

- In `ExchangeAlgebra.Simulation.Eval.Internal`, which is outside the package's
  API stability guarantee, the `msPar` field now has the type `Evaluation`
  instead of `Par`. If your code sets the field, replace `msPar = strategy`
  with `msPar = EvaluateBy strategy`. `Model.withParallel` still takes a `Par`.

- The upper bounds on two dependencies are higher: `containers < 0.9` and
  `parallel < 3.4`. The package was built and tested on GHC 9.10 with
  `containers` 0.8.1 and `parallel` 3.3.0.0. The examples in the API
  documentation were not run with these versions. The upper bound on `random`
  stays `< 1.3`: with `random` 1.3 the same seed yields different simulation
  numbers.

### Documentation

- The API documentation now links to functions and constructors that other
  modules define, such as `Context.post` and `Types.AtTermStart`. The
  description of `Context.Initial` no longer lists `policies`, a function that
  does not exist, and lists `Context.own`, which it omitted.

- The description of `Model.withParallelAgents` now explains a rare crash of
  programs that run on several cores on Apple silicon. A defect in the runtime
  system of GHC causes it.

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
