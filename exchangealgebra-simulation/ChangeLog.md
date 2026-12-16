# Changelog for exchangealgebra-simulation

## Unreleased

### Added

- Import `ExchangeAlgebra.Simulation.Analysis` for `leontiefInverse` and
  `rippleEffect`, and `ExchangeAlgebra.Simulation.Output` for `Header`,
  `writeFuncResults`, `writeFuncResultsWithContext`, `writeTermIO`, and
  `writeIOMatrix`. Both modules moved from `exchangealgebra`. The two
  function writers take a time formatter and a list of terms in row order.
  The simulation tests now check all 243 ripple matrix entries and the
  CSV output of both function writers.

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
  with `restoreSpill`. It rejects a file whose terms are missing, repeated, out
  of order or cut short.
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
  `RowsAndEntries` chunks from a nonempty run reproduces both final journals
  in that order, including opening entries.
