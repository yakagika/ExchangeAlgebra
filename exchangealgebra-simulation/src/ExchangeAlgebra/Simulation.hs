{- |
Module      : ExchangeAlgebra.Simulation
Description : Entry point for the exchange algebra simulation toolkit.
Copyright   : (c) 2026 Kaya Akagi
License     : MIT
Maintainer  : yakagika@icloud.com

Import "ExchangeAlgebra.Simulation.Network" for trade networks and input
coefficients. The adapters in "ExchangeAlgebra.Simulation.Network.Flows",
"ExchangeAlgebra.Simulation.Network.Csv" and
"ExchangeAlgebra.Simulation.Network.Journal" provide industrial flows,
CSV input, and journal summation. Use "ExchangeAlgebra.Simulation.Analysis" for
Leontief inverses and ripple effects and "ExchangeAlgebra.Simulation.Output"
for CSV files. Use "ExchangeAlgebra.Simulation.Spill" to write completed
terms and restore both journals. This entry point exports no names.

> import ExchangeAlgebra.Simulation ()

The library's model interface, layers, and evaluator.

= Idea

A model is __data__ (the type t'ExchangeAlgebra.Simulation.Model.Model'): a stage schedule,
per-agent record rules, an end-of-term update for shared state, initial postings, and parameters.
The __evaluator__ ("ExchangeAlgebra.Simulation.Eval") is one pure interpreter over that data. It
advances terms, evaluates simultaneous stages against a frozen
'ExchangeAlgebra.Simulation.Types.StageView', and runs stages in turn in their declared order. It
attaches the event and term to checked postings and commits them to two indexed ledgers: in
agent-key order for simultaneous stages, and after each turn for stages in turn, preserving each
ledger's posting call order. Typed partial records declare stage writes, while the event enumeration
orders updates, observation, and terminal settlement. Term boundaries preserve the ledger indexes in
memory. Debit-credit balance is not an evaluator invariant: this package's test suite checks exact
and valued balances at selected boundaries. The evaluator handles the term loop, state updates, and
random generator setup.

= Layers (dependencies point downward only)

[generic] "ExchangeAlgebra.Simulation.Types" (axes, numeric conversion, error types, the
  t'ExchangeAlgebra.Simulation.Types.ModelSig' class, 'ExchangeAlgebra.Simulation.Types.StageView'),
  "ExchangeAlgebra.Simulation.Record" (higher-kinded agent records and lifecycle rules and typed
  partial-record patches), "ExchangeAlgebra.Simulation.Ledger.Indexed" (checked postings, component
  indexes, settlement, and carryover), "ExchangeAlgebra.Simulation.Ledger" (entry inspection and
  retention configuration), "ExchangeAlgebra.Simulation.Cohort" (generic cohort postings, due
  queries, and FIFO), "ExchangeAlgebra.Simulation.Posting" (base-polymorphic checked entries and
  opening errors), "ExchangeAlgebra.Simulation.Eval" (the public evaluator phases, immutable
  boundaries, 'ExchangeAlgebra.Simulation.Eval.Run', 'ExchangeAlgebra.Simulation.Eval.RunOf', and
  'ExchangeAlgebra.Simulation.Eval.runTerm') over "ExchangeAlgebra.Simulation.Eval.Internal" (raw
  specification construction and evaluator implementation), "ExchangeAlgebra.Simulation.Context"
  (the context t'ExchangeAlgebra.Simulation.Context.Ctx' in which stages, derivations, record rules,
  and initial records are written, the simultaneous and in-turn stage adapters, and run-setting
  readers), "ExchangeAlgebra.Simulation.Model" (the model value
  t'ExchangeAlgebra.Simulation.Model.Model', built by 'ExchangeAlgebra.Simulation.Model.mkModel'
  from one t'ExchangeAlgebra.Simulation.Types.ModelSig' instance, long-format observations, and
  standard runs), "ExchangeAlgebra.Simulation.Random" (named generators: the label of a draw, the
  input boundary's 'ExchangeAlgebra.Simulation.Random.setupGenerator') over
  "ExchangeAlgebra.Simulation.Random.Internal" (the versioned derivation of every generator and its
  helpers; not a stable interface). "ExchangeAlgebra.Simulation.Types" re-exports
  @ExchangeAlgebra.Simulation.Types.Foundation@ (axes and errors, which
  "ExchangeAlgebra.Simulation.Record" and "ExchangeAlgebra.Simulation.Ledger" import directly) and
  the class from "ExchangeAlgebra.Simulation.Internal" (the class with every type its methods name,
  constructors included; not for model authors). These modules know no stage vocabulary:
  t'ExchangeAlgebra.Simulation.Types.KitEvent' wraps each model's events, and the note type is the
  event-term pair named by t'ExchangeAlgebra.Simulation.Types.NoteT'.

[template] "ExchangeAlgebra.Simulation.Template.FixedPriceIO" supplies the fixed-price input-output
  model interface. "ExchangeAlgebra.Simulation.Template.Vocabulary.Axes" defines sectors, goods,
  owners, and units. Models can extend the account and contract coordinates through
  "ExchangeAlgebra.Simulation.Template.Vocabulary.Keys". The note of each journal entry pairs a
  model event with a term. Input-output technology, trade and inventory, and fixed-price market
  modules provide the rules used by model stages. The template imports the generic core.

[model] A model package defines the event enumeration, environment, parameters, agent record,
  and policy values. It provides the t'ExchangeAlgebra.Simulation.Types.ModelSig' instance and
  assembles the model from its validated input and stage definitions.

[app / test] Drivers build a model, run it with a 'ExchangeAlgebra.Simulation.Eval.Run' or
  'ExchangeAlgebra.Simulation.Eval.RunOf', and fold observations.

= What a model author writes

1. A marker type and its t'ExchangeAlgebra.Simulation.Types.ModelSig' instance: event enumeration,
   per-agent environment, bases, term, key, common, parameters, record, observations, and
   run-setting type. The environment resets through emptyEnv each term.
2. The agent record as a higher-kinded product: 'ExchangeAlgebra.Simulation.Model.initialState'
   supplies an initial record per key, and 'ExchangeAlgebra.Simulation.Model.records' supplies one
   lifecycle rule per field ('ExchangeAlgebra.Simulation.Context.updateEach',
   'ExchangeAlgebra.Simulation.Context.recompute',
   'ExchangeAlgebra.Simulation.Context.stageWritten'). A field retained unchanged uses @Carry@ from
   "ExchangeAlgebra.Simulation.Record.Internal".
3. An event enumeration and the method 'ExchangeAlgebra.Simulation.Model.stageOf' assigning
   'ExchangeAlgebra.Simulation.Context.off', 'ExchangeAlgebra.Simulation.Context.stage',
   'ExchangeAlgebra.Simulation.Context.stageWith', 'ExchangeAlgebra.Simulation.Context.stageThen',
   or 'ExchangeAlgebra.Simulation.Context.stageInTurn' to each event. A stage in turn also declares
   its order with 'ExchangeAlgebra.Simulation.Context.shuffled',
   'ExchangeAlgebra.Simulation.Context.shuffledOf', 'ExchangeAlgebra.Simulation.Context.turnsBy', or
   'ExchangeAlgebra.Simulation.Context.turnsWith'. Stages read their parameters through
   'ExchangeAlgebra.Simulation.Context.param'. Read computed fields with
   'ExchangeAlgebra.Simulation.Record.computed' or the template's computed readers. Template
   readouts receive a 'ExchangeAlgebra.Simulation.Template.FixedPrice.Readout.Reading' for the
   frozen view and term.
4. Shared state: the initial common value and, when it changes, an end-of-term update.
5. Assembly: 'ExchangeAlgebra.Simulation.Model.mkModel' applies the instance's
   'ExchangeAlgebra.Simulation.Model.setup' to its input. The instance supplies initialization,
   record rules, event behavior, settlement, retention, and shared-state updates;
   'ExchangeAlgebra.Simulation.Model.specOf' validates the specification.
6. Run settings: 'ExchangeAlgebra.Simulation.Eval.Run' supplies the inclusive term range and root
   seed. 'ExchangeAlgebra.Simulation.Eval.RunOf' adds an optional external source of draws (the type
   t'ExchangeAlgebra.Simulation.Types.RunSettingT'), separate from economic rules in the model
   input. 'ExchangeAlgebra.Simulation.Model.checkRunWith' checks the setting against the input
   before initialization. Contexts read the range and seed through
   'ExchangeAlgebra.Simulation.Context.thisRun' and the optional source through
   'ExchangeAlgebra.Simulation.Context.runSetting'. Use
   'ExchangeAlgebra.Simulation.Model.startModelOf' or 'ExchangeAlgebra.Simulation.Model.simulateOf'
   with a whole setting; entrances taking a plain 'ExchangeAlgebra.Simulation.Eval.Run' supply no
   external source.

Small models can return 'ExchangeAlgebra.Simulation.Types.OtherSpecError' for construction checks.
When callers distinguish failure kinds, use a model-specific error type. The fixed-price
input-output template
supplies a t'ExchangeAlgebra.Simulation.Template.Vocabulary.Product.ProductMap' in its parameters.

The author does not write the term loop, agent traversal, random-generator plumbing, note-term
checks, domain checks, or term-boundary plumbing. This package's test suite provides
exact, scale-aware, and valued balance checks. These helpers are not part of the public
library.

= What the evaluator fixes

Two journals (accounting and contract); one term shape (term-start derivations, stages in
enumeration order, terminal settlement, and term-boundary updates); observation as a fold over
t'ExchangeAlgebra.Simulation.Model.Snapshot'. Simultaneous stages evaluate all agents against the
same entrance view and commit in key order. 'ExchangeAlgebra.Simulation.Model.withParallelAgents',
or 'ExchangeAlgebra.Simulation.Model.withParallel' with a chunk size, evaluates the agents in
parallel, preserving commit order.
'ExchangeAlgebra.Simulation.Model.withTreeCommit' adds the postings of a commit to the balances
along a fixed tree instead of one agent at a time, so the balances can round differently. Stages in
turn evaluate and commit each declared turn before the next, regardless of these settings; orders
may repeat or omit agents. Normal readers keep the entrance values, while
'ExchangeAlgebra.Simulation.Context.latest' and
'ExchangeAlgebra.Simulation.Context.latestContracts' include earlier turns' postings, excluding
the current turn's own postings. The acting agent's record includes its earlier turns' patches. A
completed stage in turn is observed once, even with an empty order. A stage in turn has no
post-commit derivation variant corresponding to 'ExchangeAlgebra.Simulation.Context.stageThen'.
Between-term boundaries retain the whole run setting. A different execution strategy is a second
interpreter over the same 'ExchangeAlgebra.Simulation.Eval.Internal.ModelSpec', not a change to this
evaluator.

= Reading order

"ExchangeAlgebra.Simulation.Types" (axes and t'ExchangeAlgebra.Simulation.Types.ModelSig'),
"ExchangeAlgebra.Simulation.Record", "ExchangeAlgebra.Simulation.Eval" (entry points
'ExchangeAlgebra.Simulation.Eval.startTerm', 'ExchangeAlgebra.Simulation.Eval.runStages',
'ExchangeAlgebra.Simulation.Eval.endTerm'), "ExchangeAlgebra.Simulation.Context", and
"ExchangeAlgebra.Simulation.Model" ('ExchangeAlgebra.Simulation.Model.mkModel',
'ExchangeAlgebra.Simulation.Model.startModelOf', 'ExchangeAlgebra.Simulation.Model.simulateOf').

= References to the formalization

Citations such as @(Definition 6.4.2)@, @(Remark 6.4.4)@, and @(Law 6.1.1)@ in this package
refer to the mathematical formalization of accounting state spaces for economic agent-based
models that this package implements. The formalization is not yet public, so these numbers
cannot be followed from outside the project. After the first release of this package, the
definitions will be published as a chapter of the ExchangeAlgebra manual, and the citations
will point to that chapter.
-}
module ExchangeAlgebra.Simulation () where
