# Simulating withdrawals over several periods

In [Multiple accounting entities](../journal/agents.md), a business and Bank A both record one withdrawal. Extend that example to three businesses that withdraw deposits in each of four periods and pay the cash as wages. In every period, each business decides the amount from a random draw and its own balance, and both sides of the withdrawal enter the journal.

The simulation functions are in a separate package, exchangealgebra-simulation. The program that you build in this chapter prints the deposits of each business and the deposit liability of Bank A at the end of each period:

```text
{{#include ../../code/simulation.expected:1:16}}
```

In every period, the three deposits add up to the liability of Bank A.

A *period* here is one step of simulated time. The simulation package calls it a `Term`, as in `mkTerm` and `TermEnd`. That name is unrelated to the terms of the algebra. This chapter uses *period* for time and *term* for the algebra.

## Add the simulation package {#add-the-simulation-package}

Use exchangealgebra-0.8.1.1 and exchangealgebra-simulation-0.1.1.0 in the project prepared in [Add the package to a Stack project](../usage/installation.md#add-the-package-to-a-stack-project). In `stack.yaml`, list both packages under `extra-deps`:

```yaml
extra-deps:
- exchangealgebra-0.8.1.1
- exchangealgebra-simulation-0.1.1.0
```

In `package.yaml`, add the simulation package and the packages that the example imports:

```yaml
dependencies:
- base
- binary
- containers
- deepseq
- exchangealgebra == 0.8.1.1
- exchangealgebra-simulation == 0.1.1.0
- random
```

Run `stack build` in the project directory to build the dependencies.

## Declare the base {#declare-the-base}

Save the code blocks in their displayed order as `Main.hs`. Start with the language extensions and imports:

```haskell
{{#include ../../code/simulation.hs:setup}}
```

`ExchangeAlgebra.Simulation.Context` exports its own `Hat`, `Not`, `:<`, `.@`, and `.+` for writing terms inside a model. They follow the notation of the earlier chapters. The qualified name `EA` refers to the constructors of `ExchangeAlgebra` when the program queries the finished journal.

Number the businesses in the element type for accounting entities, then declare the base:

```haskell
{{#include ../../code/simulation.hs:base}}
```

`Business 1`, `Business 2`, and `Business 3` identify separate accounting entities. The simulation also requires an `NFData` instance for each element type. GHC derives it from `Generic`.

The simulation keeps one balance for each base and looks the balances up by key. Declare the key with a `Partition` instance:

```haskell
{{#include ../../code/simulation.hs:partition}}
```

`partKey` receives the elements of a base without its direction and returns the key. Here the key is the accounting entity, so the Cash and Deposits balances of Business 1 share a key but remain separate balances. `groupOf` can assign several keys to one larger group. This model needs no larger groups, so `groupOf` returns the key unchanged.

## Define the stages of a period {#define-the-stages-of-a-period}

Name the model and list what happens in each period:

```haskell
{{#include ../../code/simulation.hs:events}}
```

`Withdrawals` serves only as a type that identifies the model. The constructors of `Event` name the stages. In every period, the simulation runs the stages in the order of their declaration. The simulation requires both `Binary` and `NFData` instances for `Event`.

Write what each business records in each stage:

```haskell
{{#include ../../code/simulation.hs:model}}
```

In the `ModelSig` instance, `EventT` selects the stages, `KeyT` the keys of the agents, and `BaseT` the base. An *agent* is a participant that acts in the stages. The businesses are the agents of this model, and their keys are the numbers 1 to 3. Bank A takes no action of its own. Its terms are part of the entries that the businesses post.

The simulation runs the action of `stageOf` once for each agent. The action uses these operations:

- `me` returns the key of the agent that is acting.
- `accounts` returns the balances at the start of the stage. All agents of a stage read the same balances. After every agent has acted, the simulation adds their entries to the journal in ascending key order. In `PayWages`, each business therefore reads the cash that it received in `Withdraw`.
- `balance book base` returns the `Not` total minus the `Hat` total for one base. It is a different function from `balance` in `ExchangeAlgebra`, which compares debit and credit totals.
- `draw` passes a random number generator to a function and returns the function's result. The generator depends on the random seed, the position of the period in the run, the stage, the agent's position in ascending key order, and the label, here `"bills"`. The same model, periods, and seed therefore give the same draws. Reusing a label in one action gives the same generator again, so give each independent draw its own label.
- `post` records an entry, which is a sum of terms. The simulation attaches a note that contains the stage and the period.

In `Withdraw`, each business draws a number of 1,000-yen bills from one to five and withdraws that amount, or its whole deposit if the deposit is smaller. The entry has the same four terms as the January 10 withdrawal in [Record both sides of the withdrawal](../journal/agents.md#record-both-sides-of-the-withdrawal), with the business and the amount replaced. In `PayWages`, the business debits WageExpenditure and credits Cash for all the cash it holds. The employees are outside the model, so nobody records the receipt.

The simulation stores amounts as `Double`, while the earlier chapters use `MoneyDecimal`. This example records whole numbers of yen, which `Double` represents exactly at this size.

## Set the opening balances {#set-the-opening-balances}

Give each business a deposit of 10,000 yen before the first period:

```haskell
{{#include ../../code/simulation.hs:opening}}
```

`setupAgents` lists the agents. Each business debits Deposits and credits CapitalStock, and Bank A debits Cash and credits DepositPayable. This model uses none of the remaining fields of `Setup`. They hold `()` or, for the contract entries, `atStart []`.

## Run the model and read the balances {#run-the-model-and-read-the-balances}

Choose the balances to read at the end of each period, and print one line for each value:

```haskell
{{#include ../../code/simulation.hs:observation}}
```

`observeAgents` reads one value for each agent, and `observeTotal` reads one value for the whole model. Here `observeTotal` reads the liability recorded for Bank A. It does not add up the deposits of the businesses. Combine observations with `<>`.

Define two functions that check the finished journal:

```haskell
{{#include ../../code/simulation.hs:checks}}
```

Run the model for periods 1 to 4 with the random seed 42:

```haskell
{{#include ../../code/simulation.hs:results}}
```

`runModel` returns the observed values in `reportRows`. Because the observation includes `finalJournals`, the report also contains the accounting journal and the contract journal as they are at the end of the run. `accountJournal` selects the accounting journal. The contract journal of this model is empty.

The code blocks in [Check the journal](#check-the-journal), [Evaluate the agents in parallel](#evaluate-the-agents-in-parallel), and [Keep a shorter history](#keep-a-shorter-history) continue `main`. After you add all of them, run `stack exec -- ghc -Wall -Werror -threaded -rtsopts Main.hs -o simulation-example` in the project directory, then run `./simulation-example`. The program first prints the balances at the end of each period, then the output shown in those three sections.

## Check the journal {#check-the-journal}

`post` rejects negative amounts, infinities, `NaN`, and amounts above 2<sup>900</sup>. It does not check that debits equal credits. Compare the debit and credit totals of each accounting entity:

```haskell
{{#include ../../code/simulation.hs:check-results}}
```

The program prints:

```text
{{#include ../../code/simulation.expected:17:21}}
```

Business 1 debits the opening deposit, the cash withdrawn, and the wages, 10,000 yen each. Check each accounting entity separately, because an imbalance in one record could offset an imbalance in another. The totals cover the opening entries and all four periods together, so two errors that offset each other within one accounting entity's record remain undetected. The totals are whole numbers of yen, so the program compares them with `==`. If your model records fractional amounts, compare the totals within a tolerance.

## Evaluate the agents in parallel {#evaluate-the-agents-in-parallel}

By default, the simulation evaluates the agents one at a time. Pass `withParallelAgents` to `runModelWith` to evaluate the agents of each stage in parallel:

```haskell
{{#include ../../code/simulation.hs:parallel}}
```

The program prints:

```text
{{#include ../../code/simulation.expected:22:22}}
```

The library divides the agents into batches. You choose the number of cores when you start the program. For example, `./simulation-example +RTS -N4` uses up to four cores. The `-N` option requires a program compiled with `-threaded` and `-rtsopts`.

For the same model, periods, and seed, the results are identical to those of the default evaluation for every number of cores, as long as every computation in the model terminates and raises no exception. See [`withParallelAgents`](https://hackage.haskell.org/package/exchangealgebra-simulation/docs/ExchangeAlgebra-Simulation-Model.html#v:withParallelAgents) for the exact condition.

Starting parallel work takes time. Each business in this example performs only a few operations, so parallel evaluation can take longer than the default. Use it for a model with many agents or long computations in each agent, and measure the time with and without it.

> **Caution:** On Apple silicon, a program that runs on several cores can, in rare cases, crash with a segmentation fault, usually soon after it starts. The cause is [a defect in the runtime system of GHC](https://gitlab.haskell.org/ghc/ghc/-/issues/28001), which also affects programs that do not use this package. If the program crashes in this way, run it again.

## Keep a shorter history {#keep-a-shorter-history}

By default, the journal keeps the entries of every period, so it grows with the length of the run. Pass `withRetention` to replace the entries of old periods with the resulting balances:

```haskell
{{#include ../../code/simulation.hs:retention}}
```

The program prints:

```text
{{#include ../../code/simulation.expected:23:24}}
```

`CarryoverAfter window` keeps the entries of the most recent `window` periods, one in this example, and carries the older balances forward. The observed values stay the same because this model reads only balances. All businesses share one note for each stage and period. The full journal therefore has nine notes: one for the opening entries and two for each of the four periods. The shorter journal has three: one for the balances carried forward and two for the last period.

The shorter journal no longer contains the entries of periods 1 to 3. Keep the full history when you need to check or print those entries after the run.

Tested with exchangealgebra-0.8.1.1 and exchangealgebra-simulation-0.1.1.0 on 2026-12-28.

## Reference {#reference}

| Type or operation | Inputs and result |
|---|---|
| `ModelSig` instance | Select the types of the stages (`EventT`), the agent keys (`KeyT`), and the base (`BaseT`), and define `stageOf`. The other types and methods have defaults. |
| `Partition` instance | Give the key under which the simulation groups the balances of each base. |
| `stage action` | Run the action for every agent of the stage with the balances at the start of the stage. |
| `post entries` | Record entries under the current stage and period. An invalid amount stops the run with an error. A zero amount adds nothing. |
| `Setup` | Collect the parameters, agents, shared state, and opening entries of a model. |
| `atStart batches` | Record the opening entries before the first period. |
| `Run (first, last) seed` | Set the first and last periods, both included, and the random seed. |
| `observeAgents point label reading` | Read one value for each agent at the selected point of each period. |
| `observeTotal point label reading` | Read one value for the whole model at the selected point of each period. |
| `finalJournals` | Add the accounting journal and the contract journal, as they are at the end of the run, to the report. |
| `runModel setup run observation` | Run the model and return a `Report`, or an error if the setup, the run, or an entry is rejected. |
| `runModelWith change setup run observation` | Run the model after changing how it runs, for example with `withParallelAgents` or `withRetention policy`. |

For the mathematical definitions of a stage and a period, see [Definitions of stages and periods](definitions.md). For models with contracts, trade networks, input-output tables, or output files, see the [exchangealgebra-simulation package](https://hackage.haskell.org/package/exchangealgebra-simulation).
