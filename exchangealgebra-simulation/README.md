# exchangealgebra-simulation

Use exchange algebra journals to represent the accounting state of a simulation.
A model runs over a range of terms (its time periods). In each term, the agents
act in a sequence of stages, and each stage is named by a value of the model's
event type. A model defines what its agents post in each stage. It can also give
each agent a state record and update shared state at the end of the term.

The evaluator runs the stages term by term and tags every entry with its event
and term. It keeps two journals. The accounting journal holds the bookkeeping
entries. The contract journal holds quantities that a model tracks outside
bookkeeping, such as outstanding orders.

## Installation

In a Stack project with GHC 9.10, use Stackage `lts-24.65` and add these entries
to `stack.yaml` under `extra-deps`.

```yaml
extra-deps:
- exchangealgebra-0.8.0.0
- exchangealgebra-simulation-0.1.0.0
```

Add both packages to `package.yaml` in the component that imports them.

```yaml
dependencies:
- exchangealgebra
- exchangealgebra-simulation
```

## Run a production stage

This model starts with four units of raw materials and converts two units into
products in each of two terms. The stage records both changes with non-negative
values. `Hat` marks the decrease in raw materials and `Not` marks the increase
in products.

The program also imports `base`, `binary`, `containers`, `deepseq`, and
`hashable`. Add them to the same `dependencies` list in `package.yaml`. Save the
program as `Main.hs` in the project root.

```haskell
{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE TypeApplications #-}
{-# LANGUAGE TypeFamilies #-}

import Control.DeepSeq (NFData)
import Data.Binary (Binary)
import Data.Hashable (Hashable)
import qualified Data.Map.Strict as Map
import GHC.Generics (Generic)

import ExchangeAlgebra.Accounting.Account (AccountTitles(Products, RawMaterials))
import ExchangeAlgebra.Algebra.Base (CountUnit(Amount))
import ExchangeAlgebra.Simulation.Context
  (Side(..), Sided((:<)), atStart, balance, post, stage, (.+), (.@))
import ExchangeAlgebra.Simulation.Eval (Run(..), Setup(..))
import ExchangeAlgebra.Simulation.Model
  (ModelSig(..), Obs(..), Report(..), When(TermEnd), observeAgents, runModel)
import ExchangeAlgebra.Simulation.Template.Vocabulary.Axes
  (AccountBase, AccountKey, Good(..), Owner(..), SectorId(..))
import ExchangeAlgebra.Simulation.Types (mkTerm, unTerm)

data Factory

data Event = Produce
  deriving stock (Bounded, Enum, Eq, Generic, Ord, Show)
  deriving anyclass (Binary, Hashable, NFData)

products, materials :: AccountKey
products  = (Products,     Good 1, Owner 1, Amount)
materials = (RawMaterials, Good 1, Owner 1, Amount)

instance ModelSig Factory where
  type EventT Factory = Event
  type KeyT   Factory = SectorId
  type BaseT  Factory = AccountBase
  stageOf _ Produce = stage $ post $
    2 .@ Not :< products .+
    2 .@ Hat :< materials

opening :: Setup Factory
opening = Setup
  { setupParams    = ()
  , setupAgents    = Map.singleton (SectorId 1) ()
  , setupShared    = ()
  , setupAccounts  = atStart [4 .@ Not :< materials]
  , setupContracts = atStart []
  }

main :: IO ()
main = do
  first <- either (fail . show) pure (mkTerm 1)
  lastTerm <- either (fail . show) pure (mkTerm 2)
  let run = Run (first, lastTerm) 42
      stock = observeAgents TermEnd "products" $ \_ _ book ->
        balance book products
  report <- either (fail . show) pure (runModel @Factory opening run stock)
  mapM_ (\row -> print (unTerm (obsTerm row), obsValue row)) (reportRows report)
```

From the project root, build the dependencies and run the program.

```bash
stack build
stack runghc Main.hs
```

`stageOf` gives the entries that each agent posts for an event. `Run` takes the
first and last terms and the random seed, which this model does not use.
`observeAgents` reads one value per agent. Its function receives the agent's
key, the agent's parameters, and the accounting balances, here named `book`.
Each output line contains the term and the factory's product balance at the end
of that term.

```text
(1,2.0)
(2,4.0)
```

## Module guide

Every module in the table has the prefix `ExchangeAlgebra.Simulation.`.

| Module suffix | Use it to |
| --- | --- |
| `Model`, `Eval` | Define and run a model, collect observations, or advance a model one term at a time. |
| `Context`, `Types` | Write stage actions, post entries, read balances, and construct terms. |
| `Ledger`, `Ledger.Indexed` | Inspect journal entries, choose how many past terms to keep in memory, and query balances by base. |
| `Spill` | Write completed terms to disk and restore the accounting and contract journals. |
| `Random` | Set up named random streams for model inputs or shared updates. |
| `Template.Vocabulary.Axes` | Use ready-made types for goods, owners, sectors, and accounting bases. |
| `Template.FixedPriceIO`, `Template.InputOutput.Technology`, `Template.Trade.Contract` | Assemble fixed-price input-output models and reuse production and trade rules. |
| `Network`, `Network.Flows`, `Network.Csv`, `Network.Journal` | Construct trade networks and input coefficients, generate industrial flows, load network data from CSV, and sum journals over network edges. |
| `Analysis` | Compute Leontief inverses and ripple effects. |
| `Output` | Export time series, term slices, and input-output matrices as CSV. |
| `Optimize`, `Optimize.Annealing`, `Optimize.GA` | Use the solver interface, simulated annealing, or a real-coded genetic algorithm. |

The four exposed modules whose names end in `.Internal` are outside the
package's API stability guarantees.

## Accounting guarantees

The evaluator rejects entry values that are negative, infinite, NaN, or too large to
add reliably. It does not check that debits equal credits. If your model requires
balanced journals, test that debits equal credits at the points where they must,
such as the end of each term.

## Migration from exchangealgebra 0.7

See [Migrating to 0.8](https://github.com/yakagika/ExchangeAlgebra#migrating-to-08)
for the changes to package dependencies and imports.

## License

MIT.
