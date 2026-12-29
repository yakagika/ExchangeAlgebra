# Definitions of stages and periods

> **Note:** This chapter is optional background for the simulation package. To write and run a model, go to [Simulating withdrawals over several periods](model.md).

A simulation divides each period into stages. This chapter defines the result of a stage and of a period, states when two stages can be exchanged, and lists the corresponding library functions.

The numbers of the definitions and examples continue from [Definitions and axioms](../algebra/definitions.md). The definitions use exact real amounts. The library stores `Double` amounts, and each property says what remains true for `Double` amounts. The properties assume that every computation terminates and no action fails.

## State of a model {#state-of-a-model}

**Definition 14 (Periods, stages, and agents).** A run covers consecutive periods from a first period to a last period, both included. Every period runs the same finite list of stages $\sigma_1,\ldots,\sigma_m$ in this order. The agents form a finite, nonempty set $A$, ordered by their keys.

**Definition 15 (State).** The state of a model is a tuple $W=(J,K,c,r,d)$ with these components:

- $J$ is the accounting journal.
- $K$ is the contract journal. Its bases can have a different type from those of $J$.
- $c$ is the shared state, which every agent can read.
- $r$ assigns each agent $a\in A$ its agent state $r(a)$.
- $d$ assigns each agent the values derived for it in the current period (Definition 20).

$J$ and $K$ are functions from notes to sums of terms, as in [Definition 11](../algebra/definitions.md#finite-journals). The note of an entry made in a stage is the pair of that stage and the period.

**Definition 16 (Balance).** The balance of a journal $J$ at a base $e$ is the total of its `Not` amounts minus the total of its `Hat` amounts at $e$, taken over all notes:

$$
\operatorname{bal}(J)(e)=\sum_{n\in N}\left(\sum_j a_j(n,e)-\sum_k b_k(n,e)\right).
$$

Here $N$ is the set of notes, and $a_j(n,e)$ and $b_k(n,e)$ are the increases and decreases that $J$ records at $e$ under the note $n$. A balance can be negative, although every amount in the journal is nonnegative. Two journals with different terms can have the same balances.

The balance of a sum of journals is the sum of their balances:

$$
\operatorname{bal}(J_1+J_2)(e)=\operatorname{bal}(J_1)(e)+\operatorname{bal}(J_2)(e).
$$

The change that an entry makes to a balance therefore does not depend on the terms already in the journal.

The library keeps a *stored balance* for each base, a `Double` that it updates whenever entries are added. `balance` returns the stored balance, which can differ from the exact balance because of rounding.

Usage: [Declare the base](model.md#declare-the-base) and [Define the stages of a period](model.md#define-the-stages-of-a-period).

## Simultaneous stages {#simultaneous-stages}

**Definition 17 (Simultaneous stage).** An action $\sigma$ defines a simultaneous stage. Fix the parameters of the model, the settings of the run, the period, and the position of the stage in the period. From the state $W=(J,K,c,r,d)$ at the start of the stage, the action computes for each agent $a$ an accounting entry $\mu_a$, a contract entry $\kappa_a$, and a new agent state $r'(a)$:

$$
\sigma(a,W)=(\mu_a,\kappa_a,r'(a)).
$$

The stage adds the entries of all agents under its note $n$ and replaces the agent states. The state after the stage is $(J',K',c,r',d)$ with

$$
J'=J+\sum_{a\in A}(\mu_a\mid n),
\qquad
K'=K+\sum_{a\in A}(\kappa_a\mid n).
$$

For the agent $a$, the action reads the balances of both journals, the shared state, and the agent state and derived values of $a$. In the library, the action can also read the totals of the `Not` and `Hat` amounts at each base and the *period totals*. The period totals cover only the amounts added in the current period and are kept separately for each stage and for closing entries (Definition 20). The action cannot read the individual terms of a journal, the state of another agent, or an entry made in the same stage.

An action can also draw random numbers. Its generator depends on the random seed, the position of the period in the run, the position of the stage in the period, and the position of the agent in ascending key order.

**Property 1 (Order of evaluation).** Everything that the action reads is fixed at the start of the stage, so the result of the stage does not depend on the order in which the agents are evaluated. The library can therefore evaluate them in parallel. It always adds the entries in ascending key order, so the stored balances are also the same for every order of evaluation.

Usage: [Define the stages of a period](model.md#define-the-stages-of-a-period) and [Evaluate the agents in parallel](model.md#evaluate-the-agents-in-parallel).

## Stages in turn {#stages-in-turn}

**Definition 18 (Stage in turn).** An action $\sigma$ and an order define a stage in turn. The order is a finite list $a_0,\ldots,a_{p-1}$ of agents, computed once at the start of the stage from the state $W$. It can repeat or omit agents, and it can be random. Let $W_0=W$. In turn $i$, the action computes the result of agent $a_i$ from the turn number $i$, the state $W$, and the current state $W_i=(J_i,K_i,c,r_i,d)$:

$$
\sigma(i,a_i,W,W_i)=(\mu_i,\kappa_i,s_i).
$$

The stage adds these entries under its note $n$ before the next turn:

$$
J_{i+1}=J_i+(\mu_i\mid n),
\qquad
K_{i+1}=K_i+(\kappa_i\mid n).
$$

The state of agent $a_i$ becomes $s_i$, and the other agent states do not change. The state after the stage is $W_p$.

In the library, `accounts` and `contracts` read the balances of $W$, while `latest` and `latestContracts` read the balances of $W_i$. The action reads the agent state of $a_i$ from $W_i$. The random number generator depends on the same values as in Definition 17, except that the turn number replaces the position of the agent. `shuffled` computes a random order with a separate generator.

**Property 2 (Agreement with a simultaneous stage).** At one point of a run, evaluate the same action once as a stage in turn and once as a simultaneous stage. The two results are identical, including the stored balances, under these conditions:

- The order lists every agent once, in ascending key order.
- The action uses neither `latest` nor `latestContracts`.
- In each turn, the action records at most one entry in each journal. It calls `post` or `postPosting` at most once in total, and `postContract` or `postContractPosting` at most once in total. One call can record several terms.

**Example 4 (A limited balance).** Bank A has 5,000 yen in cash. Each of three businesses asks for 3,000 yen. If Bank A has less, the business withdraws what is left. The action receives the balances as the argument `book`:

```haskell
{{#include ../../code/stages.hs:withdraw}}
```

The two kinds of stage pass different balances to this action. `turnsBy` declares the order, here the ascending order of the keys:

```haskell
{{#include ../../code/stages.hs:kinds}}
```

After the stage, the cash balances of Businesses 1 to 3 and Bank A are:

```text
{{#include ../../code/stages.expected:1:2}}
```

In the simultaneous stage, every business reads the opening balance of 5,000 yen and withdraws 3,000 yen. The cash balance of Bank A becomes −4,000 yen. In the stage in turn, Business 2 reads the remaining 2,000 yen, and Business 3 reads zero.

In a simultaneous stage, the model itself must divide a limited balance among the agents. For example, `stageWith` can compute a table of shares from the state at the start of the stage and pass it to every agent.

## Exchanging two stages {#exchanging-two-stages}

**Definition 19 (Bases that a stage reads and writes).** Treat the bases of the accounting journal and of the contract journal as distinct. A write set of a stage $\sigma$, written $\operatorname{write}(\sigma)$, contains every base at which $\sigma$ can add a term with a nonzero amount. If $\sigma$ reads its journals only through balances, a read set, written $\operatorname{read}(\sigma)$, contains every base whose balance can affect the entries of $\sigma$. If two states differ only in their journals and have the same balances on $\operatorname{read}(\sigma)$, then $\sigma$ adds the same entries to both.

**Property 3 (Exchange of adjacent stages).** Let $\sigma$ and $\tau$ be adjacent stages of a period with different notes $n_\sigma$ and $n_\tau$. Assume that they read their journals only through balances, draw no random numbers, and neither read nor write agent states or derived values. Assume also that neither stage writes a base that the other reads:

$$
\operatorname{write}(\sigma)\cap\operatorname{read}(\tau)=\varnothing,
\qquad
\operatorname{write}(\tau)\cap\operatorname{read}(\sigma)=\varnothing.
$$

If each stage keeps its note, both orders of the two stages lead to the same state in exact arithmetic, and the rest of the run is the same.

To see why, let $\mu_\sigma$ be the sum of the accounting entries that $\sigma$ adds when it runs first, and let $\mu_\tau$ be the corresponding sum for $\tau$. The entries of $\sigma$ change no balance that $\tau$ reads, so $\tau$ adds $\mu_\tau$ in either order. The same holds for $\sigma$. The stages add their entries under different notes, so both orders give the journal $J+(\mu_\sigma\mid n_\sigma)+(\mu_\tau\mid n_\tau)$. The same argument applies to $K$.

The two stages can write the same base. Entries are added to the journal, and neither stage replaces the entries of the other. An agent state is different. It is a record with named fields (Definition 21), and writing a field replaces its value. To exchange stages that use agent states, extend both sets. Add to the read set every base whose balance, and every field whose value, can affect the entries, the values written to fields, or whether a field is written. Add to the write set every field that the stage can replace. Also require that the stages write no common field.

These conditions are sufficient but not necessary. Two limitations apply in the library:

- The two orders can round a stored balance differently. An action that compares balances can then choose another branch.
- The library does not derive or check the read and write sets. List them from the actions of the model.

**Example 5 (Three stages in six orders).** Add two stages to the withdrawal in turn of Example 4:

```haskell
{{#include ../../code/stages.hs:others}}
```

The read and write sets of the three stages are:

| Stage | Reads | Writes |
|---|---|---|
| `WithdrawInTurn` | Cash of Bank A | Cash and Deposits of the businesses, Cash and DepositPayable of Bank A |
| `PayFee` | None | PaymentFees and Deposits of the businesses, DepositPayable and ReceiptFee of Bank A |
| `PayWages` | Cash of the businesses | WageExpenditure and Cash of the businesses |

`PayFee` can be exchanged with either of the other stages when the two are adjacent, although it writes Deposits and DepositPayable, as `WithdrawInTurn` does. `WithdrawInTurn` writes the cash of the businesses, which `PayWages` reads, so Property 3 does not cover the exchange of these two stages. The final balances can therefore depend only on whether the withdrawal comes before the wages.

For each of the six orders, the following output lists the cash of Businesses 1 to 3 and Bank A at the end of the period, then the wages in the same order:

```text
{{#include ../../code/stages.expected:3:8}}
```

The three orders in which the withdrawal precedes the wages give the same balances. In the other three, the businesses have no cash when `PayWages` runs. They pay no wages and keep the cash that they withdraw later.

In this program, the notes identify each stage by its position, `First`, `Second`, or `Third`. An exchange therefore also changes the notes, and the output shows only the balances.

The complete program is [stages.hs](https://github.com/yakagika/ExchangeAlgebra/blob/master/site/code/stages.hs). It takes the order of the stages as a parameter of the model.

Tested with exchangealgebra-0.8.1.1 and exchangealgebra-simulation-0.1.1.0 on 2026-12-29.

## Periods {#periods}

**Definition 20 (Period).** A period takes the state at its start to the state at the start of the next period. The simulation performs these steps in order:

1. It clears the derived values and the period totals that remain from the preceding period. It then computes the fields of the agent state that are declared with `recompute AtTermStart`.
2. It runs the stages $\sigma_1,\ldots,\sigma_m$. After a stage declared with `stageThen`, it replaces the derived values of each agent with values computed from the state after that stage. Later stages of the period read them with `env`.
3. It adds the closing entries that `settlement` selects. By default, there are none.
4. It computes the fields that are declared with `recompute AtTermEnd`.
5. It updates the shared state with `sharedUpdate`.
6. It updates or resets the fields of the agent state as Definition 21 describes.
7. It shortens the journals if a carryover is due (Definition 22). By default, there is no carryover.

An observation reads the state after a stage (`After`), after step 3 (`TermEnd`), or after step 7 (`NextBoundary`). An observation at `TermEnd` therefore does not see the values computed in step 4.

**Property 4 (Balances between periods).** Steps 1 and 4 to 7 preserve every balance. The balance at the start of a period is therefore the balance at the end of the preceding period, and the change over a period is the sum of the balances of the entries added in steps 2 and 3. The stored balances also stay the same in steps 1 and 4 to 7, but adding an entry in step 2 or 3 can round them.

**Property 5 (Debits and credits).** Suppose that all amounts are in one currency. If the opening entries and every entry added later each have equal debit and credit totals, the accounting journal has equal debit and credit totals after every stage. With `Double` amounts, rounding can leave a small difference between the two totals. The library does not check that the entries of a model are balanced. See [Check the journal](model.md#check-the-journal).

**Definition 21 (Rules for the agent state).** An agent state is a record with named fields. Each field has one rule:

| Rule | Value during a period | Step 6 |
|---|---|---|
| `updateEach` | Does not change. | Computes the next value from the agent state after step 4 and the shared state before step 5. All fields with this rule read the same state. `updateEach pure` keeps the value. |
| `recompute` | Computed in step 1 or step 4, in the order of declaration. Each computation reads the results of the earlier ones. | Resets the field to its blank value. |
| `stageWritten` | Replaced by the stages that write the field. | Keeps the value with `Keep`, or resets the field with `Blank`. |

## Shorter journals {#shorter-journals}

**Definition 22 (Carryover).** Two journals are balance-equivalent if they have the same balance at every base. A carryover replaces all terms of the old periods together with at most one term at each base, so that the new journal is balance-equivalent to the original.

**Property 6 (Runs with a shorter journal).** If the actions, rules, and observations of a model read the journals only through balances and period totals, a carryover changes no later entry and no observation. The library keeps the stored balances and the period totals separately from the terms, and a carryover changes neither the stored balances nor the period totals. The property therefore also holds for a model that reads the journals only through these `Double` values.

Other values can differ between a run with carryover and a run without it. Examples are the totals of the `Not` and `Hat` amounts at a base, lists that include bases with a zero balance, the journals themselves, and balances computed from the terms of the journals. The terms carried forward preserve the exact balances only up to rounding, because each term records the exact balance of the old terms at its base, rounded once to a `Double`. In the contract journal, a carryover removes the old terms without a replacement at a base that has a stored balance of zero and no entry in the periods kept, even if the exact balance of the old terms is not zero.

Usage: [Keep a shorter history](model.md#keep-a-shorter-history).

## Corresponding functions {#corresponding-functions}

The following types and functions of the [exchangealgebra-simulation package](https://hackage.haskell.org/package/exchangealgebra-simulation) correspond to the definitions:

| Definition | Types and functions |
|---|---|
| 14 (Periods, stages, and agents) | `Run`, `EventT`, `KeyT` |
| 15 (State) | `Setup`, `CommonT`, `RecordT`, `EnvT`, `Journals` |
| 16 (Balance) | `accounts`, `contracts`, `balance` |
| 17 (Simultaneous stage) | `stage`, `stageWith`, `post`, `postContract`, `draw` |
| 18 (Stage in turn) | `stageInTurn`, `latest`, `latestContracts`, `turnsBy`, `shuffled` |
| 19 (Bases that a stage reads and writes) | None |
| 20 (Period) | `stageThen`, `env`, `settlement`, `sharedUpdate`, `When` |
| 21 (Rules for the agent state) | `updateEach`, `recompute`, `stageWritten` |
| 22 (Carryover) | `withRetention`, `CarryoverAfter`, `CarryoverEvery` |

The API reference of the package cites a separate specification, for example as “Definition 4.5.” Its numbering differs from the numbering in this manual. Numbers that begin with 2 concern runs and stages, those that begin with 3 concern journals and balances, and those that begin with 4 concern agent states and the steps of a period. Numbers that begin with 6 mainly concern the input-output models, which this chapter does not cover.

Appendix B of [*Accounting State Space as a Foundation for Economic Agent-Based Modeling: An Input–Output Benchmark and Inventory Extension*](https://doi.org/10.21203/rs.3.rs-8485050/v2) describes each stage as a map from states to states and adds an update from each period to the next. The preprint adapts the division of a period into stages from the SOARS framework. Definitions 16 to 19 separate the balances that a stage reads from the entries that it adds.
