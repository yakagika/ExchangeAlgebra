# Using your own account titles

Define your own account title type when your chart needs an account outside `AccountTitles` or when you close to a different equity account. A sole proprietor's chart, for example, can close revenue and expenses to owner's capital (`OwnersCapital`) in place of the built-in closing target, `RetainedEarnings`.

Use exchangealgebra-0.8.0.0 in the project prepared in [Add the package to a Stack project](../usage/installation.md#add-the-package-to-a-stack-project). The example starts with an adjusted ledger for a shop and ends with a credit balance of 600 in owner's capital.

## Define the account title type

Wrap the built-in titles with `Std` and add `OwnersCapital`. The `Element` instance uses `Std AccountTitle` as the wildcard. The `BaseClass` instance lets you use `ShopTitle` as the underlying base type in `HatBase ShopTitle`.

```haskell
{{#include ../../code/custom-titles.hs:title}}
```

## Supply account attributes and a closing target

Implement `vocabSpec` and `closingTarget`, the two `AccountVocabulary` methods without defaults. For example, `vocabDivision` and `vocabContra` read the division and contra status from the specification by default.

For `Std` titles, use the built-in specification. For `OwnersCapital`, copy the specification for `RetainedEarnings` to give the new title the same `Equity` division and contra status. Replace the names and description, and clear the aliases inherited from `RetainedEarnings`. Set `closingTarget` to `OwnersCapital`.

```haskell
{{#include ../../code/custom-titles.hs:vocabulary}}
```

> **Note:** The example also supplies `vocabSemantics` to reuse the built-in bookkeeping and reporting metadata. For example, `vocabSemantics OwnersCapital` returns the same `AccountSemantics` record as `accountSemantics RetainedEarnings`, including its roles and reporting eligibility. See [Account titles and their attributes](attributes.md).

## Check the vocabulary laws

The four laws of `AccountVocabulary` use exact equality for titles, divisions, and contra flags. Compare titles with the title type’s `(==)`. A concrete title is any title other than the wildcard.

- Every concrete title has an `AccountSpec`, and `vocabDivision` gives the division recorded in that specification.
- `vocabContra` agrees with the specification's contra flag. It returns `False` for a title without a specification.
- The closing target must be a concrete title with an `AccountSpec`. Its division must be `Equity`, and its contra flag must be `False`.
- `vocabReciprocalPairs` lists pairs of accounts to eliminate in a combined report. Each title in a pair must be concrete and have the `ReciprocalAccount` role in `vocabSemantics`. Neither title may be a `Cost` or `Revenue` account. Each title may occur at most once across all pairs.

Apply `Closing.closingTargetViolation` to `closingTarget :: ShopTitle`. It returns `Nothing`. The `MisclosedTitle` instance sets `closingTarget` to `Misclosed Sales`, so the check returns `Just (ClosingTargetNotEquity Revenue)` for that target.

```haskell
{{#include ../../code/custom-titles.hs:invalid-target}}
```

## Use the title type in a base

Set `TitleOf (HatBase ShopTitle)` to `ShopTitle` in the `ExBaseClass` instance. The default methods read and replace the title while preserving the `Hat` or `Not` direction. See [Declare the base instance](../algebra/bases.md#declare-the-base-instance).

```haskell
{{#include ../../code/custom-titles.hs:base}}
```

## Close the shop's ledger

The adjusted ledger records a debit of 1,000 to cash and a credit of 1,000 to sales, then a debit of 400 to cost of goods sold and a credit of 400 to cash. Cash has a debit balance of 600.

Pass `ledger` to `Closing.closingEntries`. On `Right additions`, add the closing entries to `ledger` with `.+`. Use `accountBalances` and `balanceFor` to read the balances after closing.

```haskell
{{#include ../../code/custom-titles.hs:closing}}
```

Save the complete program as `Main.hs`.

```haskell
{{#include ../../code/custom-titles.hs}}
```

From your Stack project directory, compile and run the program.

```bash
stack exec -- ghc -Wall -Werror Main.hs -o custom-titles
./custom-titles
```

The first two lines report the target checks. The sales and cost of goods sold accounts then show `NoBalance`, and owner's capital shows a credit balance of 600.

```text
{{#include ../../code/custom-titles.expected}}
```

Tested with exchangealgebra-0.8.0.0 on 2026-12-23.

## Use the JCCI chart

Import `ExchangeAlgebra.Accounting.Account.Jcci` to use `JcciTitles` in a ledger limited to the library's Japan Chamber of Commerce and Industry (JCCI) account titles. For a term with hat base type `HatBase Jcci.JcciTitles`, use a pattern synonym such as `Jcci.Cash` as the account title. Enable `PatternSynonyms` for the explicit `pattern Cash` import shown in the example.

Use `Jcci.widen` to convert a JCCI title to `AccountTitles`. Use `Jcci.narrow` to convert a built-in title to `Maybe JcciTitles`. For example, narrowing the built-in `Cash` returns `Just Cash`, and narrowing the macroeconomic title `GovernmentService` returns `Nothing`. `AnyJcci` is the `JcciTitles` wildcard. `Jcci.widen` maps `Jcci.AnyJcci` to `AccountTitle`, and `Jcci.narrow` maps `AccountTitle` to `Just Jcci.AnyJcci`.

To convert an entire ledger with account-only bases, use `mapBasePart Jcci.widen` to embed it in the built-in chart or `Jcci.narrowAlg` to restrict it to JCCI titles.

Save this program as `Main.hs`.

```haskell
{{#include ../../code/jcci-titles.hs}}
```

From your Stack project directory, compile and run the program.

```bash
stack exec -- ghc -Wall -Werror Main.hs -o jcci-titles
./jcci-titles
```

```text
{{#include ../../code/jcci-titles.expected}}
```

Tested with exchangealgebra-0.8.0.0 on 2026-12-23.
