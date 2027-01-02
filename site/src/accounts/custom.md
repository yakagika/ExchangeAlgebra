# Using your own account titles

Define your own account title type when your chart needs an account outside `AccountTitles` or when you close to a different equity account. A sole proprietor's chart, for example, can close revenue and expenses to owner's capital (`OwnersCapital`) in place of the built-in closing target, `RetainedEarnings`.

Use exchangealgebra-0.8.1.3 in the project prepared in [Add the package to a Stack project](../usage/installation.md#add-the-package-to-a-stack-project). The example starts with an adjusted ledger for a shop and ends with a credit balance of 600 in owner's capital.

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
{{#include ../../code/custom-titles.hs:program}}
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

Tested with exchangealgebra-0.8.1.3 on 2027-01-02.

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

Tested with exchangealgebra-0.8.1.3 on 2027-01-02.

## Use the JCCI grade 1 chart

Import `ExchangeAlgebra.Accounting.Account.JcciGrade1` for bookkeeping that needs selected JCCI grade 1 topics, such as industrial bookkeeping, cost accounting, and leases. `JcciGrade1Titles` contains every `JcciTitles` account and 47 additional accounts. `JcciGrade1Titles` covers part of the grade 1 topics and does not define how the additional accounts appear in financial statements.

The import form depends on the account. The 47 additional accounts, such as `FinishedGoods` and `ManufacturingOverhead`, are constructors of `JcciGrade1Titles`. The accounts shared with `JcciTitles`, such as `Cash` and `WorkInProcess`, are pattern synonyms. When you name them in an explicit import list, prefix them with `pattern` and enable `PatternSynonyms` in your module. The import `JcciGrade1Titles(..)` brings only the additional accounts into scope.

The example follows a manufacturer's costs. The company sells goods for 900 in cash and pays 300 for manufacturing overhead. It then transfers the 300 through work in process to finished goods and records 200 of the finished goods as cost of goods sold.

```haskell
{{#include ../../code/jcci-grade1-titles.hs:ledger}}
```

Use `fromJcci` to convert a `JcciTitles` account to `JcciGrade1Titles`. Use `toJcci` to convert a `JcciGrade1Titles` account to `Maybe JcciTitles`. `toJcci` returns `Nothing` for the 47 additional accounts.

```haskell
{{#include ../../code/jcci-grade1-titles.hs:convert}}
```

Save this program as `Main.hs`.

```haskell
{{#include ../../code/jcci-grade1-titles.hs:program}}
```

From your Stack project directory, compile and run the program.

```bash
stack exec -- ghc -Wall -Werror Main.hs -o jcci-grade1-titles
./jcci-grade1-titles
```

After closing, cash has a debit balance of 600 and finished goods has a debit balance of 100. Manufacturing overhead has no balance because the ledger transfers all of it to work in process. Retained earnings shows the profit of 700. The last two lines show the conversion results.

```text
{{#include ../../code/jcci-grade1-titles.expected}}
```

Tested with exchangealgebra-0.8.1.3 on 2027-01-02.

## Use the US GAAP chart

Import `ExchangeAlgebra.Accounting.Account.UsGaap` for basic bookkeeping under US GAAP, through closing and the post-closing trial balance. `UsGaapTitles` has 24 accounts for trading, borrowing, common stock, treasury stock, and available-for-sale debt securities. It does not cover financial statement presentation, credit losses on debt securities, or the tax effects of other comprehensive income. Record other comprehensive income net of tax. The account names are bookkeeping terms and do not represent elements of the FASB US GAAP taxonomy.

Several names, such as `Cash` and `RetainedEarnings`, also exist in `ExchangeAlgebra.Accounting.Account`. Import one of the two modules qualified when you use both.

In the example, a company receives 1,000 for common stock, earns sales revenue of 400, and pays operating expenses of 250. It buys a bond for 300 and classifies it as available for sale. The fair value rises to 340, and the company records the gain of 40 in other comprehensive income. It then sells part of the bond for 170. That part cost 150, so the company reclassifies the realized gain of 20 from other comprehensive income to net income.

```haskell
{{#include ../../code/us-gaap-titles.hs:ledger}}
```

At the end of the period, transfer the balances of `UnrealizedGainOrLossOnDebtSecurities` and `ReclassificationOfRealizedGainOrLoss` to `AccumulatedOtherComprehensiveIncome`. `Closing.closingEntries` closes revenues, expenses, and realized gains and losses to `RetainedEarnings`. It leaves the two accounts for other comprehensive income unchanged. See [Transfers](../exchange/transfer.md) for `mkTransferTable` and `transferEntries`.

```haskell
{{#include ../../code/us-gaap-titles.hs:transfer}}
```

Add the transfers and the closing entries to the ledger. Then pass the result to `closingResiduals`, which reports any balances left in accounts that must have no balance after closing. The last line of `main` checks a ledger without the transfers.

```haskell
{{#include ../../code/us-gaap-titles.hs:closing}}
```

> **Caution:** `closingResiduals` cannot detect a transfer to the wrong account. Check the destination accounts in your transfer table.

Save this program as `Main.hs`.

```haskell
{{#include ../../code/us-gaap-titles.hs:program}}
```

From your Stack project directory, compile and run the program.

```bash
stack exec -- ghc -Wall -Werror Main.hs -o us-gaap-titles
./us-gaap-titles
```

Retained earnings shows 170, which is the operating income of 150 plus the realized gain of 20. Accumulated other comprehensive income shows 20, the unrealized gain on the part of the bond that the company still holds. `NoProblem` confirms that every account that must have no balance after closing has none. The final line reports the two balances left when the transfers are omitted.

```text
{{#include ../../code/us-gaap-titles.expected}}
```

Tested with exchangealgebra-0.8.1.3 on 2027-01-02.

## Move a JCCI ledger to the US GAAP chart

The library has no built-in conversion between the JCCI and US GAAP charts, because an account name and an amount do not always determine the destination. For example, one part of depreciation can belong to cost of goods sold and the rest to operating expenses. Write a rule for the accounts in your own ledger, and apply it to each term.

The example converts a ledger from `JcciGrade1Titles` to `UsGaapTitles`. For each term, the rule returns the US GAAP terms that replace it, or `Nothing` if the account has no destination. If the rule covers every term, `convert` returns the new ledger in `Right`. Otherwise, it returns `Left` with a list of the accounts that have no destination. An account appears in the list once for each of its terms. `convert` does not apply `bar`, so terms on the same base stay separate.

```haskell
{{#include ../../code/jcci-to-us-gaap.hs:convert}}
```

The rule in the example is `toUsGaap`. It assumes the following facts, which the ledger does not record. Check that these facts hold for your company before you reuse the rule.

- The company can use its cash and deposits without restriction.
- The company issued only common stock without par value, and share capital holds all of the proceeds.
- The company uses its buildings, machinery, and fixtures and does not hold them for sale.
- The securities that the company holds or sold are all noncurrent bonds that are available for sale.
- Interest expense comes from borrowings.
- The company reports 60% of its depreciation as cost of goods sold and the rest as operating expenses.

`toUsGaap` computes the second share of depreciation by subtraction, so the two shares always add up to the original amount.

For a loss on the sale of securities, `toUsGaap` reverses `Hat` and `Not` with `revHat`. In `LossOnSalesOfInvestmentSecurities`, `Not` records a loss as a debit. In `RealizedGainOrLossOnDebtSecurities`, `Not` records a gain as a credit, and `Hat` records a loss as a debit. The reversal therefore keeps the loss a debit.

```haskell
{{#include ../../code/jcci-to-us-gaap.hs:rule}}
```

In the example, a company receives 1,000 for common stock and pays 700 for a building and goods. It sells the goods, which cost 300, for 500 in cash and records depreciation of 100. The company also buys a bond for 200 and sells that bond for 150. The separate `goodwill` ledger uses an account that the rule does not cover.

```haskell
{{#include ../../code/jcci-to-us-gaap.hs:ledger}}
```

> **Caution:** `convert` changes accounts, not accounting policies. For example, companies [amortize goodwill](https://www.asb-j.jp/jp/accounting_standards_system/details.html?topics_id=123) over 20 years or less under Japanese GAAP. Under US GAAP, public companies do not amortize goodwill and instead [test it for impairment](https://storage.fasb.org/ASU2017-04.pdf). Before you add an account with such a difference to the rule, adjust its amounts to US GAAP. `UsGaapTitles` has no account for goodwill, so a ledger with goodwill also needs your own account title type.

Save this program as `Main.hs`.

```haskell
{{#include ../../code/jcci-to-us-gaap.hs:program}}
```

From your Stack project directory, compile and run the program.

```bash
stack exec -- ghc -Wall -Werror Main.hs -o jcci-to-us-gaap
./jcci-to-us-gaap
```

Cash shows 750, which is 500 from `JcciGrade1.Cash` and 250 from `JcciGrade1.Deposits`. Cost of goods sold shows 360, which is the cost of 300 plus 60 of the depreciation. Operating expenses shows the other 40. The loss of 50 on the bond is a debit balance. The last line reports that the rule has no destination for `Goodwill`.

```text
{{#include ../../code/jcci-to-us-gaap.expected}}
```

Tested with exchangealgebra-0.8.1.3 on 2027-01-02.
