# Bookkeeping and simulation examples

The bookkeeping exercises cover journals, statements, and audit trails.
`fixed-price-io` uses the fixed-price input-output template in
`exchangealgebra-simulation` to compare two production plans.

See the [example catalog](../README.md#example-catalog) for the executable list.
For the version used in the SICE paper, see
[Versions that build each example](../README.md#versions-that-build-each-example).

## Run

From the repository root, [create the output directories](../README.md#output-directories-must-exist-before-running).
The root Stack configuration enables `split-network`, which builds the simulation.
Install [uv](../README.md#requirements) to plot the CSV files with Python.

```bash
stack build exchangealgebra-examples
stack exec -- ebex1
stack exec -- fixed-price-io
```

## Compare the production plans

Each of six firms starts with 20 units of its own product. At the start of each
term, it buys any missing inputs from other firms at one yen per unit.
It then produces 10 units in `default-prod` or 12 in `plus-prod`, even if it
lacks materials. The firm buys those missing inputs at the start of the next
term. It takes its own inputs from its product stock.

Both production plans use seed 2025 and the same table of input coefficients.
In `examples/basic/result/csv/fixedPriceIO/io.csv`, each row identifies an
input good and each column identifies a producer. The coefficients in a
column sum to 0.4, including the firm's own input.

The `default-prod` and `plus-prod` directories next to `io.csv` each contain
two files for terms 1 through 100.
The `Time` column precedes the six firms in numerical order.

- `stock.csv` gives the closing quantity of each firm's own product.
- `profit.csv` gives each firm's sales minus purchases in yen for that term.
  All firms report zero in term 1 because purchases precede production.

[Python visualization](../README.md#python-visualization) describes the plots and
how to regenerate them from the CSV files.
