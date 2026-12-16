# Ripple analysis fixture

The `ripple-analysis.tsv` fixture records the first-term matrix calculations
from the ripple example at develop revision
`2a83fe178d47a1024e0e566794f39533a12b4c20`. The example has moved to the
comp-econ-asabm research repository; its pre-move source is preserved in tag
[archive/research-examples-pre-p4](https://github.com/yakagika/ExchangeAlgebra/tree/archive/research-examples-pre-p4/examples).
The test reproduces the
example's seed 42, in-house ratio 0.4, ten entities, and nine producing
industries. It keeps the original matrix size. The copied calculation covers
the generated input coefficients, `leontiefInverse`, and `rippleEffect` for
industry 9. It does not run the classic simulation engine. Each of the 243
numeric rows contains the matrix coordinate, the hexadecimal bits of the
`Double`, and its `show` output.

The current `fixed-price-io` example compares two production plans for six
firms. The `contract-economy-spill` example restores the accounting and contract
journals and checks them against a `KeepAll` run. Neither produces this matrix
fixture.

After an intentional baseline change, regenerate `ripple-analysis.tsv` from the
repository root:

```bash
EA_REGEN_GOLDEN=1 stack test exchangealgebra-simulation:test:simulation-network
```

Run `stack test exchangealgebra-simulation:test:simulation-network` to compare
the output with the committed fixture. The test checks the 243 numeric rows and compares
the complete file. The fixture is included in the package source archive by
the `extra-source-files` entry in `package.yaml`.
