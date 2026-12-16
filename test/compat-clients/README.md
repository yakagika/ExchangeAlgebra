# P2 external compatibility clients

Run the clients after building the core and simulation libraries from the repository root:

```bash
STACK_ARGS="--system-ghc --no-install-ghc" bash test/compat-clients/check.sh
```

`OldPath.hs` checks umbrella imports, operator fixities, a class method call,
a constructor pattern, and the `BasePart` associated type. `NewPath.hs` uses
the defining modules. `MixedPath.hs` combines umbrella imports with the defining
modules for accounting and journals. Only `NetworkPath.hs` needs
`exchangealgebra-simulation`. It checks network, optimization, analysis,
and output imports.
Set `EA_CORE_ONLY=1` to skip that client when testing the core package alone.

`CompatInstance.hs` defines two client-owned base types. One uses the
`ExBaseClass` defaults, and the other overrides `whatDiv` and `isContra`.
The check fixes the observed debit and credit totals, balance, and `diffRL`
results for both `Alg` and `Journal`. The surface test suite runs these
assertions, and this script also builds and runs them as an installed-package
client with source lookup disabled.
