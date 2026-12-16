# P2 public export snapshots

Each `<Module>.txt` records the names in the `exports:` section of that
module's GHC interface. The generator expands grouped exports so the files
include values, types, constructors, record fields, class methods, associated
types, and names re-exported from another module. The generator removes GHC's
defining-module qualification: relocation can change the origin while the
importable name stays the same. The comparison checks the sorted set in
both directions: an added or removed name fails.
`counts.tsv` lists the pinned modules and the number of names in each
snapshot. In the core package, new exposed modules can be added without changing these snapshots;
the check still requires every pinned module to remain exposed.

From the repository root, build the library and refresh snapshots when an
intentional public API change has been reviewed:

```bash
stack build exchangealgebra
STACK_ARGS="--system-ghc --no-install-ghc" python3 tools/check-export-surface.py --update
```

`--update` rewrites only the modules pinned in `counts.tsv`. To add an exposed
module to the pinned set, use `--update --add <module>`, replacing `<module>`
with its full module name. Repeat `--add` to add multiple modules. To remove
a module from the pinned set, manually delete its fixture and its row in
`counts.tsv`.

Run the check after the build:

```bash
STACK_ARGS="--system-ghc --no-install-ghc" python3 tools/check-export-surface.py
```

`package.yaml` lists the exposed modules for hpack. The generator
reads the exposed modules from each generated Cabal file. A missing or
unexpected snapshot fails the check.

Every exposed simulation module requires a snapshot in `simulation/`, including
the empty root, analysis, and output. The private array helper has no public
snapshot. From the repository root, build and select the simulation package
to check or update its snapshots:

```bash
stack build exchangealgebra-simulation
STACK_ARGS="--system-ghc --no-install-ghc" python3 tools/check-export-surface.py --package exchangealgebra-simulation
```

`orphans.txt` records the source path and instance declaration in every
`-Worphans` warning from the library, tests, examples, and benchmarks in the
default build. The check permits removal or relocation of an existing orphan
and rejects increases in the count of each instance declaration.
Refresh it only after reviewing an intentional instance change:

```bash
STACK_ARGS="--system-ghc --no-install-ghc" python3 tools/check-orphans.py --update
```
