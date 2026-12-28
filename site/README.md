# Maintain the ExchangeAlgebra manual

Use these steps from the repository root after a new release of `exchangealgebra`
or `exchangealgebra-simulation` is available on Hackage. You need Bash, Python
3.10 or later, Stack, GNU gettext, mdBook 0.5.4, and mdbook-i18n-helpers 0.4.0.
Stack uses the manual's Stackage snapshot and the default build flags for both
Hackage packages. It may download dependencies on the first run.

## Switch to a published release

1. Run `python3 site/check-drift.py` before changing either version file. Use a
   checkout that contains the changes you want to review. The Markdown report
   lists affected chapters, removed or changed API entries, and example failures
   or warnings. Read the compiler diagnostics and output diffs in
   `site/book/drift/`. The command returns zero when it generates the report,
   even if the report lists issues.
2. Update the affected English and Japanese chapters and their example programs
   and expected outputs. If you change the English prose, update the matching
   Japanese messages using the gettext commands at the top of `site/build.sh`.
3. Run `python3 site/set-library-version.py <version> [--simulation <simulation-version>] [--date <yyyy-mm-dd>]`.
   Give the four-part Hackage version of `exchangealgebra` as `<version>`. To
   switch only `exchangealgebra-simulation`, use the current `<version>` and
   pass the new four-part version with `--simulation`. Omit `--simulation` to
   keep the current simulation version. Use the date of the example
   verification, or omit `--date` to use today's date. The script updates the
   selected version files and the standard version mentions in the Introduction,
   Installation, Stack `extra-deps`, dependency constraints, example setup and
   version statements, and verification notes. This includes their messages in
   `site/po/ja.po`. It preserves other version mentions and prints the locations
   that name older releases for review against the new release. Verify
   descriptions of current behavior against the new release and update their
   version references, while retaining historical references such as the
   releases that introduced or removed a feature.
4. Run `bash site/check-code.sh --update-api-map`. After every program compiles
   and its output matches, the command rewrites `site/api-map.tsv`. Run
   `bash site/check-code.sh` to verify that another generation produces the
   same table.
5. Run `msgfmt --check -o /dev/null site/po/ja.po` and `bash site/build.sh`.
   The build checks the translation catalog against the English source,
   reports Japanese messages that still copy the English text, and checks
   links and math in both HTML books. The English and Japanese titles
   include the selected `exchangealgebra` version. Review the updated sources,
   catalog, version files, and API map together.

The version check requires every `exchangealgebra-simulation` version to match
`site/simulation-version`. Standard instructions must match
`site/library-version`. Other `exchangealgebra` mentions must name a release
listed in `ChangeLog.md` at or below that version. If a program check fails,
correct the program or its expected output and rerun the check. To undo a
release switch, restore both version files, chapter sources, catalog, and API
map from the same previous revision.

## Chapter structure

Declare and explain the running withdrawal example in [Record a withdrawal](src/usage/withdrawal.md), then show each later chapter's changes and fold the shared declarations into `<details>`.

## Version and API files

Manual programs can import modules from `base`, `exchangealgebra`, and `time`.
Programs that import `ExchangeAlgebra.Simulation` or one of its submodules
can also use `exchangealgebra-simulation`, `binary`, `containers`, `deepseq`,
and `random`.

| File | Role |
|---|---|
| `site/library-version` | Selects the `exchangealgebra` release for both books and the example checker. |
| `site/simulation-version` | Selects the `exchangealgebra-simulation` release for the example checker. |
| `site/manual_version.py` | Checks standard instructions and release-specific mentions in chapter Markdown and `po/ja.po`. |
| `site/set-library-version.py` | Updates standard version instructions and test dates and lists older release mentions for review. |
| `site/check-code.sh`, `site/check-code.py` | Compile and run the programs against both Hackage releases and generate or verify the API map. |
| `site/manual_examples.py` | Generates a Stack project under `site/book/hackage/` for each pair of versions and shares program compilation and chapter lookup with the drift check. |
| `site/api-map.tsv` | Records the chapter path, source (`program` or `reference`), import module when known, and identifier. Program rows come from GHC's minimal imports and chapter includes. For `T(..)` imports, the checker identifies the members used in the renamed program. Reference rows come from the first column of each Reference table. |
| `site/check-drift.py` | Compares the exposed modules and GHCi signatures of both Hackage packages with those of the local packages, then compiles and runs each example against the root Stack project. |
| `site/build.sh` | Validates the version literals and builds both localized HTML books. |
