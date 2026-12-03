#!/usr/bin/env python3
"""Compare model observation records. Raw Binary hashes may differ by entry order."""

import argparse
import json
import subprocess
import sys
from pathlib import Path

VARIANTS = ("dev", "boxed", "unboxed")
SCENARIOS = ("sparse/none", "sparse/shared-columns", "fixed/default-prod", "fixed/plus-prod")
ALGEBRA_FIELDS = {
    "toList", "foldEntries", "binary-hash", "binary-entries", "show-hash", "norm"
}


def capture(directory, binaries):
    directory.mkdir(parents=True, exist_ok=True)
    for variant in VARIANTS:
        model = binaries / f"{variant}-Model"
        fixed = binaries / f"{variant}-FixedPriceIO"
        with (directory / f"{variant}.tsv").open("w", encoding="utf-8") as output:
            for command in (
                [model, "50", "--observe"],
                [model, "50", "--observe", "--shared-columns"],
                [fixed],
            ):
                subprocess.run(command, stdout=output, check=True)


def load_records(path):
    records = {}
    with path.open(encoding="utf-8") as source:
        for line_number, line in enumerate(source, start=1):
            location, field, value = line.rstrip("\n").split("\t", maxsplit=2)
            fields = records.setdefault(location, {})
            if field in fields:
                raise ValueError(f"{path}:{line_number}: duplicate field {location}/{field}")
            fields[field] = value
    for scenario in SCENARIOS:
        for term in range(1, 5):
            location = f"{scenario}/{term}"
            if "query" not in records.get(location, {}):
                raise ValueError(f"{path}: missing query for {location}")
            for result in ("ledger", "transfer"):
                journal_location = f"{location}/{result}"
                journal = records.get(journal_location, {})
                if set(journal) != {"notes", "norm"}:
                    raise ValueError(f"{path}: incomplete {result} for {location}")
                notes = json.loads(journal["notes"])
                expected_notes = {f"{journal_location}/note/{note}" for note in notes}
                prefix = f"{journal_location}/note/"
                actual_notes = {key for key in records if key.startswith(prefix)}
                if len(expected_notes) != len(notes) or expected_notes != actual_notes:
                    raise ValueError(f"{path}: note coverage differs for {journal_location}")
            for result in ("closing", "carry"):
                if set(records.get(f"{location}/{result}", {})) != ALGEBRA_FIELDS:
                    raise ValueError(f"{path}: incomplete {result} for {location}")
    for location, fields in records.items():
        if "/note/" in location and set(fields) != ALGEBRA_FIELDS:
            raise ValueError(f"{path}: incomplete note for {location}")
    return records


def compare(reference, candidate, variant):
    differences = []
    raw_order_differences = []
    for location in sorted(reference.keys() | candidate.keys()):
        if location not in reference or location not in candidate:
            differences.append(f"{location}: missing in one variant")
            continue
        expected, observed = reference[location], candidate[location]
        for field in sorted(expected.keys() | observed.keys()):
            if expected.get(field) == observed.get(field):
                continue
            if (
                field == "binary-hash"
                and field in expected and field in observed
                and expected["binary-entries"] == observed["binary-entries"]
            ):
                raw_order_differences.append(location)
            else:
                differences.append(f"{location}/{field}: different")
    status = "PASS" if not differences else "FAIL"
    print(f"{status} dev vs {variant}: {len(reference)} observation locations, "
          f"{len(raw_order_differences)} Binary entry-order differences, "
          f"{len(differences)} unexpected differences")
    for difference in differences:
        print(f"  {difference}")
    return not differences


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("directory", type=Path,
                        help="directory containing dev.tsv, boxed.tsv, unboxed.tsv")
    parser.add_argument("--capture", type=Path, metavar="BINARIES",
                        help="run the models from this directory before comparing")
    arguments = parser.parse_args()

    try:
        if arguments.capture is not None:
            capture(arguments.directory, arguments.capture.resolve())
        records = {v: load_records(arguments.directory / f"{v}.tsv") for v in VARIANTS}
        results = [compare(records["dev"], records[v], v) for v in VARIANTS[1:]]
    except (OSError, ValueError, subprocess.CalledProcessError) as error:
        print(error, file=sys.stderr)
        return 1
    return 0 if all(results) else 1


if __name__ == "__main__":
    sys.exit(main())
