from pathlib import Path
import subprocess
import sys

from run import CASES
from tables import ALL_TERMS, CLOSING_INTERVALS, model_closing_split, model_metrics

probe = Path(__file__).resolve().parent
out = probe / "build" / "smoke-100"
out.mkdir(parents=True, exist_ok=True)
conditions = [("plain", []), ("shared", ["--shared-columns"]),
              ("bulk-shared", ["--bulk-query", "--shared-columns"])]
reference = {}
variants = ["dev", "boxed", "unboxed"]
closing_cases = [case for case in CASES.values() if "--closing-split" in case.arguments]
for variant in variants:
    def run(name, args, rts=()):
        cmd = [str(probe / "bin" / f"{variant}-{name}"), *args, "+RTS", "-N1", "-T", *rts]
        return subprocess.run(cmd, check=True, capture_output=True, timeout=295).stdout

    def verify(key, data):
        if variant == "dev":
            reference[key] = data
        elif reference[key] != data:
            raise ValueError(f"{variant} {key} differs from dev")

    with (out / f"{variant}.tsv").open("wb") as combined:
        for key, flags in conditions:
            data = run("Model", ["100", "--digest", *flags])
            (out / f"{variant}-{key}.digest").write_bytes(data)
            rows = [row.split() for row in data.splitlines()]
            if len(rows) != 4 or any(len(row) != 6 or row[0] != b"digest" for row in rows):
                raise ValueError(f"unexpected digest in {variant}/{key}")
            verify(key, [row[:-1] for row in rows])
            combined.write(run("Model", ["100", "--observe", *flags]))
        data = run("FixedPriceIO", ["--digest"])
        (out / f"{variant}-fixed.digest").write_bytes(data)
        if len(data.splitlines()) != 8:
            raise ValueError("missing fixed-price terms")
        verify("fixed", data)
        combined.write(run("FixedPriceIO", ["--observe"]))
    print(f"PASS {variant}: 3 sparse scenarios x 4 terms, 2 fixed-price scenarios x 4 terms", flush=True)

    largest_difference = 0
    for case in closing_cases:
        flags = case.arguments[1:]
        ordinary_flags = [flag for flag in flags if flag != "--closing-split"]
        ordinary = run("Model", ["100", *ordinary_flags], case.rts).decode()
        split = run("Model", ["100", *flags], case.rts).decode()
        model_closing_split(split, 100)
        ordinary_terms = model_metrics(ordinary, 100, ALL_TERMS)
        split_terms = model_metrics(split, 100, ALL_TERMS)
        for term in ALL_TERMS:
            baseline = ordinary_terms[term]["closing_alloc"]
            observed = sum(split_terms[term][f"{stage}_alloc"] for stage in CLOSING_INTERVALS)
            difference = abs(observed - baseline)
            if baseline <= 0 or 100 * difference > baseline:
                raise ValueError(f"{variant}/100 {flags} {case.rts} term {term}: "
                                 f"split closing {observed} B differs from {baseline} B by >1%")
            largest_difference = max(largest_difference, 100 * difference / baseline)
    print(f"PASS {variant}: {len(closing_cases)} split closing scenarios x 4 terms within 1% "
          f"(largest difference {largest_difference:.4f}%)", flush=True)
subprocess.run([sys.executable, "-B", str(probe / "compare_observations.py"), str(out)], check=True)
