"""Run the three HashLookup binaries serially and emit one CSV row per process."""

import argparse
import csv
import re
import subprocess
import sys

INPUTS = ("uniform", "stride-64", "stride-4096", "stride", "stride-65536",
          "stride-3", "stride-1000003", "high16")
SIZES = (100_000, 1_000_000, 10_000_000)
METRICS = re.compile(r"used=(\d+) mean=([\d.]+) max=(\d+) first=([\d.]+) ms warm=([\d.]+)")


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("base")
    parser.add_argument("multiplier")
    parser.add_argument("candidate")
    parser.add_argument("--rounds", type=int, default=3)
    args = parser.parse_args()
    versions = (("base", args.base), ("multiplier", args.multiplier), ("candidate", args.candidate))
    writer = csv.writer(sys.stdout)
    writer.writerow(("round", "n", "input", "version", "used", "mean", "max", "first_ms", "warm_ns"))
    for trial in range(args.rounds):
        for size in SIZES:
            for i, name in enumerate(INPUTS):
                start = (trial + i) % len(versions)
                for version, binary in versions[start:] + versions[:start]:
                    result = subprocess.check_output(
                        [binary, name, str(size), "+RTS", "-N1", "-T"], text=True)
                    metrics = METRICS.search(result)
                    if not metrics:
                        raise ValueError(f"missing measurements for {version}: {result}")
                    writer.writerow((trial + 1, size, name, version, *metrics.groups()))
                    sys.stdout.flush()


if __name__ == "__main__":
    main()
