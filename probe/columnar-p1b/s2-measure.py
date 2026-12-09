"""Measure the builds on the same workloads and retain the raw process outputs."""
import argparse
import subprocess
from statistics import median
from pathlib import Path


def run(log, command):
    print(log.name, flush=True)
    with log.open("x") as output:
        subprocess.run(command, stdout=output, stderr=subprocess.STDOUT, check=True)


def median_times(paths):
    readings = []
    for path in paths:
        values = {}
        for line in path.read_text().splitlines():
            parts = line.split()
            if len(parts) == 2 and parts[0] in ("real", "user", "sys"):
                values[parts[0]] = float(parts[1])
            if (len(parts) == 5 and parts[0] == "term" and
                    parts[2] in ("query", "first_inventory", "repeat_inventory")):
                values[f"term{parts[1]}_{parts[2]}"] = int(parts[3]) / 1e9
        values["cpu"] = values["user"] + values["sys"]
        readings.append(values)
    keys = ["real", "cpu"] + [f"term{term}_{name}" for term in range(1, 5)
                              for name in ("query", "first_inventory", "repeat_inventory")]
    return {key: median(row[key] for row in readings) for key in keys}


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument("stage", choices=["owners", "timing"])
    parser.add_argument("baseline", type=Path, help="baseline bin directory")
    parser.add_argument("candidate", type=Path, help="candidate bin directory")
    parser.add_argument("output", type=Path, help="directory for new log files")
    parser.add_argument("--page", type=Path, help="optional page-index binary directory")
    args = parser.parse_args()
    args.output.mkdir(parents=True, exist_ok=True)
    versions = [("base", args.baseline), ("candidate", args.candidate)]
    if args.page:
        versions.insert(1, ("page", args.page))
    rts = ["+RTS", "-N1", "-T"]
    if args.stage == "owners":
        for label, directory in versions:
            binary = directory / "unboxed-owners-Model"
            run(args.output / f"{label}-model.log", [binary, "10000", "--owners", *rts])
            for rows in [100_000, 1_000_000]:
                for values in [rows, rows // 4, 100]:
                    run(args.output / f"{label}-{rows}-{values}.log",
                        [binary, "--index-owners", str(rows), str(values), *rts])
    else:
        for repetition in range(1, 4):
            for label, directory in versions:
                run(args.output / f"{label}-time-{repetition}.log",
                    ["/usr/bin/time", "-p", directory / "unboxed-Model",
                     "10000", "--index-time", *rts])
            versions = versions[1:] + versions[:1]
        for label, _ in versions:
            paths = [args.output / f"{label}-time-{i}.log" for i in range(1, 4)]
            for key, seconds in median_times(paths).items():
                print(f"{label} {key} {seconds:.9f} s")


if __name__ == "__main__":
    main()
