#!/usr/bin/env python3
"""Compare the complete results of simulation-gc-bits across RTS settings."""

import itertools
import os
from pathlib import Path
import shlex
import subprocess
import sys
import tempfile
import time


ROOT = Path(__file__).resolve().parent.parent
PACKAGE = ROOT / "exchangealgebra-simulation"
SUITE = "simulation-gc-bits"
TIMEOUT = 60


def read_cases(path):
    cases = {}
    for line in path.read_bytes().splitlines():
        name, separator, payload = line.partition(b" ")
        if not name or not separator or not payload or name in cases:
            raise ValueError(f"invalid or duplicate case {name!r}")
        try:
            cases[name] = bytes.fromhex(payload.decode("ascii"))
        except ValueError as error:
            raise ValueError(f"invalid hex payload in case {name!r}") from error
        if not cases[name]:
            raise ValueError(f"empty payload in case {name!r}")
    return cases


def difference(reference, actual):
    """Return the first difference, with one-based offsets into case payloads."""
    if not actual:
        return "empty output"
    for name, expected in reference.items():
        label = name.decode("ascii", errors="backslashreplace")
        if name not in actual:
            return f"missing case {label} (expected {len(reference)} cases, got {len(actual)})"
        observed = actual[name]
        if observed != expected:
            position = next(
                (index for index, (left, right) in enumerate(zip(expected, observed), 1)
                 if left != right),
                min(len(expected), len(observed)) + 1,
            )
            return f"case {label}, byte {position}"
    if len(actual) != len(reference):
        name = next(name for name in actual if name not in reference)
        label = name.decode("ascii", errors="backslashreplace")
        return f"unexpected case {label} (expected {len(reference)} cases, got {len(actual)})"
    return None


def verify_comparison():
    reference = {b"first": b"abc", b"second": b"def"}
    changed = reference.copy()
    changed[b"first"] = b"axc"
    if (
        difference(reference, reference) is not None
        or difference(reference, changed) != "case first, byte 2"
        or difference(reference, {b"first": b"abc"}) != "missing case second (expected 2 cases, got 1)"
        or difference(reference, {}) != "empty output"
    ):
        raise ValueError("comparison self-check failed")


def find_executable():
    stack = ["stack", *shlex.split(os.environ.get("STACK_ARGS", ""))]
    dist_dir = subprocess.check_output(
        [*stack, "path", "--dist-dir"], cwd=ROOT, text=True, timeout=TIMEOUT,
    ).strip()
    executable = PACKAGE / dist_dir / "build" / SUITE / SUITE
    if not executable.is_file():
        build = [*stack, "build", f"exchangealgebra-simulation:test:{SUITE}", "--fast", "--no-run-tests"]
        raise ValueError(f"{executable} is missing. Build from the repository root with {shlex.join(build)}")
    return executable


def main():
    try:
        verify_comparison()
        executable = find_executable()
    except (OSError, ValueError, subprocess.SubprocessError) as error:
        print(f"GC invariance: {error}", file=sys.stderr)
        return 1

    settings = list(itertools.product(("", "-A256k", "-A256m", "--nonmoving-gc"), ("-N1", "-N4")))
    started = time.monotonic()
    reference = None
    with tempfile.TemporaryDirectory() as directory:
        path = Path(directory) / "results"
        for gc, capabilities in settings:
            label = f"{gc or 'default GC'} {capabilities}"
            flags = [gc, capabilities] if gc else [capabilities]
            try:
                path.unlink(missing_ok=True)
                subprocess.run(
                    [executable, path, "+RTS", *flags, "-RTS"],
                    cwd=ROOT, check=True, timeout=TIMEOUT,
                )
                cases = read_cases(path)
                if reference is None:
                    if not cases:
                        raise ValueError("empty output")
                    reference = cases
                else:
                    mismatch = difference(reference, cases)
                    if mismatch is not None:
                        raise ValueError(mismatch)
            except (OSError, ValueError, subprocess.SubprocessError) as error:
                print(f"GC invariance: {label}: {error}", file=sys.stderr)
                return 1

    print(f"GC invariance: {len(settings)} settings, {len(reference)} cases, {time.monotonic() - started:.2f}s")
    return 0


if __name__ == "__main__":
    sys.exit(main())
