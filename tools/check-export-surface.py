#!/usr/bin/env python3
"""Compare a package's GHC interface exports with its public module snapshots."""

import argparse
import difflib
import os
import pathlib
import re
import shutil
import shlex
import subprocess
import sys


ROOT = pathlib.Path(__file__).resolve().parent.parent
FIXTURES = ROOT / "test/fixtures/export-surface-p2"
CORE = "exchangealgebra"
SIMULATION = "exchangealgebra-simulation"
VISUAL_MODULE = "ExchangeAlgebra.Simulate.Visualize"


def exposed_modules(package, package_dir):
    cabal = (package_dir / f"{package}.cabal").read_text()
    block = re.search(
        r"(?ms)^library\n  exposed-modules:\n(.*?)(?=^  [a-z-]+:|^  other-modules:)",
        cabal,
    )
    if not block:
        raise RuntimeError(f"Cannot read the library exposed-modules from {package}.cabal")
    modules = re.findall(r"^      (ExchangeAlgebra(?:\.[A-Za-z0-9_]+)*)$", block.group(1), re.M)
    visual_exposed = re.search(
        r"(?m)^  if flag\(visualize\)\n    exposed-modules:\n"
        r"        ExchangeAlgebra\.Simulate\.Visualize$", cabal)
    if package == CORE and visual_exposed and os.environ.get("EA_VISUALIZE", "1") != "0":
        modules.append(VISUAL_MODULE)
    return modules


COMPILER_VERSION = None


def interface_paths(package_dir, module):
    # A checkout keeps one dist directory per platform and GHC that built it
    # (stack.yaml and stack-ghc98.yaml share .stack-work). `ghc --show-iface`
    # reads only interfaces of its own version, so take the directory of the
    # compiler in use; before it is known, take the newest interface.
    version_glob = f"ghc-{COMPILER_VERSION}" if COMPILER_VERSION else "ghc-*"
    return list((package_dir / ".stack-work/dist").glob(
        f"*/{version_glob}/build/{module.replace('.', '/')}.hi"
    ))


def interface_path(package_dir, module):
    matches = interface_paths(package_dir, module)
    if not matches:
        version = f"GHC {COMPILER_VERSION}" if COMPILER_VERSION else "GHC"
        raise RuntimeError(f"Expected a {version} interface for {module} in {package_dir}, found none")
    return max(matches, key=lambda path: path.stat().st_mtime)


def export_names(package_dir, module):
    result = subprocess.run(
        [COMPILER, "--show-iface", str(interface_path(package_dir, module))],
        check=True, capture_output=True, text=True,
    )
    match = re.search(r"(?ms)^exports:\n(.*?)(?=^[^ \n][^\n]*:\s|^direct module dependencies:)",
                      result.stdout)
    if not match:
        raise RuntimeError(f"Cannot find exports section for {module}")
    entries = []
    for line in match.group(1).splitlines():
        if not line.startswith("  "):
            break
        # A long GHC export entry continues at an indentation greater than two.
        if line.startswith("    ") and entries:
            entries[-1] += " " + line.strip()
        else:
            entries.append(line.strip())
    names = set()
    def public_name(name):
        # GHC prints the defining module for re-exports. Relocation changes
        # that origin without changing the name clients import here.
        return re.sub(r"^(?:[A-Z][A-Za-z0-9_]*\.)+", "", name)

    for entry in entries:
        head, brace, members = entry.partition("{")
        if head:
            names.add(public_name(head))
        if brace:
            if not members.endswith("}"):
                raise RuntimeError(f"Unclosed export entry in {module}: {entry}")
            names.update(public_name(member) for member in members[:-1].split())
    return sorted(names)


def main():
    parser = argparse.ArgumentParser(description=__doc__)
    parser.add_argument(
        "--package", choices=(CORE, SIMULATION), default=CORE,
        help="Package whose exposed modules and interfaces are checked (default: %(default)s)")
    parser.add_argument(
        "--update", action="store_true", help="Rewrite the fixtures of the pinned modules")
    parser.add_argument(
        "--add", action="append", default=[], metavar="MODULE",
        help="Add an exposed module to the pinned fixtures (requires --update)")
    parser.add_argument(
        "--direct-ghc", action="store_true", help="Use ghc on PATH inside Stack tests")
    parser.add_argument(
        "--suite", action="store_true", help="Skip visualize when its interface is absent")
    args = parser.parse_args()
    core_package = args.package == CORE
    package_dir = ROOT if core_package else ROOT / SIMULATION
    fixtures_dir = FIXTURES if core_package else FIXTURES / "simulation"
    visual_disabled = core_package and os.environ.get("EA_VISUALIZE", "1") == "0"
    if args.add and not args.update:
        parser.error("--add requires --update")
    if args.update and visual_disabled:
        raise RuntimeError("Refresh export fixtures with visualization enabled")
    global COMPILER
    if args.direct_ghc:
        COMPILER = shutil.which("ghc")
        if not COMPILER:
            module = "ExchangeAlgebra" if core_package else "ExchangeAlgebra.Simulation"
            iface = interface_path(package_dir, module)
            version_dir = next(part for part in iface.parts if part.startswith("ghc-"))
            candidates = list((pathlib.Path.home() / ".stack/programs").glob(
                f"*/{version_dir}/bin/ghc"))
            if len(candidates) != 1:
                raise RuntimeError("Cannot locate the GHC used for the interface files")
            COMPILER = str(candidates[0])
    else:
        COMPILER = subprocess.run(
            ["stack", *STACK_ARGS, "--stack-yaml", str(ROOT / "stack.yaml"),
             "path", "--compiler-exe"],
            check=True, capture_output=True, text=True,
        ).stdout.strip()
    global COMPILER_VERSION
    COMPILER_VERSION = subprocess.run(
        [COMPILER, "--numeric-version"], check=True, capture_output=True, text=True,
    ).stdout.strip()
    exposed = set(exposed_modules(args.package, package_dir))
    if args.suite and core_package and VISUAL_MODULE in exposed:
        if not interface_paths(package_dir, VISUAL_MODULE):
            exposed.remove(VISUAL_MODULE)
            visual_disabled = True
    baseline = fixtures_dir / "counts.tsv"
    if not baseline.exists():
        raise RuntimeError(f"Missing module inventory: {baseline}")
    inventory = dict(line.split("\t", 1) for line in
                     baseline.read_text().splitlines()[1:])
    pinned = set(inventory)
    fixtures = {path.stem for path in fixtures_dir.glob("ExchangeAlgebra*.txt")}
    if pinned != fixtures:
        raise RuntimeError("The module inventory and export fixtures differ")
    # Core pins a historical subset. The simulation inventory starts with
    # the complete package and must also catch missing snapshots.
    if not core_package:
        missing = exposed - pinned - (set(args.add) if args.update else set())
        if missing:
            raise RuntimeError(f"Missing simulation export snapshots: {sorted(missing)}")
    if args.update:
        absent = pinned - exposed
        if absent:
            raise RuntimeError(
                f"Previously exposed modules are missing: {sorted(absent)}. "
                "For an intentional removal, manually delete the fixture and its counts.tsv row.")
        unknown = set(args.add) - exposed
        if unknown:
            raise RuntimeError(f"Cannot add modules that are not exposed: {sorted(unknown)}")
        pinned.update(args.add)
        modules = list(inventory) + sorted(pinned - set(inventory))
    else:
        for module, expected_count in inventory.items():
            actual_count = len((fixtures_dir / f"{module}.txt").read_text().splitlines())
            if actual_count != int(expected_count):
                raise RuntimeError(f"The module inventory count differs for {module}")
        optional = {VISUAL_MODULE} if visual_disabled else set()
        absent = pinned - exposed - optional
        if absent:
            raise RuntimeError(f"Previously exposed modules are missing: {sorted(absent)}")
        pinned.difference_update(optional)
        modules = sorted(pinned)
    failed = False
    counts = []
    fixtures_dir.mkdir(parents=True, exist_ok=True)
    for module in modules:
        current = [name + "\n" for name in export_names(package_dir, module)]
        fixture = fixtures_dir / f"{module}.txt"
        if args.update:
            fixture.write_text("".join(current))
        else:
            expected = fixture.read_text().splitlines(keepends=True) if fixture.exists() else []
            if current != expected:
                failed = True
                sys.stdout.writelines(difflib.unified_diff(
                    expected, current, fromfile=str(fixture), tofile=module + " current"))
        print(f"{module}: {len(current)} names")
        counts.append((module, len(current)))
    if args.update:
        baseline.write_text(
            "module\tnames\n" + "".join(
                f"{module}\t{count}\n" for module, count in counts))
    return int(failed)


if __name__ == "__main__":
    STACK_ARGS = shlex.split(os.environ.get("STACK_ARGS", ""))
    sys.exit(main())
