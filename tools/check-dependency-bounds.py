#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = ["pyyaml"]
# ///
"""Check Hackage dependency ranges and Stackage LTS updates.

Read the package.yaml files listed by stack.yaml and compare each declared
range with Hackage's normal releases. Compare stack.yaml and stack-ghc98.yaml
with the latest snapshot in their LTS series, and stack.yaml with the latest
LTS across all series.

Exit status:
  0  No newer out-of-range dependency release or newer LTS.
  1  At least one newer out-of-range dependency release or newer LTS.
  2  An input or response could not be read or interpreted.

A range with no matching normal release is reported as a separate finding.
"""

from __future__ import annotations

import argparse
import http.client
import json
import operator
import re
import sys
from collections.abc import Callable, Iterator
from dataclasses import dataclass, field
from pathlib import Path
from urllib.request import Request, urlopen

import yaml

Version = tuple[int, ...]
Matches = Callable[[Version], bool]

NAME = r"[A-Za-z0-9]+(?:-[A-Za-z0-9]+)*"
DEPENDENCY_NAME = re.compile(rf"{NAME}(?::{NAME})?")
VERSION = r"[0-9]+(?:\.[0-9]+)*"
RANGE_TOKEN = re.compile(rf"\^>=|>=|<=|==|&&|\|\||{VERSION}(?:\.\*)?|\S")
LTS = re.compile(r"lts-([0-9]+)\.([0-9]+)")
COMPARISONS = {
    ">=": operator.ge, ">": operator.gt, "<=": operator.le, "<": operator.lt, "==": operator.eq,
}


@dataclass
class Dependency:
    range_text: str
    matches: Matches | None
    locations: set[str] = field(default_factory=set)


def parse_version(value: object) -> Version:
    if not isinstance(value, str) or not re.fullmatch(VERSION, value):
        raise ValueError(f"invalid version {value!r}")
    return tuple(map(int, value.split(".")))


def parse_range(tokens: tuple[str, ...]) -> Matches:
    """Parse comparisons, then conjunctions, then disjunctions."""
    stream = iter(tokens)
    token = next(stream, None)

    def take() -> str | None:
        nonlocal token
        current, token = token, next(stream, None)
        return current

    def comparison() -> Matches:
        op = take()
        if op == "(":
            result = disjunction()
            if take() != ")":
                raise ValueError("expected ')'")
            return result
        if op not in COMPARISONS and op != "^>=":
            raise ValueError(f"expected a comparison, found {op!r}")
        value = take()
        if op == "==" and value is not None and value.endswith(".*"):
            prefix = parse_version(value[:-2])
            return lambda version: version[:len(prefix)] == prefix
        bound = parse_version(value)
        if op == "^>=":
            upper = (bound[0], bound[1] + 1 if len(bound) > 1 else 1)
            return lambda version: bound <= version < upper
        compare = COMPARISONS[op]
        return lambda version: compare(version, bound)

    def conjunction() -> Matches:
        terms = [comparison()]
        while token == "&&":
            take()
            terms.append(comparison())
        return lambda version: all(term(version) for term in terms)

    def disjunction() -> Matches:
        terms = [conjunction()]
        while token == "||":
            take()
            terms.append(conjunction())
        return lambda version: any(term(version) for term in terms)

    result = disjunction()
    if token is not None:
        raise ValueError(f"unexpected token {token!r}")
    return result


def read_yaml(path: Path) -> dict:
    try:
        value = yaml.safe_load(path.read_text(encoding="utf-8"))
        if not isinstance(value, dict):
            raise ValueError("expected a YAML mapping")
        return value
    except (OSError, ValueError, yaml.YAMLError) as error:
        raise ValueError(f"{path}: {error}") from error


def dependency_fields(node: object, location: str) -> Iterator[tuple[str, object]]:
    if isinstance(node, dict):
        for key, value in node.items():
            if key == "dependencies":
                yield location, value
            else:
                yield from dependency_fields(value, f"{location}/{key}")
    elif isinstance(node, list):
        for index, value in enumerate(node, 1):
            yield from dependency_fields(value, f"{location}[{index}]")


def dependency_entries(value: object) -> Iterator[tuple[str, str]]:
    def entry(name: object, version: object) -> tuple[str, str]:
        if not isinstance(name, str) or not DEPENDENCY_NAME.fullmatch(name):
            raise ValueError(f"invalid dependency name {name!r}")
        if version is not None and not isinstance(version, str):
            raise ValueError(f"expected a version range string, found {version!r}")
        return name, version.strip() if version else ""

    if isinstance(value, dict):
        for name, spec in value.items():
            if isinstance(spec, dict):
                if spec.keys() - {"version", "mixin"}:
                    raise ValueError(f"unsupported dependency {name!r}: {spec!r}")
                spec = spec.get("version")
            yield entry(name, spec)
    elif isinstance(value, list):
        for item in value:
            if isinstance(item, str):
                match = DEPENDENCY_NAME.match(item.strip())
                if match:
                    yield entry(match[0], item.strip()[match.end():])
                    continue
            elif isinstance(item, dict) and "name" in item:
                if not item.keys() - {"name", "version", "mixin"}:
                    yield entry(item["name"], item.get("version"))
                    continue
            raise ValueError(f"unsupported dependency {item!r}")
    else:
        raise ValueError(f"unsupported dependencies value {value!r}")


def read_dependencies(root: Path, stack: dict) -> dict[tuple[str, tuple[str, ...]], Dependency]:
    paths = stack.get("packages")
    if not isinstance(paths, list):
        raise ValueError(f"{root / 'stack.yaml'}: expected a packages list, found {paths!r}")
    packages = {}
    local_names = set()
    for directory in paths:
        if not isinstance(directory, str) or not directory:
            raise ValueError(
                f"{root / 'stack.yaml'}: expected a local package path, found {directory!r}"
            )
        path = Path(directory) / "package.yaml"
        package = read_yaml(root / path)
        name = package.get("name")
        if not isinstance(name, str) or not re.fullmatch(NAME, name):
            raise ValueError(f"{root / path}: invalid package name {name!r}")
        local_names.add(name)
        packages[path] = package

    dependencies = {}
    for path, package in packages.items():
        internal = package.get("internal-libraries", {})
        if not isinstance(internal, dict):
            raise ValueError(f"{root / path}: invalid internal-libraries value {internal!r}")
        for location, value in dependency_fields(package, path.as_posix()):
            try:
                for name, range_text in dependency_entries(value):
                    package_name = name.partition(":")[0]
                    tokens = tuple(RANGE_TOKEN.findall(range_text))
                    try:
                        matches = parse_range(tokens) if tokens else None
                    except ValueError as error:
                        raise ValueError(
                            f"{name}: unsupported range {range_text!r}: {error}"
                        ) from error
                    if package_name in local_names or name in internal:
                        continue
                    key = package_name, tokens
                    if key not in dependencies:
                        dependencies[key] = Dependency(" ".join(range_text.split()), matches)
                    dependencies[key].locations.add(location)
            except ValueError as error:
                raise ValueError(f"{location}: {error}") from error
    return dependencies


def read_response(responses: Path | None, name: str, url: str) -> object:
    try:
        if responses is not None:
            return json.loads((responses / f"{name}.json").read_bytes())
        request = Request(url, headers={
            "Accept": "application/json", "User-Agent": "dependency-bounds-checker",
        })
        with urlopen(request, timeout=10) as response:
            return json.load(response)
    except (OSError, ValueError, http.client.HTTPException) as error:
        raise ValueError(f"{name}: {error}") from error


def normal_versions(responses: Path | None, name: str) -> list[Version]:
    data = read_response(responses, name, f"https://hackage.haskell.org/package/{name}/preferred")
    versions = data.get("normal-version") if isinstance(data, dict) else None
    if not isinstance(versions, list):
        raise ValueError(f"{name}: expected a normal-version list in the Hackage response")
    try:
        return [parse_version(version) for version in versions]
    except ValueError as error:
        raise ValueError(f"{name}: Hackage normal-version: {error}") from error


def check_dependencies(dependencies: dict, responses: Path | None) -> tuple[list, list]:
    versions_by_name = {}
    ranged, unbounded = [], []
    for (name, _), dependency in sorted(dependencies.items()):
        if name not in versions_by_name:
            versions_by_name[name] = normal_versions(responses, name)
        versions = versions_by_name[name]
        matches = dependency.matches
        latest = max(versions, default=None)
        latest_in_range = max(
            (version for version in versions if matches is None or matches(version)), default=None
        )
        if matches is None:
            status = "no-range"
        elif latest_in_range is None:
            status = "no-matching-version"
        elif latest != latest_in_range:
            status = "out-of-range"
        else:
            status = "in-range"

        row = {
            "package": name,
            "locations": sorted(dependency.locations),
            "range": dependency.range_text or None,
            "latest_in_range": version_text(latest_in_range),
            "latest": version_text(latest),
            "status": status,
        }
        (unbounded if matches is None else ranged).append(row)
    return ranged, unbounded


def version_text(version: Version | None) -> str | None:
    return ".".join(map(str, version)) if version is not None else None


def parse_lts(value: object, source: str) -> tuple[int, int]:
    match = LTS.fullmatch(value) if isinstance(value, str) else None
    if match is None:
        raise ValueError(f"{source}: expected an LTS snapshot, found {value!r}")
    return int(match[1]), int(match[2])


def check_snapshots(resolvers: dict, responses: Path | None) -> list[dict]:
    current_versions = {path: parse_lts(value, path) for path, value in resolvers.items()}
    snapshots = read_response(
        responses, "snapshots", "https://www.stackage.org/download/snapshots.json"
    )
    if not isinstance(snapshots, dict):
        raise ValueError("Stackage snapshots: expected a JSON object")

    rows = []
    for path, resolver in resolvers.items():
        current = current_versions[path]
        series = f"lts-{current[0]}"
        keys = (series, "lts") if path == "stack.yaml" else (series,)
        for key in keys:
            latest = snapshots.get(key)
            version = parse_lts(latest, f"Stackage snapshots key {key!r}")
            if key == series and version[0] != current[0]:
                raise ValueError(f"Stackage snapshots key {key!r}: wrong LTS series {latest!r}")
            rows.append({
                "file": path,
                "comparison": key,
                "current": resolver,
                "latest": latest,
                "update_available": version > current,
            })
    return rows


def print_table(headers: tuple[str, ...], rows: Iterator[tuple[str, ...]]) -> None:
    table = [tuple(cell.splitlines() for cell in row) for row in (headers, *rows)]
    widths = [max(len(line) for cell in column for line in cell) for column in zip(*table)]
    for row in table:
        for line in range(max(map(len, row))):
            cells = (cell[line] if line < len(cell) else "" for cell in row)
            print("  ".join(cell.ljust(width) for cell, width in zip(cells, widths)).rstrip())


def print_report(ranged: list[dict], unbounded: list[dict], snapshots: list[dict]) -> None:
    headers = ("Package", "Used in", "Range", "Latest in range", "Latest", "Status")
    sections = (
        ("Hackage version ranges", ranged),
        ("Hackage dependencies without a range", unbounded),
    )
    for title, rows in sections:
        print(title)
        print_table(headers, (
            (row["package"], "\n".join(row["locations"]), row["range"] or "-",
             row["latest_in_range"] or "-", row["latest"] or "-", row["status"])
            for row in rows
        ))
        print()
    print("Stackage LTS snapshots")
    print_table(("File", "Comparison", "Current", "Latest", "Update"), (
        (row["file"], row["comparison"], row["current"], row["latest"],
         "yes" if row["update_available"] else "no")
        for row in snapshots
    ))


def main() -> int:
    parser = argparse.ArgumentParser(
        description=__doc__, formatter_class=argparse.RawDescriptionHelpFormatter
    )
    parser.add_argument("--json", action="store_true", help="write the report as JSON")
    parser.add_argument(
        "--responses", metavar="DIR", type=Path,
        help="read <package>.json and snapshots.json from DIR for testing and reproduction",
    )
    args = parser.parse_args()

    root = Path(__file__).resolve().parent.parent
    try:
        stack = read_yaml(root / "stack.yaml")
        dependencies = read_dependencies(root, stack)
        resolvers = {
            "stack.yaml": stack.get("resolver"),
            "stack-ghc98.yaml": read_yaml(root / "stack-ghc98.yaml").get("resolver"),
        }
        snapshots = check_snapshots(resolvers, args.responses)
        ranged, unbounded = check_dependencies(dependencies, args.responses)
    except ValueError as error:
        print(error, file=sys.stderr)
        return 2

    if args.json:
        print(json.dumps({
            "dependencies": ranged, "unbounded": unbounded, "snapshots": snapshots,
        }, indent=2))
    else:
        print_report(ranged, unbounded, snapshots)
    return int(any(row["status"] == "out-of-range" for row in ranged)
               or any(row["update_available"] for row in snapshots))


if __name__ == "__main__":
    sys.exit(main())
