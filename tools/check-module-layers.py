#!/usr/bin/env python3
"""Check ExchangeAlgebra module layers against module-layers.toml.

Run `python3 tools/check-module-layers.py` from any directory. Check both
libraries against their generated Cabal manifests and report dependency
Internal imports, runtime layer imports, doctest imports, and Haddock module
links separately. A layer exception must name an observed runtime or doctest
edge and its removal version.
"""

from __future__ import annotations

import re
import sys
import tomllib
from collections import defaultdict
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
PREFIX = "ExchangeAlgebra."
CORE = "exchangealgebra"
SIMULATION = "exchangealgebra-simulation"
PACKAGE_DIRS = {CORE: ROOT, SIMULATION: ROOT / SIMULATION}
MODULE = re.compile(r"(?m)^\s*module\s+(ExchangeAlgebra(?:\.[A-Za-z][\w']*)*)\b")
IMPORT = re.compile(
    r"(?m)^\s*import\s+(?:\{-#.*?#-\}\s*)?(?:(?:qualified|safe|unsafe)\s+)*"
    r'(?:"[^"]+"\s+)?(ExchangeAlgebra(?:\.[A-Za-z][\w\']*)*)\b'
)
# split_source masks package strings as whitespace before matching imports.
RUNTIME_IMPORT = re.compile(
    r"(?m)(?:^[ \t]*|(?<=[{;])[ \t]*|(?<=\bwhere)[ \t]+)import\b\s*"
    r"(?:\{-#\s*SOURCE\s*#-\}\s*)?(?:(?:qualified|safe|unsafe)\s+)*"
    r"([^\W\d_][\w']*(?:\.[^\W\d_][\w']*)*)(?![\w'.])"
)
DOCTEST = re.compile(
    r">>>\s*import\s+(?:(?:qualified|safe|unsafe)\s+)*"
    r'(?:"[^"]+"\s+)?(ExchangeAlgebra(?:\.[A-Za-z][\w\']*)*)\b'
)
HADDOCK = re.compile(r'"(ExchangeAlgebra(?:\.[A-Za-z][\w\']*)+)"')


def split_source(source: str) -> tuple[str, str]:
    """Mask comments in code and code in comments, preserving line positions."""
    code = list(source)
    comments = ["\n" if char == "\n" else " " for char in source]
    index = 0
    depth = 0
    line_comment = False
    string = False
    while index < len(source):
        pair = source[index:index + 2]
        char = source[index]
        if line_comment:
            if char == "\n":
                line_comment = False
            else:
                code[index] = " "
                comments[index] = char
            index += 1
        elif depth:
            if pair == "{-":
                depth += 1
            elif pair == "-}":
                depth -= 1
            for offset in range(2 if pair in ("{-", "-}") else 1):
                code[index + offset] = "\n" if source[index + offset] == "\n" else " "
                comments[index + offset] = source[index + offset]
            index += 2 if pair in ("{-", "-}") else 1
        elif string:
            code[index] = " "
            if char == "\\" and index + 1 < len(source):
                code[index + 1] = " "
                index += 2
            else:
                string = char != '"'
                index += 1
        elif pair == "--":
            code[index:index + 2] = [" ", " "]
            comments[index:index + 2] = ["-", "-"]
            index += 2
            line_comment = True
        elif pair == "{-" and not source.startswith("{-#", index):
            code[index:index + 2] = [" ", " "]
            comments[index:index + 2] = ["{", "-"]
            index += 2
            depth = 1
        elif char == '"':
            code[index] = " "
            string = True
            index += 1
        else:
            index += 1
    return "".join(code), "".join(comments)


def relative(name: str) -> str:
    return name.removeprefix(PREFIX)


def matches(name: str, prefix: str) -> bool:
    return name == prefix or name.startswith(prefix + ".")


def layer(name: str, assign: dict[str, str]) -> str | None:
    candidates = [prefix for prefix in assign if matches(relative(name), prefix)]
    return assign[max(candidates, key=len)] if candidates else None


def cycles(graph: dict[str, set[str]]) -> list[list[str]]:
    found = []
    state = {}
    stack = []

    def visit(node: str) -> None:
        state[node] = 1
        stack.append(node)
        for target in sorted(graph[node]):
            if state.get(target) == 1:
                found.append(stack[stack.index(target):] + [target])
            elif state.get(target) is None:
                visit(target)
        stack.pop()
        state[node] = 2

    for node in sorted(graph):
        if state.get(node) is None:
            visit(node)
    return found


def cabal_fields(source: str, name: str) -> list[str]:
    """Read a field and its continuations from hpack's Cabal layout."""
    fields = []
    indent = None
    for line in source.splitlines():
        line = line.split("--", 1)[0].rstrip()
        if not line:
            continue
        content = line.lstrip()
        width = len(line) - len(content)
        if content.startswith(name + ":"):
            fields.append(content.partition(":")[2])
            indent = width
        elif indent is not None and width > indent:
            fields[-1] += "\n" + content
        else:
            indent = None
    return fields


def cabal_library(package: str, cabal: str) -> tuple[set[str], set[str]]:
    library = re.search(r"(?m)^library[ \t]*\n(?:[ \t].*\n|\n)*", cabal)
    if not library:
        raise RuntimeError(f"Cannot read the library stanza from {package}.cabal")
    module_name = r"\bExchangeAlgebra(?:\.[A-Za-z][\w']*)*\b"
    exposed = "\n".join(cabal_fields(library.group(), "exposed-modules"))
    hidden = "\n".join(cabal_fields(library.group(), "other-modules"))
    return set(re.findall(module_name, exposed)), set(re.findall(module_name, hidden))


def scan_libraries(config: dict, problems: dict):
    owners = {}
    exposed_modules = {}
    runtime = defaultdict(set)
    internal_imports = set()
    doctests = defaultdict(set)
    warnings = []
    for package, directory in PACKAGE_DIRS.items():
        cabal = (directory / f"{package}.cabal").read_text(encoding="utf-8")
        exposed, hidden = cabal_library(package, cabal)
        exposed_modules[package] = exposed
        listed = exposed | hidden
        if package == CORE and any(
            re.search(r"(?:^|,)\s*exchangealgebra-simulation(?=$|[\s:<>=^])", field)
            for field in cabal_fields(cabal, "build-depends")
        ):
            problems["Modules"].append(f"{package}.cabal: depends on {SIMULATION}")

        source_root = directory / "src"
        modules = set()
        for path in sorted(source_root.rglob("*.hs")):
            code, comments = split_source(path.read_text(encoding="utf-8"))
            declarations = MODULE.findall(code)
            if len(declarations) != 1:
                problems["Modules"].append(
                    f"{path.relative_to(ROOT)}: expected one module declaration, found {len(declarations)}"
                )
                continue
            name = declarations[0]
            if name in owners:
                problems["Modules"].append(f"duplicate module: {name} ({owners[name]}, {package})")
            owners[name] = package
            modules.add(name)
            runtime[name].update(IMPORT.findall(code))
            internal_imports.update(
                (name, target)
                for target in RUNTIME_IMPORT.findall(code)
                if "Internal" in target.split(".")
                and not matches(target, "ExchangeAlgebra")
                and not target.startswith("GHC.")
            )
            doctests[name].update(DOCTEST.findall(comments))
            for target in sorted(set(HADDOCK.findall(comments))):
                warnings.append(f"{relative(name)} -> {relative(target)}")

        for name in sorted(exposed & hidden):
            problems["Modules"].append(f"{package}: {name} is both exposed and hidden")
        for name in sorted(modules - listed):
            problems["Modules"].append(f"{package}: {name} is not listed in the library manifest")
        for name in sorted(listed - modules):
            problems["Modules"].append(f"{package}: {name} has no source in its package")
        for name in config["removed"]:
            if PREFIX + name in (modules | listed):
                problems["Modules"].append(f"{package}: removed module {PREFIX + name} is present")
        if package == SIMULATION:
            for visibility, names in (("exposed", exposed), ("hidden", hidden)):
                for name in config["simulation"][visibility]:
                    if PREFIX + name not in modules or PREFIX + name not in names:
                        problems["Modules"].append(f"{package}: {PREFIX + name} must be {visibility}")

    return owners, exposed_modules, runtime, doctests, warnings, internal_imports


def check_internal_imports(
    observed: set[tuple[str, str]], exceptions: list[dict]
) -> list[str]:
    problems = []
    allowed = set()
    for item in exceptions:
        edge = (item["from"], item["to"])
        dependency = f"{edge[0]} -> {edge[1]}"
        if edge not in observed:
            problems.append(f"{dependency}: unused exception")
        reason = item.get("reason")
        if not isinstance(reason, str) or not reason.strip():
            problems.append(f"{dependency}: exception reason required")
        allowed.add(edge)

    for source, target in sorted(observed - allowed):
        problems.append(f"{source} -> {target}: dependency Internal module import")
    return problems


def main() -> int:
    config = tomllib.loads((ROOT / "tools/module-layers.toml").read_text())
    layers = config["layers"]
    assign = config["assign"]
    umbrella = set(config["umbrella"])
    shims = {PREFIX + name for name in config["shims"]}
    intra = {(PREFIX + item["from"], PREFIX + item["to"]) for item in config["intra"]}
    exceptions = {(PREFIX + item["from"], PREFIX + item["to"]): item for item in config.get("exceptions", [])}
    problems = defaultdict(list)
    owners, exposed, runtime, doctests, warnings, internal_imports = scan_libraries(config, problems)
    problems["Internal imports"] = check_internal_imports(
        internal_imports, config.get("internal_import_exceptions", [])
    )

    for name in sorted(owners):
        if name not in umbrella and layer(name, assign) is None:
            problems["Modules"].append(f"unassigned: {name}")
    observed = set()
    for heading, graph in (("Runtime imports", runtime), ("Doctest imports", doctests)):
        for source, targets in sorted(graph.items()):
            source_layer = layer(source, assign)
            source_package = owners[source]
            for target in sorted(targets):
                edge = (source, target)
                dependency = f"{relative(source)} -> {relative(target)}"
                target_package = owners.get(target)
                if target_package is None:
                    problems[heading].append(f"{dependency}: missing local module")
                elif source_package == CORE and target_package == SIMULATION:
                    problems[heading].append(f"{dependency}: {CORE} cannot import from {SIMULATION}")
                elif source_package != target_package and target not in exposed[target_package]:
                    problems[heading].append(f"{dependency}: hidden module in {target_package}")
                # Layer exceptions must not waive package boundaries.
                if edge in exceptions:
                    observed.add(edge)
                    continue
                target_layer = layer(target, assign)
                if target not in umbrella and target_layer is None:
                    problems[heading].append(f"{relative(source)} -> {relative(target)}: unassigned target")
                elif source in umbrella:
                    continue
                elif target in umbrella:
                    problems[heading].append(f"{relative(source)} -> {relative(target)}: root umbrella dependency")
                elif source not in shims and target in shims:
                    problems[heading].append(f"{relative(source)} -> {relative(target)}: compatibility shim dependency")
                elif source_layer and target_layer and layers.index(source_layer) < layers.index(target_layer):
                    problems[heading].append(f"{relative(source)} -> {relative(target)}: upward {source_layer} -> {target_layer}")
                elif edge in intra:
                    problems[heading].append(f"{relative(source)} -> {relative(target)}: forbidden within {source_layer}")

    for edge, item in sorted(exceptions.items()):
        if edge not in observed:
            problems["Exceptions"].append(f"{relative(edge[0])} -> {relative(edge[1])}: 解消済み: 例外表から消す")
        if not item.get("reason") or not item.get("remove_by"):
            problems["Exceptions"].append(f"{relative(edge[0])} -> {relative(edge[1])}: reason and remove_by required")

    actual = {name: {target for target in targets if target in owners} for name, targets in runtime.items()}
    for cycle in cycles(actual):
        problems["Cycles"].append(" -> ".join(relative(name) for name in cycle))

    for heading in (
        "Modules", "Runtime imports", "Doctest imports", "Exceptions", "Cycles", "Internal imports"
    ):
        print(f"{heading}:")
        for problem in problems[heading]:
            print(f"  ERROR {problem}")
        if not problems[heading]:
            print("  OK")
    print(f"Haddock module references: {len(warnings)} warning(s), informational only")
    for warning in warnings:
        print(f"  WARN {warning}")
    return 1 if any(problems.values()) else 0


if __name__ == "__main__":
    sys.exit(main())
