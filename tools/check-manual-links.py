#!/usr/bin/env python3
"""Check that links from the Haddock comments to the manual have a target.

A link to https://yakagika.github.io/ExchangeAlgebra/{en,ja}/<page>.html#<section>
must name a chapter listed in site/src/SUMMARY.md and a section id written as
{#section} in that chapter. The check reads the sources only, so it needs
neither mdBook nor network access.
"""

from __future__ import annotations

import re
import sys
from pathlib import Path


ROOT = Path(__file__).resolve().parent.parent
MANUAL = ROOT / "site/src"
SOURCES = ("src", "exchangealgebra-simulation/src", "exchangealgebra-einvoice/src")
LINK = re.compile(r"https://yakagika\.github\.io/ExchangeAlgebra/([^\s<>()\"]*)")
CHAPTER = re.compile(r"\]\(([^)]+)\.md\)")
SECTION = re.compile(r"^#+ .*\{#([^}\s]+)\}\s*$", re.M)


def problem(target: str, chapters: set[str]) -> str | None:
    """Return why the manual has no such target, or None if it has one."""
    if target in ("", "index.html"):
        return None
    page, _, section = target.partition("#")
    match = re.fullmatch(r"(?:en|ja)/(.+)\.html", page)
    if not match:
        return "not a page of the English or Japanese manual"
    chapter = match.group(1)
    if chapter not in chapters:
        return f"no chapter {chapter}.md in site/src/SUMMARY.md"
    text = (MANUAL / f"{chapter}.md").read_text(encoding="utf-8")
    if section and section not in SECTION.findall(text):
        return f"no section {{#{section}}} in site/src/{chapter}.md"
    return None


def main() -> int:
    chapters = set(CHAPTER.findall((MANUAL / "SUMMARY.md").read_text(encoding="utf-8")))
    count = 0
    failures = []
    for source in SOURCES:
        for path in sorted((ROOT / source).rglob("*.hs")):
            for number, line in enumerate(path.read_text(encoding="utf-8").splitlines(), 1):
                for target in LINK.findall(line):
                    count += 1
                    reason = problem(target, chapters)
                    if reason:
                        failures.append(f"{path.relative_to(ROOT)}:{number}: {reason}")
    for failure in failures:
        print(failure, file=sys.stderr)
    if not count:
        print("No links to the manual were found; the link pattern may be out of date.",
              file=sys.stderr)
        return 1
    if failures:
        return 1
    print(f"Manual links OK: {count}")
    return 0


if __name__ == "__main__":
    sys.exit(main())
