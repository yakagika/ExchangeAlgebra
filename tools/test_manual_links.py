"""Exercise the manual-link checker with temporary sources and the repository."""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


BASE = "https://yakagika.github.io/ExchangeAlgebra/"


class ManualLinkTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.repository = Path(__file__).resolve().parent.parent
        self.write("site/src/SUMMARY.md", "- [Stages](simulation/stages.md)\n")
        self.write("site/src/simulation/stages.md", "# Stages\n\n## In turn {#in-turn}\n")
        self.write("site/src/simulation/draft.md", "# Draft\n")
        (self.root / "tools").mkdir()
        shutil.copy(self.repository / "tools/check-manual-links.py", self.root / "tools")

    def write(self, name: str, text: str) -> None:
        path = self.root / name
        path.parent.mkdir(parents=True, exist_ok=True)
        path.write_text(text, encoding="utf-8")

    def check(self, comment: str) -> subprocess.CompletedProcess[str]:
        self.write("exchangealgebra-simulation/src/M.hs", f"module M where\n{comment}\n")
        return self.run_checker(self.root)

    def run_checker(self, root: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run([sys.executable, str(root / "tools/check-manual-links.py")],
                              capture_output=True, text=True, check=False)

    def assert_rejected(self, comment: str, message: str) -> None:
        result = self.check(comment)
        self.assertEqual(result.returncode, 1, result.stdout)
        self.assertIn(f"exchangealgebra-simulation/src/M.hs:2: {message}", result.stderr)

    def test_accepts_both_link_forms(self) -> None:
        for comment in (f"-- ({BASE}en/simulation/stages.html#in-turn)",
                        f"-- <{BASE}ja/simulation/stages.html Stages>",
                        f"-- <{BASE} Manual>"):
            with self.subTest(comment=comment):
                result = self.check(comment)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertIn("Manual links OK: 1", result.stdout)

    def test_rejects_missing_section(self) -> None:
        self.assert_rejected(f"-- ({BASE}en/simulation/stages.html#at-once)",
                             "no section {#at-once}")

    def test_rejects_chapter_outside_the_summary(self) -> None:
        self.assert_rejected(f"-- ({BASE}en/simulation/draft.html)",
                             "no chapter simulation/draft.md")

    def test_rejects_page_without_a_language(self) -> None:
        self.assert_rejected(f"-- ({BASE}simulation/stages.html)", "not a page")

    def test_rejects_sources_without_links(self) -> None:
        result = self.check("-- no link")
        self.assertEqual(result.returncode, 1, result.stdout)
        self.assertIn("No links to the manual were found", result.stderr)

    def test_repository(self) -> None:
        result = self.run_checker(self.repository)
        self.assertEqual(result.returncode, 0, result.stderr)


if __name__ == "__main__":
    unittest.main()
