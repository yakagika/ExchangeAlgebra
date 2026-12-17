"""Exercise the module-layer checker with temporary sources and the repository."""

from __future__ import annotations

import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path


class ModuleLayerTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        self.repository = Path(__file__).resolve().parent.parent
        self.script = self.root / "tools" / "check-module-layers.py"
        self.script.parent.mkdir()
        shutil.copyfile(self.repository / "tools" / self.script.name, self.script)
        self.config = self.script.with_name("module-layers.toml")

    def run_checker(self, script: Path) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(script)],
            capture_output=True,
            text=True,
            cwd=script.parent.parent,
        )

    def write_fixture(self, source: str, exceptions: str = "") -> None:
        config = """\
            layers = ["Algebra"]
            umbrella = ["ExchangeAlgebra"]
            shims = []
            intra = []
            removed = []

            [assign]
            Algebra = "Algebra"

            [simulation]
            exposed = []
            hidden = []
        """
        self.config.write_text(textwrap.dedent(config) + exceptions, encoding="utf-8")
        for package, directory in (
            ("exchangealgebra", self.root),
            ("exchangealgebra-simulation", self.root / "exchangealgebra-simulation"),
        ):
            (directory / "src").mkdir(parents=True, exist_ok=True)
            cabal = "library\n"
            if directory == self.root:
                cabal += "  exposed-modules: ExchangeAlgebra, ExchangeAlgebra.Algebra.Internal\n"
            (directory / f"{package}.cabal").write_text(cabal, encoding="utf-8")

        (self.root / "src" / "ExchangeAlgebra.hs").write_text(source, encoding="utf-8")
        local_internal = self.root / "src" / "ExchangeAlgebra" / "Algebra" / "Internal.hs"
        local_internal.parent.mkdir(parents=True, exist_ok=True)
        local_internal.write_text("module ExchangeAlgebra.Algebra.Internal where\n", encoding="utf-8")

    def test_rejects_dependency_internal_imports(self) -> None:
        for statement in (
            "import Data.HashMap.Internal",
            "import qualified Data.HashMap.Internal as HashMap",
            "import Data.HashMap.Internal qualified as HashMap",
            "import safe Data.HashMap.Internal",
            "import {-# SOURCE #-} Data.HashMap.Internal",
            'import "unordered-containers" Data.HashMap.Internal',
            "import Data.HashMap.Internal\n  ( HashMap\n  )",
            "import\n  qualified Data.HashMap.Internal",
        ):
            with self.subTest(statement=statement):
                self.write_fixture(f"module ExchangeAlgebra where\n{statement}\n")
                result = self.run_checker(self.script)
                self.assertEqual(result.returncode, 1, result.stderr or result.stdout)
                self.assertIn(
                    "Internal imports:\n  ERROR ExchangeAlgebra -> Data.HashMap.Internal:",
                    result.stdout,
                )

    def test_checks_exact_internal_component_and_namespace(self) -> None:
        for target in ("Data.Internal.HashMap", "ExchangeAlgebraOther.Internal", "GHCExtra.Internal"):
            with self.subTest(target=target):
                self.write_fixture(f"module ExchangeAlgebra where {{ import {target} }}\n")
                result = self.run_checker(self.script)
                self.assertEqual(result.returncode, 1, result.stderr or result.stdout)
                self.assertIn(f"Internal imports:\n  ERROR ExchangeAlgebra -> {target}:", result.stdout)

    def test_ignores_ghc_own_modules_and_non_imports(self) -> None:
        self.write_fixture(textwrap.dedent(r"""
            module ExchangeAlgebra where
            import GHC.Internal.Base
            import ExchangeAlgebra.Algebra.Internal
            import Data.Internalized
            import Data.Internal'
            import Data.Public as Internal
            -- import Data.LineComment.Internal
            {- Nested comment {- import Data.NestedComment.Internal -}
            import Data.BlockComment.Internal
            -}
            -- | >>> import Data.Doctest.Internal
            sample = "import Data.String.Internal"
            gap = "line \
              \import Data.StringGap.Internal"
        """))
        result = self.run_checker(self.script)
        self.assertEqual(result.returncode, 0, result.stderr or result.stdout)
        self.assertIn("Internal imports:\n  OK\n", result.stdout)

    def test_internal_import_exception(self) -> None:
        edge = """\
            [[internal_import_exceptions]]
            from = "ExchangeAlgebra"
            to = "System.Random.Internal"
        """
        for source_import, reason, status, message in (
            ("import System.Random.Internal", 'reason = "Construct StdGen."', 0, "OK"),
            ("import System.Random", 'reason = "Construct StdGen."', 1, "unused exception"),
            ("import System.Random.Internal", "", 1, "exception reason required"),
            ("import System.Random.Internal", 'reason = "  "', 1, "exception reason required"),
        ):
            with self.subTest(source_import=source_import, reason=reason):
                self.write_fixture(
                    f"module ExchangeAlgebra where\n{source_import}\n",
                    "\n" + textwrap.dedent(edge) + reason + "\n",
                )
                result = self.run_checker(self.script)
                self.assertEqual(result.returncode, status, result.stderr or result.stdout)
                expected = f"  {message}\n" if status == 0 else (
                    f"  ERROR ExchangeAlgebra -> System.Random.Internal: {message}\n"
                )
                self.assertIn("Internal imports:\n" + expected, result.stdout)

    def test_repository_sources(self) -> None:
        script = self.repository / "tools" / self.script.name
        result = self.run_checker(script)
        self.assertEqual(result.returncode, 0, result.stderr or result.stdout)
        self.assertIn("Internal imports:\n  OK\n", result.stdout)

    def test_rejects_new_import_in_copy_of_core_source(self) -> None:
        shutil.copyfile(self.repository / "tools" / self.config.name, self.config)
        for package_root, cabal in (
            (Path("."), "exchangealgebra.cabal"),
            (Path("exchangealgebra-simulation"), "exchangealgebra-simulation.cabal"),
        ):
            original = self.repository / package_root
            copied = self.root / package_root
            shutil.copytree(original / "src", copied / "src")
            shutil.copyfile(original / cabal, copied / cabal)
        path = self.root / "src" / "ExchangeAlgebra" / "Journal" / "Stream.hs"
        source = path.read_text(encoding="utf-8")
        before, marker, after = source.partition("\nimport ")
        self.assertTrue(marker)
        path.write_text(
            before + "\nimport Data.HashMap.Internal (HashMap)" + marker + after,
            encoding="utf-8",
        )

        result = self.run_checker(self.script)
        self.assertEqual(result.returncode, 1, result.stderr or result.stdout)
        self.assertIn(
            "Internal imports:\n  ERROR ExchangeAlgebra.Journal.Stream -> Data.HashMap.Internal:",
            result.stdout,
        )


if __name__ == "__main__":
    unittest.main()
