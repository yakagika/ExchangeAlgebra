#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = ["pyyaml"]
# ///
"""Run the dependency bounds checker in subprocesses with offline responses."""

from __future__ import annotations

import json
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path


class DependencyBoundsTests(unittest.TestCase):
    def setUp(self) -> None:
        temporary = tempfile.TemporaryDirectory()
        self.addCleanup(temporary.cleanup)
        self.root = Path(temporary.name)
        self.repo_script = Path(__file__).resolve().with_name("check-dependency-bounds.py")
        self.script = self.root / "tools" / self.repo_script.name
        self.script.parent.mkdir()
        shutil.copyfile(self.repo_script, self.script)
        self.responses = self.root / "responses"
        self.responses.mkdir()
        self.stack()
        self.snapshot_response()

    def write(self, path: str, content: str) -> None:
        file = self.root / path
        file.parent.mkdir(parents=True, exist_ok=True)
        file.write_text(textwrap.dedent(content).lstrip(), encoding="utf-8")

    def stack(self, root_lts: str = "lts-24.73", other_packages: str = "") -> None:
        self.write("stack.yaml", f"resolver: {root_lts}\npackages:\n- '.'\n{other_packages}")
        self.write("stack-ghc98.yaml", "resolver: lts-23.28\n")

    def response(self, name: str, data: dict) -> None:
        (self.responses / f"{name}.json").write_text(json.dumps(data), encoding="utf-8")

    def releases(self, name: str, *normal: str, deprecated: tuple[str, ...] = ()) -> None:
        response = {"normal-version": normal}
        if deprecated:
            response["deprecated-version"] = deprecated
        self.response(name, response)

    def snapshot_response(self, latest: str = "lts-24.73", ghc98: str = "lts-23.28") -> None:
        self.response("snapshots", {"lts": latest, "lts-24": "lts-24.73", "lts-23": ghc98})

    def run_check(self, *args: str, script: Path | None = None) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(script or self.script), "--responses", str(self.responses), *args],
            capture_output=True, text=True, cwd=self.root, timeout=10,
        )

    def report(self, code: int, script: Path | None = None) -> dict:
        result = self.run_check("--json", script=script)
        self.assertEqual(result.returncode, code, result.stderr or result.stdout)
        self.assertEqual(result.stderr, "")
        return json.loads(result.stdout)

    def test_latest_in_range_and_deprecated_newer(self) -> None:
        self.write("package.yaml", """
            name: sample
            dependencies: [demo >= 0.8 && < 0.9]
        """)
        self.releases("demo", "0.8.9", "0.8.10", "0.8", deprecated=("0.9", "1.0"))
        self.assertEqual(self.report(0)["dependencies"], [{
            "package": "demo", "locations": ["package.yaml"], "range": ">= 0.8 && < 0.9",
            "latest_in_range": "0.8.10", "latest": "0.8.10", "status": "in-range",
        }])

    def test_latest_out_of_range_and_human_table(self) -> None:
        self.write("package.yaml", "name: sample\ndependencies: [demo <= 0.8]\n")
        self.releases("demo", "0.8.0", "0.8", "0.7")
        row, = self.report(1)["dependencies"]
        self.assertEqual(
            (row["latest_in_range"], row["latest"], row["status"]),
            ("0.8", "0.8.0", "out-of-range"),
        )
        result = self.run_check()
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertIn("Latest in range", result.stdout)
        self.assertRegex(
            result.stdout, r"demo\s+package\.yaml\s+<= 0\.8\s+0\.8\s+0\.8\.0\s+out-of-range"
        )
        self.assertIn("Stackage LTS snapshots", result.stdout)

    def test_no_matching_normal_release(self) -> None:
        self.write("package.yaml", "name: sample\ndependencies: [older > 2, newer < 2]\n")
        self.releases("older", "1", deprecated=("3",))
        self.releases("newer", "3", deprecated=("1",))
        self.assertEqual(
            [(row["package"], row["latest_in_range"], row["latest"], row["status"])
             for row in self.report(0)["dependencies"]],
            [("newer", None, "3", "no-matching-version"),
             ("older", None, "1", "no-matching-version")],
        )

    def test_multiple_ranges_and_locations_for_one_package(self) -> None:
        self.stack(other_packages="- component\n")
        self.write("package.yaml", "name: sample\ndependencies: [demo < 2]\n")
        self.write("component/package.yaml", """
            name: component
            dependencies: [demo < 3]
            library:
              dependencies: [demo <2]
        """)
        self.releases("demo", "1.9", "2")
        rows = self.report(1)["dependencies"]
        self.assertEqual(
            [(row["range"], row["locations"], row["status"]) for row in rows],
            [("< 2", ["component/package.yaml/library", "package.yaml"], "out-of-range"),
             ("< 3", ["component/package.yaml"], "in-range")],
        )
        result = self.run_check()
        self.assertEqual(result.returncode, 1, result.stderr)
        self.assertRegex(
            result.stdout,
            r"demo +component/package\.yaml/library +< 2 +1\.9 +2 +out-of-range\n"
            r" +package\.yaml\n",
        )

    def test_wildcards_caret_and_boolean_ranges(self) -> None:
        self.write("package.yaml", """
            name: sample
            dependencies:
              - wildcard == 0.8.*
              - exact == 0.8
              - caret ^>= 0.8.1
              - caret-short ^>= 1
              - either (>= 1 && < 2) || (>= 3 && < 4)
              - precedence == 1 || >= 2 && < 3
              - gap (>= 1 && < 2) || >= 3
        """)
        self.releases("wildcard", "0.8", "0.80", "0.8.10", "0.9")
        self.releases("exact", "0.8", "0.8.0")
        self.releases("caret", "0.8", "0.8.1", "0.8.9", "0.9")
        self.releases("caret-short", "1", "1.0.2", "1.1")
        self.releases("either", "2.8", "3.5", "4")
        self.releases("precedence", "1", "3")
        self.releases("gap", "1.9", "2.9", "3")
        self.assertEqual(
            {row["package"]: (row["latest_in_range"], row["status"])
             for row in self.report(1)["dependencies"]},
            {"caret": ("0.8.9", "out-of-range"), "caret-short": ("1.0.2", "out-of-range"),
             "either": ("3.5", "out-of-range"), "exact": ("0.8", "out-of-range"),
             "precedence": ("1", "out-of-range"), "wildcard": ("0.8.10", "out-of-range"),
             "gap": ("3", "in-range")},
        )

    def test_no_range_uses_separate_output(self) -> None:
        self.write("package.yaml", "name: sample\ndependencies: [doctest]\n")
        self.releases("doctest", "0.1", "8")
        report = self.report(0)
        self.assertEqual(report["dependencies"], [])
        self.assertEqual(report["unbounded"], [{
            "package": "doctest", "locations": ["package.yaml"], "range": None,
            "latest_in_range": "8", "latest": "8", "status": "no-range",
        }])
        result = self.run_check()
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertIn("Hackage dependencies without a range", result.stdout)
        self.assertIn("no-range", result.stdout)

    def test_nested_dependencies_mappings_and_local_names(self) -> None:
        self.stack(other_packages="- sibling-directory\n")
        self.write("package.yaml", """
            name: sample
            dependencies:
              - sibling ^>= 1
              - sample:helper
            internal-libraries:
              helper:
                dependencies:
                  demo: {version: '>= 1 && < 2'}
            library:
              when:
                - condition: flag(outer)
                  then:
                    when:
                      condition: flag(inner)
                      dependencies:
                        - name: demo
                          version: '>=1 && <2'
                        - helper
                  else:
                    dependencies:
                      alternate: '< 5'
        """)
        self.write("sibling-directory/package.yaml", """
            name: sibling
            executables:
              demo:
                dependencies:
                  sibling: {}
                  helper: {}
        """)
        self.releases("demo", "1")
        self.releases("alternate", "4")
        self.releases("helper", "7")
        report = self.report(0)
        self.assertEqual([row["package"] for row in report["dependencies"]], ["alternate", "demo"])
        self.assertEqual(
            report["dependencies"][0]["locations"], ["package.yaml/library/when[1]/else"]
        )
        self.assertEqual(report["dependencies"][1]["locations"], [
            "package.yaml/internal-libraries/helper", "package.yaml/library/when[1]/then/when",
        ])
        self.assertEqual([row["package"] for row in report["unbounded"]], ["helper"])

    def test_bad_dependency_and_range(self) -> None:
        for dependencies, diagnostic in (
            ("[123]", "123"),
            ("[{bogus: '< 2'}]", "bogus"),
            ("{demo: [1, 2]}", "[1, 2]"),
            ("['demo != 1']", "!= 1"),
            ("['demo < 1 ||']", "< 1 ||"),
            ("['demo (>= 1']", "(>= 1"),
            ("['demo < 1.*']", "< 1.*"),
            ("['demo < 1 junk']", "< 1 junk"),
        ):
            with self.subTest(dependencies=dependencies):
                self.write("package.yaml", f"name: sample\ndependencies: {dependencies}\n")
                result = self.run_check("--json")
                self.assertEqual(result.returncode, 2)
                self.assertEqual(result.stdout, "")
                self.assertIn("package.yaml", result.stderr)
                self.assertIn(diagnostic, result.stderr)

    def test_missing_or_malformed_response_prints_no_partial_report(self) -> None:
        self.write("package.yaml", "name: sample\ndependencies: [alpha < 2, missing < 2]\n")
        self.releases("alpha", "1", "2")
        for response, diagnostic in (
            (None, "missing.json"),
            ({"deprecated-version": ["1"]}, "normal-version"),
            ({"normal-version": ["nonsense"]}, "nonsense"),
        ):
            with self.subTest(response=response):
                if response is not None:
                    self.response("missing", response)
                result = self.run_check("--json")
                self.assertEqual(result.returncode, 2)
                self.assertEqual(result.stdout, "")
                self.assertIn("missing", result.stderr)
                self.assertIn(diagnostic, result.stderr)

    def test_snapshot_updates_are_numeric_and_both_configs_keep_their_series(self) -> None:
        self.write("package.yaml", "name: sample\n")
        self.stack(root_lts="lts-24.9")
        self.snapshot_response(latest="lts-25.2", ghc98="lts-23.30")
        self.assertEqual(self.report(1)["snapshots"], [
            {"file": "stack.yaml", "comparison": "lts-24", "current": "lts-24.9",
             "latest": "lts-24.73", "update_available": True},
            {"file": "stack.yaml", "comparison": "lts", "current": "lts-24.9",
             "latest": "lts-25.2", "update_available": True},
            {"file": "stack-ghc98.yaml", "comparison": "lts-23", "current": "lts-23.28",
             "latest": "lts-23.30", "update_available": True},
        ])

    def test_new_lts_series_triggers_update_without_series_patch(self) -> None:
        self.write("package.yaml", "name: sample\n")
        self.snapshot_response(latest="lts-25.2")
        self.assertEqual(
            [row["update_available"] for row in self.report(1)["snapshots"]],
            [False, True, False],
        )

    def test_missing_snapshot_series(self) -> None:
        self.write("package.yaml", "name: sample\n")
        self.response("snapshots", {"lts": "lts-25.2", "lts-24": "lts-24.73"})
        result = self.run_check()
        self.assertEqual(result.returncode, 2)
        self.assertEqual(result.stdout, "")
        self.assertIn("lts-23", result.stderr)

    def test_repository_manifests(self) -> None:
        versions = {
            "Decimal": "0.5.1", "QuickCheck": "2.15", "array": "0.5.6", "async": "2.2",
            "base": "4.20", "binary": "0.8", "bytestring": "0.12", "containers": "0.7",
            "criterion": "1.6", "deepseq": "1.5", "directory": "1.3", "doctest": "0.21",
            "filepath": "1.5", "hashable": "1.5", "hspec": "2.11", "mtl": "2.3",
            "parallel": "3.2", "process": "1.6", "random": "1.2", "scientific": "0.3.8",
            "splitmix": "0.1", "text": "2.1", "time": "1.14",
            "unordered-containers": "0.2.20", "vector": "0.13", "xml-conduit": "1.10",
        }
        for package, version in versions.items():
            self.releases(package, version)
        self.response(
            "snapshots", {"lts": "lts-24.65", "lts-24": "lts-24.65", "lts-23": "lts-23.28"}
        )
        report = self.report(0, script=self.repo_script)
        self.assertEqual(
            {row["package"] for row in report["dependencies"] + report["unbounded"]},
            set(versions),
        )
        self.assertEqual(
            {location.split("package.yaml")[0] + "package.yaml"
             for row in report["dependencies"] for location in row["locations"]},
            {"package.yaml", "examples/package.yaml", "exchangealgebra-einvoice/package.yaml",
             "exchangealgebra-simulation/package.yaml"},
        )


if __name__ == "__main__":
    unittest.main()
