#!/usr/bin/env -S uv run --script
# /// script
# requires-python = ">=3.10"
# dependencies = []
# ///
"""Check ci-local's workflow reader with temporary fixtures and the repository workflow.

Run copied readers in subprocesses and check their output and exit status.
"""

from __future__ import annotations

import re
import shlex
import shutil
import subprocess
import sys
import tempfile
import textwrap
import unittest
from pathlib import Path


def default_jobs() -> tuple[str, ...]:
    """Read DEFAULT_JOBS from ci-local.py so the fixtures follow the script."""
    source = (Path(__file__).resolve().parent / "ci-local.py").read_text(encoding="utf-8")
    match = re.search(r"^DEFAULT_JOBS = (\(.*?\))$", source, re.M)
    if not match:
        raise RuntimeError("ci-local.py has no DEFAULT_JOBS line")
    return tuple(re.findall(r'"([^"]+)"', match.group(1)))


class CiLocalTests(unittest.TestCase):
    """Exercise supported steps and reject unsupported syntax before execution."""

    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory()
        self.addCleanup(self.temporary.cleanup)
        self.root = Path(self.temporary.name)
        (self.root / "tools").mkdir()
        (self.root / ".github" / "workflows").mkdir(parents=True)
        self.repository = Path(__file__).resolve().parent.parent
        self.script = self.root / "tools" / "ci-local.py"
        shutil.copyfile(self.repository / "tools" / "ci-local.py", self.script)

    def run_steps(
        self,
        steps: str,
        *args: str,
        list_only: bool = True,
        job_keys: str = "",
        item_indent: int = 6,
        second_job_steps: str = "",
    ) -> subprocess.CompletedProcess[str]:
        """Run the copied reader against a fixture containing every default job."""
        first, second, *rest = default_jobs()
        workflow = (
            "jobs:\n"
            f"  {first}:\n"
            "    runs-on: ubuntu-latest\n"
            + textwrap.indent(job_keys, "    ")
            + "    steps:\n"
            + textwrap.indent(textwrap.dedent(steps).strip() + "\n", " " * item_indent)
            + f"  {second}:\n    runs-on: ubuntu-latest\n    steps:\n"
            + textwrap.indent(textwrap.dedent(second_job_steps).strip() + "\n", " " * 6)
            + "".join(f"  {job}:\n    runs-on: ubuntu-latest\n    steps:\n" for job in rest)
        )
        (self.root / ".github" / "workflows" / "ci.yml").write_text(workflow, encoding="utf-8")
        return subprocess.run(
            [sys.executable, str(self.script), *args] + (["--list"] if list_only else []),
            capture_output=True,
            text=True,
            cwd=self.root,
        )

    def test_unnamed_run_steps(self) -> None:
        result = self.run_steps("""
            - run: echo A
            - run: |
                echo B
                echo C
        """)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.count("[build-test] (unnamed step at line "), 2)
        self.assertIn("  $ echo A\n", result.stdout)
        self.assertIn("  $ echo B\necho C\n", result.stdout)

    def test_run_before_name(self) -> None:
        result = self.run_steps("""
            - run: echo A
              name: Inline command
            - run: |
                echo B
                echo C
              name: Block command
        """)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            result.stdout,
            "[build-test] Inline command\n  $ echo A\n"
            "[build-test] Block command\n  $ echo B\necho C\n",
        )

    def test_literal_chomping_indicators(self) -> None:
        for indicator in ("|", "|-", "|+"):
            with self.subTest(indicator=indicator):
                result = self.run_steps(f"""
                    - name: Literal command
                      run: {indicator}
                        echo A
                        echo B
                """)
                self.assertEqual(result.returncode, 0, result.stderr)
                self.assertEqual(
                    result.stdout,
                    "[build-test] Literal command\n  $ echo A\necho B\n",
                )

    def test_unsupported_block_indicators(self) -> None:
        for indicator in (">", ">-", "|2"):
            with self.subTest(indicator=indicator):
                result = self.run_steps(f"""
                    - name: Unsupported block
                      run: {indicator}
                        echo A
                        echo B
                """)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn("build-test:", result.stderr)
                self.assertIn("line 6", result.stderr)
                self.assertIn("not interpreted", result.stderr)

    def test_plain_scalar_continuation(self) -> None:
        result = self.run_steps("""
            - name: Continued command
              run: echo a
                && echo b
        """)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertIn("build-test:", result.stderr)
        self.assertIn("line 7", result.stderr)
        self.assertIn("not interpreted", result.stderr)

    def test_step_items_at_steps_indent(self) -> None:
        result = self.run_steps("- run: echo A", item_indent=4)
        self.assertEqual(result.returncode, 2, result.stderr)

    def test_unsupported_job_keys(self) -> None:
        for job_keys in ("if: always()\n", "env:\n  SAMPLE: value\n"):
            with self.subTest(job_keys=job_keys):
                result = self.run_steps("- run: echo A", job_keys=job_keys)
                self.assertEqual(result.returncode, 2, result.stderr)
                self.assertIn("not interpreted", result.stderr)

    def test_rejection_prevents_all_execution(self) -> None:
        marker = self.root / "marker"
        result = self.run_steps(
            f"""
            - run: touch {shlex.quote(str(marker))}
            - name: Unsupported block
              run: >
                echo A
                echo B
            """,
            list_only=False,
        )
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertFalse(marker.exists())
        self.assertEqual(result.stdout, "")

    def test_step_runs_only_the_exact_match(self) -> None:
        result = self.run_steps("""
            - name: Check extra
              run: echo extra
            - name: Check
              run: echo selected
        """, "--step", "  Check  ", list_only=False)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "[build-test] Check\n  $ echo selected\nselected\n  -> PASS\n")

    def test_unknown_step_prevents_all_execution(self) -> None:
        result = self.run_steps("""
            - name: Check first job
              run: echo first
        """, "--job", "build-test", "--step", "Check first job", "--step", "Check second job",
            list_only=False, second_job_steps="""
            - name: Check second job
              run: echo second
        """)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("unknown step(s): 'Check second job'\n", result.stderr)
        self.assertIn("[build-test] Check first job\n", result.stderr)
        self.assertNotIn("[build-test-no-visualize]", result.stderr)

    def test_multiple_steps_run_in_workflow_order(self) -> None:
        result = self.run_steps("""
            - name: First
              run: echo first
            - name: Skip
              run: echo skip
            - name: Last
              run: echo last
        """, "--step", "Last", "--step", "First", list_only=False)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            result.stdout,
            "[build-test] First\n  $ echo first\nfirst\n  -> PASS\n"
            "[build-test] Last\n  $ echo last\nlast\n  -> PASS\n",
        )

    def test_same_step_name_runs_in_each_selected_job(self) -> None:
        result = self.run_steps("""
            - name: Shared check
              run: echo first
        """, "--job", "build-test-no-visualize", "--job", "build-test", "--step", "Shared check",
            list_only=False, second_job_steps="""
            - name: Shared check
              run: echo second
        """)
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            result.stdout,
            "[build-test] Shared check\n  $ echo first\nfirst\n  -> PASS\n"
            "[build-test-no-visualize] Shared check\n  $ echo second\nsecond\n  -> PASS\n",
        )

    def test_list_step_prints_only_the_match_without_running_it(self) -> None:
        result = self.run_steps("""
            - name: Other check
              run: echo other
            - name: Check
              run: echo selected
        """, "--step", "Check")
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout, "[build-test] Check\n  $ echo selected\n")

    def test_step_checks_syntax_of_unselected_steps(self) -> None:
        result = self.run_steps("""
            - name: Check
              run: echo selected
            - name: Unsupported step
              run: echo unsupported
              if: always()
        """, "--step", "Check", list_only=False)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("uses `if`, which is not interpreted", result.stderr)

    def test_step_rejects_install_system_deps(self) -> None:
        result = self.run_steps("""
            - name: Install system deps (example)
              run: echo install
            - name: Check
              run: echo check
        """, "--step", "Install system deps (example)", list_only=False)
        self.assertEqual(result.returncode, 2, result.stderr)
        self.assertEqual(result.stdout, "")
        self.assertIn("unknown step(s): 'Install system deps (example)'\n", result.stderr)
        self.assertIn("[build-test] Check\n", result.stderr)

    def test_repository_workflow(self) -> None:
        result = subprocess.run(
            [sys.executable, str(self.repository / "tools" / "ci-local.py"), "--list"],
            capture_output=True,
            text=True,
            cwd=self.repository,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        selected = set(default_jobs())
        expected = []
        job = None
        name = None
        for line in (
            (self.repository / ".github" / "workflows" / "ci.yml")
            .read_text(encoding="utf-8")
            .splitlines()
        ):
            job_match = re.match(r"^  ([A-Za-z0-9_-]+):$", line)
            if job_match:
                job = job_match.group(1)
                name = None
            if line.startswith("      - "):
                name = None
                if line.startswith("      - name: "):
                    name = line.partition("name: ")[2]
            if (
                job in selected
                and name is not None
                and not name.startswith("Install system deps")
                and line.startswith("        run:")
            ):
                expected.append(f"[{job}] {name}")
        self.assertTrue(expected)
        self.assertEqual(
            [line for line in result.stdout.splitlines() if line.startswith("[")],
            expected,
        )

    def test_repository_workflow_lists_simulation_step(self) -> None:
        name = "Build simulation with -Werror"
        result = subprocess.run(
            [sys.executable, str(self.repository / "tools" / "ci-local.py"),
             "--list", "--job", "build-test", "--step", name],
            capture_output=True,
            text=True,
            cwd=self.repository,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(
            [line for line in result.stdout.splitlines() if line.startswith("[")],
            [f"[build-test] {name}"],
        )


if __name__ == "__main__":
    unittest.main()
