#!/usr/bin/env python3
"""Behavior tests for the executable Jazz CI tier policy."""

from __future__ import annotations

import json
from copy import deepcopy
import subprocess
import sys
import tempfile
import unittest
from pathlib import Path


CHECKER = Path(__file__).with_name("check-ci-policy.mjs")
REPOSITORY_ROOT = CHECKER.parents[1]
CHECK_EXAMPLES_SCRIPT = REPOSITORY_ROOT / "scripts/check-examples.sh"
MAIN_FUNCTIONAL_SCRIPT = REPOSITORY_ROOT / "scripts/ci/main-functional.sh"
COMPILER_LINT = "hlint src/Jazz/Compiler --hint=.hlint.yaml --hint=.hlint-compiler.yaml"


# Parse the committed workflows once with the same YAML library as the policy
# checker. Execute their actual inline shell in fixtures, not a copied recipe.
WORKFLOWS = json.loads(
    subprocess.check_output(
        [
            "node",
            "--input-type=module",
            "-e",
            f"import {{readWorkflows}} from {json.dumps(CHECKER.as_uri())}; "
            f"process.stdout.write(JSON.stringify(readWorkflows({json.dumps(str(REPOSITORY_ROOT))})));",
        ],
        text=True,
    )
)


class CiScriptTests(unittest.TestCase):
    """Execute tier selection and worker limits with heavyweight tools stubbed."""

    def setUp(self) -> None:
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary_directory.name)
        self.bin_root = self.root / "bin"
        self.bin_root.mkdir()
        self.command_log = self.root / "commands.log"
        self.child_environment_log = self.root / "children.log"
        self.jazz_bin = self.root / "jazz"
        self.jazz_bin.write_text("#!/bin/bash\nexit 0\n", encoding="utf-8")
        self.jazz_bin.chmod(0o755)
        for command in ("actionlint", "hlint", "weeder", "nix", "python3", "pnpm", "cmp"):
            self.write_stub(command)
        # Artifact verification has its own tests; these fixtures let the shell
        # reach every command without building compiler or release artifacts.
        for name in ("website/build/index.html", "dist-newstyle/sdist/jazz.tar.gz", "result"):
            path = self.root / name
            path.parent.mkdir(parents=True, exist_ok=True)
            path.touch()
        (self.root / "docs").mkdir()
        self.write_bash_stub()
        self.write_cabal_stub()
        self.write_git_stub()

    def tearDown(self) -> None:
        self.temporary_directory.cleanup()

    def write_stub(self, command: str) -> None:
        path = self.bin_root / command
        path.write_text(
            "#!/bin/bash\n"
            f'printf \'{command} %s\\n\' "$*" >>"$JAZZ_TEST_COMMAND_LOG"\n'
            f'if [[ "${{JAZZ_TEST_FAIL_COMMAND-}}" == "{command}" ]]; then exit 79; fi\n'
            'if [[ "${JAZZ_TEST_REAL_INLINE_PYTHON-}" == 1 && "${1-}" == - ]]; then\n'
            '  exec "$JAZZ_TEST_PYTHON" "$@"\n'
            "fi\n",
            encoding="utf-8",
        )
        path.chmod(0o755)

    def write_bash_stub(self) -> None:
        path = self.bin_root / "bash"
        path.write_text(
            "#!/bin/bash\n"
            'printf \'bash %s\\n\' "$*" >>"$JAZZ_TEST_COMMAND_LOG"\n'
            'printf \'%s|%s|%s|%s\\n\' "$1" "${JAZZ_CABAL_JOBS-}" '
            '"${JAZZ_NIX_JOBS-}" "${JAZZ_NIX_CORES-}" >>"$JAZZ_TEST_CHILD_ENV_LOG"\n'
            'if [[ "${JAZZ_TEST_FAIL_COMMAND-}" == "${1-}" ]]; then exit 79; fi\n'
            'if [[ "${JAZZ_TEST_EXECUTE_EXAMPLES:-}" == 1 '
            '&& "${1:-}" == scripts/check-examples.sh ]]; then\n'
            "  shift\n"
            '  /bin/bash "$JAZZ_TEST_CHECK_EXAMPLES" "$@"\n'
            "fi\n",
            encoding="utf-8",
        )
        path.chmod(0o755)

    def write_cabal_stub(self) -> None:
        path = self.bin_root / "cabal"
        path.write_text(
            "#!/bin/bash\n"
            'printf \'cabal %s\\n\' "$*" >>"$JAZZ_TEST_COMMAND_LOG"\n'
            'if [[ "${JAZZ_TEST_FAIL_COMMAND-}" == cabal ]]; then exit 79; fi\n'
            "if [[ \"$*\" == 'list-bin jazz' ]]; then\n"
            "  printf '%s\\n' \"$JAZZ_TEST_JAZZ_BIN\"\n"
            "fi\n",
            encoding="utf-8",
        )
        path.chmod(0o755)

    def write_git_stub(self) -> None:
        path = self.bin_root / "git"
        path.write_text(
            "#!/bin/bash\n"
            "if [[ \"$*\" == *'rev-parse --show-toplevel'* ]]; then\n"
            "  printf '%s\\n' \"$JAZZ_TEST_ROOT\"\n"
            "else\n"
            '  printf \'git %s\\n\' "$*" >>"$JAZZ_TEST_COMMAND_LOG"\n'
            "fi\n",
            encoding="utf-8",
        )
        path.chmod(0o755)

    def run_main(self, **overrides: str) -> subprocess.CompletedProcess[str]:
        return self.run_script(MAIN_FUNCTIONAL_SCRIPT, **overrides)

    def run_script(self, script: Path, **overrides: str) -> subprocess.CompletedProcess[str]:
        self.command_log.unlink(missing_ok=True)
        self.child_environment_log.unlink(missing_ok=True)
        environment = {
            "PATH": f"{self.bin_root}:/usr/bin:/bin",
            "JAZZ_TEST_COMMAND_LOG": str(self.command_log),
            "JAZZ_TEST_PYTHON": sys.executable,
            "JAZZ_TEST_CHECK_EXAMPLES": str(CHECK_EXAMPLES_SCRIPT),
            "JAZZ_TEST_JAZZ_BIN": str(self.jazz_bin),
            "JAZZ_TEST_ROOT": str(self.root),
            "JAZZ_TEST_CHILD_ENV_LOG": str(self.child_environment_log),
            "JAZZ_ARTIFACT_ROOT": tempfile.mkdtemp(dir=self.root),
            "JAZZ_BENCHMARK_LABEL": "test",
            "JAZZ_RELEASE_VERSION": "0.1.0-alpha.1",
            **overrides,
        }
        return subprocess.run(
            ["/bin/bash", str(script)],
            text=True,
            capture_output=True,
            check=False,
            env=environment,
        )

    def logged_commands(self) -> list[str]:
        if not self.command_log.exists():
            return []
        return self.command_log.read_text(encoding="utf-8").splitlines()

    def test_default_runs_the_complete_authoritative_main_gate(self) -> None:
        result = self.run_main()

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.logged_commands(),
            [
                "pnpm --dir website install --frozen-lockfile",
                "actionlint ",
                COMPILER_LINT,
                "cabal build all --jobs=1",
                "cabal test all --test-show-details=direct --jobs=1",
                "cabal check",
                "cabal list-bin jazz",
                f"bash scripts/check-examples.sh --jazz-bin {self.jazz_bin}",
                f"bash scripts/check-public-docs.sh --jazz-bin {self.jazz_bin}",
                "python3 scripts/test-check-ci-policy.py",
                "python3 scripts/release/test-verify-artifacts.py",
                "bash scripts/check-docs.sh",
                "git diff --check",
                "nix flake check --max-jobs 1 --cores 1",
            ],
        )

    def test_worker_counts_expand_into_cabal_and_nix_commands(self) -> None:
        result = self.run_main(
            JAZZ_CABAL_JOBS="4",
            JAZZ_NIX_JOBS="2",
            JAZZ_NIX_CORES="3",
        )

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        commands = self.logged_commands()
        for expected_command in (
            "cabal build all --jobs=4",
            "cabal test all --test-show-details=direct --jobs=4",
            "nix flake check --max-jobs 2 --cores 3",
        ):
            with self.subTest(expected_command=expected_command):
                self.assertIn(expected_command, commands)

    def test_low_memory_runs_bounded_compiler_and_repository_without_nix(self) -> None:
        result = self.run_main(JAZZ_MAIN_PHASE="low-memory")

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.logged_commands(),
            [
                "pnpm --dir website install --frozen-lockfile",
                "actionlint ",
                COMPILER_LINT,
                "cabal build all --jobs=1",
                "cabal test all --test-show-details=direct --jobs=1",
                "cabal check",
                "cabal list-bin jazz",
                f"bash scripts/check-examples.sh --jazz-bin {self.jazz_bin}",
                f"bash scripts/check-public-docs.sh --jazz-bin {self.jazz_bin}",
                "python3 scripts/test-check-ci-policy.py",
                "python3 scripts/release/test-verify-artifacts.py",
                "bash scripts/check-docs.sh",
                "git diff --check",
            ],
        )
        self.assertIn("low-memory verification omits the Nix flake check", result.stderr)

    def test_compiler_phase_runs_only_bounded_compiler_commands(self) -> None:
        result = self.run_main(JAZZ_MAIN_PHASE="compiler")

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.logged_commands(),
            [
                "pnpm --dir website install --frozen-lockfile",
                COMPILER_LINT,
                "cabal build all --jobs=1",
                "cabal test all --test-show-details=direct --jobs=1",
                "cabal check",
                "cabal list-bin jazz",
                f"bash scripts/check-examples.sh --jazz-bin {self.jazz_bin}",
                f"bash scripts/check-public-docs.sh --jazz-bin {self.jazz_bin}",
            ],
        )

    def test_compiler_phase_executes_examples_with_the_prebuilt_binary(self) -> None:
        result = self.run_main(
            JAZZ_MAIN_PHASE="compiler",
            JAZZ_TEST_EXECUTE_EXAMPLES="1",
        )

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        commands = self.logged_commands()
        self.assertEqual(
            [command for command in commands if command.startswith("cabal ")],
            [
                "cabal build all --jobs=1",
                "cabal test all --test-show-details=direct --jobs=1",
                "cabal check",
                "cabal list-bin jazz",
            ],
        )
        self.assertIn(
            f"bash scripts/check-examples.sh --jazz-bin {self.jazz_bin}",
            commands,
        )
        self.assertIn(
            f"python3 {REPOSITORY_ROOT}/scripts/check-examples.py "
            f"{REPOSITORY_ROOT} --jazz-bin {self.jazz_bin}",
            commands,
        )
        self.assertFalse(any(cmd.startswith("python3 ") and "check-public-docs.py" in cmd for cmd in commands))

    def test_repository_phase_runs_only_repository_commands(self) -> None:
        result = self.run_main(JAZZ_MAIN_PHASE="repository")

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.logged_commands(),
            [
                "pnpm --dir website install --frozen-lockfile",
                "actionlint ",
                "python3 scripts/test-check-ci-policy.py",
                "python3 scripts/release/test-verify-artifacts.py",
                "bash scripts/check-docs.sh",
                "git diff --check",
            ],
        )
        self.assertIn(
            "repository verification omits executable Jazz example checks",
            result.stderr,
        )

    def test_nix_phase_runs_only_one_bounded_flake_check(self) -> None:
        result = self.run_main(JAZZ_MAIN_PHASE="nix")

        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(
            self.logged_commands(),
            ["nix flake check --max-jobs 1 --cores 1"],
        )

    def test_invalid_phase_and_job_values_fail_before_work(self) -> None:
        invalid_environments = (
            {"JAZZ_MAIN_PHASE": "unknown"},
            {"JAZZ_CABAL_JOBS": "0"},
            {"JAZZ_NIX_JOBS": "many"},
            {"JAZZ_NIX_CORES": ""},
        )
        for invalid_environment in invalid_environments:
            with self.subTest(invalid_environment=invalid_environment):
                if self.command_log.exists():
                    self.command_log.unlink()
                result = self.run_main(**invalid_environment)
                self.assertNotEqual(result.returncode, 0)
                self.assertEqual(self.logged_commands(), [])

    def test_quality_worker_count_rejects_zero_padded_zero_before_work(self) -> None:
        script = REPOSITORY_ROOT / "scripts/ci/haskell-quality.sh"
        for invalid in ("00", "000"):
            with self.subTest(invalid=invalid):
                result = self.run_script(script, JAZZ_CABAL_JOBS=invalid)
                self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
                self.assertEqual(self.logged_commands(), [])
        result = self.run_script(script, JAZZ_CABAL_JOBS="004")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertTrue(any("--jobs=004" in command for command in self.logged_commands()))

    def test_production_weeds_stop_before_test_roots_enter_the_graph(self) -> None:
        weeder = self.bin_root / "weeder"
        with weeder.open("a", encoding="utf-8") as stub:
            stub.write("exit 228\n")

        result = self.run_script(REPOSITORY_ROOT / "scripts/ci/haskell-quality.sh")

        self.assertEqual(result.returncode, 228, result.stdout + result.stderr)
        builds = [line for line in self.logged_commands() if line.startswith("cabal ")]
        self.assertEqual(len(builds), 1, builds)
        self.assertIn("--disable-tests", builds[0].split())
        self.assertIn("--disable-benchmarks", builds[0].split())
        build_directory = next(
            arg.removeprefix("--builddir=")
            for arg in builds[0].split()
            if arg.startswith("--builddir=")
        )
        self.assertFalse(Path(build_directory).exists(), "failed scan leaked its temporary tree")

    def test_worker_limits_in_each_executable_tier(self) -> None:
        tiers = (
            ("scripts/ci/main-functional.sh", 2, ["scripts/check-examples.sh", "scripts/check-public-docs.sh"]),
            ("scripts/ci/fast-compiler.sh", 2, ["scripts/check-examples.sh", "scripts/check-public-docs.sh"]),
            ("scripts/ci/haskell-quality.sh", 3, []),
            ("scripts/check-examples.sh", 1, []),
            ("scripts/ci/determinism.sh", 1, []),
            ("scripts/ci/extended.sh", 6, ["scripts/ci/determinism.sh"]),
            (
                "scripts/ci/release-candidate.sh",
                0,
                ["scripts/ci/main-functional.sh", "scripts/ci/extended.sh"],
            ),
        )
        for path, command_count, children in tiers:
            for overrides in ({}, {"JAZZ_CABAL_JOBS": "4"}):
                with self.subTest(path=path, overrides=overrides):
                    jobs = overrides.get("JAZZ_CABAL_JOBS", "1")
                    result = self.run_script(REPOSITORY_ROOT / path, **overrides)
                    self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                    commands = [
                        command
                        for command in self.logged_commands()
                        if command.startswith("cabal ")
                        and {"build", "test", "bench"}.intersection(command.split())
                    ]
                    self.assertEqual(len(commands), command_count, commands)
                    for command in commands:
                        self.assertIn(f"--jobs={jobs}", command.split())
                    environments = (
                        dict(
                            line.split("|", 1)
                            for line in self.child_environment_log.read_text().splitlines()
                        )
                        if children
                        else {}
                    )
                    for child in children:
                        self.assertEqual(environments[child].split("|")[0], jobs)
            for invalid in ("", "0", "many"):
                with self.subTest(path=path, invalid=invalid):
                    result = self.run_script(REPOSITORY_ROOT / path, JAZZ_CABAL_JOBS=invalid)
                    self.assertEqual(result.returncode, 2, result.stdout + result.stderr)
                    self.assertEqual(self.logged_commands(), [])

    def test_fast_checks_the_focused_components_and_requested_diff(self) -> None:
        result = self.run_script(
            REPOSITORY_ROOT / "scripts/ci/fast-compiler.sh", JAZZ_DIFF_BASE="base"
        )
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        commands = self.logged_commands()
        self.assertLess(commands.index(COMPILER_LINT), commands.index("cabal build all --jobs=1"))
        tests = next(
            command.split()[2:] for command in commands if command.startswith("cabal test ")
        )
        self.assertEqual(
            set(arg for arg in tests if not arg.startswith("--")),
            {
                "cli-spec",
                "generated-invariants-spec",
                "runtime-observation-spec",
                "warning-config-spec",
                "structured-error-diagnostics-spec",
                "diagnostic-catalog-spec",
                "signature-rendering-spec",
                "loader-spec",
                "module-resolution-spec",
                "module-exports-spec",
                "module-pipeline-contract-spec",
                "prelude-loading-spec",
                "stdlib-spec",
                "parser-foundation-spec",
                "binding-signature-coherence-spec",
                "effect-marker-semantics-spec",
                "runtime-semantics-spec",
                "repository-audit-spec",
            },
        )
        self.assertIn("--test-show-details=direct", tests)
        self.assertIn("python3 scripts/release/test-verify-artifacts.py", commands)
        self.assertIn("git diff --check base...HEAD", commands)
        self.assertLess(
            commands.index("pnpm --dir website install --frozen-lockfile"),
            commands.index(f"bash scripts/check-public-docs.sh --jazz-bin {self.jazz_bin}"),
        )
        result = self.run_main(JAZZ_DIFF_BASE="base")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn("git diff --check base...HEAD", self.logged_commands())

    def test_tier_failures_stop_later_work(self) -> None:
        for script, commands in (
            (
                "main-functional.sh",
                [
                    "pnpm",
                    "actionlint",
                    "hlint",
                    "cabal",
                    "scripts/check-examples.sh",
                    "scripts/check-public-docs.sh",
                    "python3",
                    "scripts/check-docs.sh",
                    "nix",
                ],
            ),
            (
                "fast-compiler.sh",
                [
                    "actionlint", "hlint", "cabal", "python3", "pnpm",
                    "scripts/check-examples.sh", "scripts/check-public-docs.sh",
                ],
            ),
            ("extended.sh", ["cabal", "python3", "cmp", "scripts/ci/determinism.sh"]),
            (
                "release-candidate.sh",
                [
                    "python3",
                    "scripts/ci/main-functional.sh",
                    "pnpm",
                    "scripts/check-website.sh",
                    "scripts/ci/extended.sh",
                    "cabal",
                    "nix",
                ],
            ),
        ):
            for command in commands:
                with self.subTest(script=script, command=command):
                    result = self.run_script(
                        REPOSITORY_ROOT / "scripts/ci" / script, JAZZ_TEST_FAIL_COMMAND=command
                    )
                    self.assertEqual(result.returncode, 79, result.stdout + result.stderr)
                    self.assertTrue(
                        self.logged_commands()[-1].startswith(
                            ("bash " if "/" in command else "") + command
                        ),
                        self.logged_commands(),
                    )

    def test_release_candidate_reuses_ordinary_setup_and_builds_the_site_once(self) -> None:
        result = self.run_script(REPOSITORY_ROOT / "scripts/ci/release-candidate.sh")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        commands = self.logged_commands()
        self.assertEqual(
            [command for command in commands if command.startswith(("bash scripts/", "pnpm "))],
            [
                "bash scripts/ci/main-functional.sh",
                "pnpm --dir website run clear",
                "bash scripts/check-website.sh",
                "bash scripts/ci/extended.sh",
            ],
        )

    def test_extended_rejects_reused_evidence_before_running_tools(self) -> None:
        evidence = self.root / "reused"
        evidence.mkdir()
        (evidence / "old.txt").write_text("old evidence")
        result = self.run_script(
            REPOSITORY_ROOT / "scripts/ci/extended.sh", JAZZ_ARTIFACT_ROOT=str(evidence)
        )
        self.assertNotEqual(result.returncode, 0)
        self.assertIn("artifact root must be empty", result.stderr)
        self.assertEqual(self.logged_commands(), [])

    def test_release_evidence_is_outside_the_final_artifacts(self) -> None:
        for evidence, final in (
            ("same", "same"),
            ("parent/child", "parent"),
            ("parent", "parent/child"),
        ):
            with self.subTest(evidence=evidence, final=final):
                result = self.run_script(
                    REPOSITORY_ROOT / "scripts/ci/release-candidate.sh",
                    JAZZ_TEST_REAL_INLINE_PYTHON="1",
                    JAZZ_ARTIFACT_ROOT=str(self.root / evidence),
                    JAZZ_RELEASE_OUTPUT_ROOT=str(self.root / final),
                )
                self.assertNotEqual(result.returncode, 0)
                self.assertIn("outside the final release directory", result.stderr)
                self.assertEqual(len(self.logged_commands()), 1)

    def test_determinism_runs_and_compares_distinct_observations(self) -> None:
        self.jazz_bin.write_text(
            '#!/bin/bash\nprintf "jazz %s\\n" "$*" >>"$JAZZ_TEST_COMMAND_LOG"\n'
        )
        result = self.run_script(REPOSITORY_ROOT / "scripts/ci/determinism.sh")
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        commands = self.logged_commands()
        jazz = [cmd for cmd in commands if cmd.startswith("jazz ")]
        self.assertEqual(len(jazz), 4)
        self.assertEqual(sum("--runtime-stats=json" in cmd for cmd in jazz), 2)
        profiles = [
            cmd.split("--runtime-profile=", 1)[1].split()[0]
            for cmd in jazz
            if "--runtime-profile=" in cmd
        ]
        self.assertEqual(len(set(profiles)), 2)
        pairs = [cmd.split()[1:] for cmd in commands if cmd.startswith("cmp ")]
        self.assertEqual(len(pairs), 5)
        self.assertEqual(len({item for pair in pairs for item in pair}), 10)
        self.assertTrue(all(left != right for left, right in pairs))

    def test_extended_normalizes_evidence_validates_results_and_hashes_the_manifest(self) -> None:
        from textwrap import dedent
        import hashlib

        self.write_stub("python3")
        # Keep Python and cmp real; only simulate the expensive Cabal producer.
        (self.bin_root / "cmp").unlink()
        (self.bin_root / "cabal").write_text(
            f"#!{sys.executable}\n"
            + dedent(
                """\
            import json
            import os
            import sys
            from pathlib import Path
            args = sys.argv[1:]
            for arg in args:
                if arg.startswith("--test-log="):
                    log = Path(arg.split("=", 1)[1].replace("$test-suite", "program-corpus-spec"))
                    log.parent.mkdir(parents=True, exist_ok=True)
                    changed = "program-corpus-spec" in args and os.environ["JAZZ_TEST_EVIDENCE_CASE"] == "corpus"
                    log.write_text("unstable timing\\nPASS: " + ("different" if changed else "same") + "\\nAll ProgramCorpus tests passed.\\n")
            if "bench" in args:
                root = next(arg.split("--result-root=", 1)[1] for arg in args if "--result-root=" in arg)
                label = os.environ["JAZZ_BENCHMARK_LABEL"]
                run = Path(root) / label / "run"
                run.mkdir(parents=True)
                (run / "environment.json").write_text(json.dumps({"schema_version": 2, "run_id": "run", "environment_label": label}))
                (run / "results.csv").write_text("" if os.environ["JAZZ_TEST_EVIDENCE_CASE"] == "benchmark" else "header\\nvalue\\n")
        """
            )
        )
        for case in ("corpus", "benchmark", "valid"):
            with self.subTest(case=case):
                evidence = Path(tempfile.mkdtemp(dir=self.root))
                result = self.run_script(
                    REPOSITORY_ROOT / "scripts/ci/extended.sh",
                    JAZZ_ARTIFACT_ROOT=str(evidence),
                    JAZZ_TEST_REAL_INLINE_PYTHON="1",
                    JAZZ_TEST_EVIDENCE_CASE=case,
                )
                manifest = evidence / "manifest.json"
                if case != "valid":
                    self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
                    self.assertFalse(manifest.exists())
                    continue
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertEqual(
                    (evidence / "corpus/pass-one.txt").read_text(),
                    "PASS: same\nAll ProgramCorpus tests passed.\n",
                )
                expected = [
                    {
                        "path": path.relative_to(evidence).as_posix(),
                        "sha256": hashlib.sha256(path.read_bytes()).hexdigest(),
                    }
                    for path in sorted(evidence.rglob("*"))
                    if path.is_file() and path != manifest
                ]
                self.assertEqual(len(expected), 4)
                self.assertEqual(
                    json.loads(manifest.read_text()), {"schema_version": 1, "artifacts": expected}
                )

    def test_nested_nix_invocations_receive_features_without_losing_existing_config(self) -> None:
        with (self.bin_root / "nix").open("a") as stub:
            stub.write('printf "NIX_CONFIG=%s\\n" "$NIX_CONFIG" >&2\n')
        for script in ("main-functional.sh", "release-candidate.sh"):
            with self.subTest(script=script):
                result = self.run_script(
                    REPOSITORY_ROOT / "scripts/ci" / script, NIX_CONFIG="keep-existing = true"
                )
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertIn("keep-existing = true", result.stderr)
                self.assertIn("extra-experimental-features = nix-command flakes", result.stderr)


class CheckExamplesScriptTests(unittest.TestCase):
    """Exercise the prebuilt-binary paths without invoking real tools."""

    def setUp(self) -> None:
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary_directory.name)
        self.bin_root = self.root / "bin"
        self.bin_root.mkdir()
        self.cabal_log = self.root / "cabal.log"
        self.jazz_bin = self.root / "jazz"
        self.jazz_bin.write_text("", encoding="utf-8")

        python_stub = self.bin_root / "python3"
        python_stub.write_text("#!/bin/bash\nexit 0\n", encoding="utf-8")
        python_stub.chmod(0o755)

        cabal_stub = self.bin_root / "cabal"
        cabal_stub.write_text(
            "#!/bin/bash\n" 'printf \'cabal %s\\n\' "$*" >>"$JAZZ_TEST_CABAL_LOG"\n' "exit 97\n",
            encoding="utf-8",
        )
        cabal_stub.chmod(0o755)

    def tearDown(self) -> None:
        self.temporary_directory.cleanup()

    def run_check(self, *arguments: str) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            ["/bin/bash", str(CHECK_EXAMPLES_SCRIPT), *arguments],
            text=True,
            capture_output=True,
            check=False,
            env={
                "PATH": f"{self.bin_root}:/usr/bin:/bin",
                "JAZZ_TEST_CABAL_LOG": str(self.cabal_log),
            },
        )

    def test_both_prebuilt_binary_forms_make_zero_cabal_calls(self) -> None:
        argument_forms = (
            ("--jazz-bin", str(self.jazz_bin)),
            (f"--jazz-bin={self.jazz_bin}",),
        )
        for arguments in argument_forms:
            with self.subTest(arguments=arguments):
                if self.cabal_log.exists():
                    self.cabal_log.unlink()
                result = self.run_check(*arguments)
                self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
                self.assertFalse(self.cabal_log.exists())


class WorkflowBehaviorTests(unittest.TestCase):
    """Exercise committed inline workflow shell with real assertions and files."""

    def run_shell(
        self, script: str, root: Path, **environment: str
    ) -> subprocess.CompletedProcess[str]:
        import os

        return subprocess.run(
            ["bash", "-euo", "pipefail", "-c", script],
            cwd=root,
            env={**os.environ, **environment},
            text=True,
            capture_output=True,
        )

    def test_pr_gate_accepts_exactly_the_two_legitimate_result_combinations(self) -> None:
        from itertools import product

        script = WORKFLOWS["ci-pr.yml"]["jobs"]["pr-gate"]["steps"][0]["run"]
        statuses = ("success", "failure", "cancelled", "skipped")
        for changes, docs, required, compiler in product(
            statuses, statuses, ("true", "false", "unknown"), statuses
        ):
            with self.subTest(changes=changes, docs=docs, required=required, compiler=compiler):
                result = self.run_shell(
                    script,
                    REPOSITORY_ROOT,
                    CHANGES_RESULT=changes,
                    DOCS_RESULT=docs,
                    COMPILER_REQUIRED=required,
                    COMPILER_RESULT=compiler,
                )
                accepted = changes == docs == "success" and (
                    (required == "true" and compiler == "success")
                    or (required == "false" and compiler == "skipped")
                )
                self.assertEqual(result.returncode == 0, accepted, result.stdout + result.stderr)

    def test_log_staging_preserves_paths_and_excludes_build_outputs(self) -> None:
        steps = WORKFLOWS["ci-main.yml"]["jobs"]["ordinary"]["steps"]
        clear = next(step["run"] for step in steps if step.get("id") == "clear-logs")
        collect = next(step["run"] for step in steps if step.get("id") == "collect-logs")
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            for name in (
                "dist-newstyle/a/test.log",
                "dist-newstyle/b/test.log",
                "dist-newstyle/a/code.o",
            ):
                target = root / name
                target.parent.mkdir(parents=True, exist_ok=True)
                target.write_text(name)
            result = self.run_shell(clear, root)
            self.assertEqual(result.returncode, 0, result.stderr)
            self.assertEqual(
                sorted(path.name for path in (root / "dist-newstyle").rglob("*") if path.is_file()),
                ["code.o"],
            )
            for name in ("a/test.log", "b/test.log"):
                (root / "dist-newstyle" / name).write_text(name)
            (root / "dist-newstyle" / "linked.log").symlink_to(root / "dist-newstyle/a/code.o")
            result = self.run_shell(collect, root)
            self.assertEqual(result.returncode, 0, result.stderr)
            staged = root / "artifacts/ordinary-test-logs"
            files = {
                path.relative_to(staged).as_posix(): path.read_text()
                for path in staged.rglob("*")
                if path.is_file()
            }
            self.assertEqual(
                files,
                {
                    "dist-newstyle/a/test.log": "a/test.log",
                    "dist-newstyle/b/test.log": "b/test.log",
                },
            )
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            self.assertEqual(self.run_shell(collect, root).returncode, 0)
            self.assertEqual(list((root / "artifacts/ordinary-test-logs").iterdir()), [])
        with tempfile.TemporaryDirectory() as temporary:
            root = Path(temporary)
            (root / "artifacts").mkdir()
            (root / "artifacts/ordinary-test-logs").touch()
            self.assertNotEqual(self.run_shell(collect, root).returncode, 0)

    def test_generated_release_paths_are_ignored_by_git(self) -> None:
        paths = ["artifacts/release/fixture.tar.gz", "result"]
        result = subprocess.run(
            ["git", "check-ignore", "--no-index", *paths],
            cwd=REPOSITORY_ROOT,
            text=True,
            capture_output=True,
        )
        self.assertEqual(result.returncode, 0, result.stderr)
        self.assertEqual(result.stdout.splitlines(), paths)

    def test_release_selects_the_requested_version_and_rejects_invalid_versions(self) -> None:
        steps = WORKFLOWS["release.yml"]["jobs"]["release"]["steps"]
        resolve = next(step for step in steps if "EVENT_NAME" in step.get("env", {}))
        self.assertEqual(
            resolve["env"],
            {
                "EVENT_NAME": "${{ github.event_name }}",
                "DISPATCH_VERSION": "${{ inputs.version }}",
                "TAG_NAME": "${{ github.ref_name }}",
            },
        )
        for event, dispatch, tag, expected in (
            ("workflow_dispatch", "0.1.0-alpha.1", "main", "0.1.0-alpha.1"),
            ("push", "", "v0.2.0-alpha.3", "0.2.0-alpha.3"),
            ("workflow_dispatch", "0.1.0", "v0.1.0-alpha.1", None),
            ("push", "0.1.0-alpha.1", "v1.0.0", None),
            ("workflow_dispatch", "0.1.0-alpha.1\nINJECT=value", "main", None),
        ):
            with self.subTest(
                event=event, dispatch=dispatch, tag=tag
            ), tempfile.TemporaryDirectory() as temporary:
                root = Path(temporary)
                environment = root / "environment"
                result = self.run_shell(
                    resolve["run"],
                    root,
                    EVENT_NAME=event,
                    DISPATCH_VERSION=dispatch,
                    TAG_NAME=tag,
                    GITHUB_ENV=str(environment),
                )
                self.assertEqual(result.returncode == 0, expected is not None, result.stderr)
                if expected:
                    self.assertEqual(environment.read_text(), f"JAZZ_RELEASE_VERSION={expected}\n")
                else:
                    self.assertFalse(environment.exists())


class CiPolicyCheckerTests(unittest.TestCase):
    def setUp(self) -> None:
        self.temporary = tempfile.TemporaryDirectory()
        self.root = Path(self.temporary.name)
        self.workflows = deepcopy(WORKFLOWS)
        for name in ("fast-compiler.sh", "main-functional.sh", "extended.sh"):
            target = self.root / "scripts/ci" / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text((REPOSITORY_ROOT / "scripts/ci" / name).read_text())

    def tearDown(self) -> None:
        self.temporary.cleanup()

    def run_checker(self) -> subprocess.CompletedProcess[str]:
        directory = self.root / ".github/workflows"
        directory.mkdir(parents=True, exist_ok=True)
        # JSON is YAML: this also exercises flow mappings, alternate key order,
        # and quoted keys without a second serialization dependency.
        for name, workflow in self.workflows.items():
            (directory / name).write_text(json.dumps(workflow))
        return subprocess.run(
            ["node", str(CHECKER), str(self.root)], text=True, capture_output=True
        )

    def assert_policy(self, accepted: bool, detail: str = "") -> None:
        result = self.run_checker()
        self.assertEqual(result.returncode == 0, accepted, result.stdout + result.stderr)
        if detail:
            self.assertIn(detail, result.stderr)

    def test_checked_in_policy_and_flow_yaml_are_valid(self) -> None:
        self.assert_policy(True)
        result = subprocess.run(["node", str(CHECKER)], text=True, capture_output=True)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_presentation_and_vendor_details_do_not_define_policy(self) -> None:
        for workflow in self.workflows.values():
            for job in workflow["jobs"].values():
                job["timeout-minutes"] = 90
                for step in job.get("steps", []):
                    step["name"] = "A different description"
                    if step.get("uses", "").startswith(
                        ("actions/cache@", "nix-community/cache-nix-action")
                    ):
                        step["uses"] = "example/cache@" + "a" * 40
        self.assert_policy(True)

    def test_equivalent_trigger_and_command_layouts_are_accepted(self) -> None:
        for triggers in ("pull_request", ["pull_request"], {"pull_request": None}):
            self.workflows["ci-pr.yml"]["on"] = triggers
            self.assert_policy(True)
        for job in self.workflows["ci-main.yml"]["jobs"].values():
            for step in job["steps"]:
                if step.get("id") == "ordinary":
                    step["run"] = "nix   develop  --command bash scripts/ci/main-functional.sh"
                    step["if"] = "${{ success() }}"
        self.assert_policy(True)

    def test_triggers_and_permissions_are_independent_of_yaml_layout(self) -> None:
        mutations = (
            ("ci-pr.yml", "on", {"pull_request_target": None}, "invalid triggers"),
            (
                "ci-main.yml",
                "on",
                {"push": {"branches": ["main", "other"]}, "workflow_dispatch": None},
                "restricted to main",
            ),
            (
                "ci-extended.yml",
                "on",
                {"schedule": [{"cron": "0 0 * * *"}], "workflow_dispatch": None},
                "weekly schedule",
            ),
            (
                "release.yml",
                "on",
                {"push": {"branches": ["main"]}, "workflow_dispatch": None},
                "version tags",
            ),
        )
        for name, key, value, expected in mutations:
            with self.subTest(name=name):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows[name][key] = value
                self.assert_policy(False, expected)
        for name in WORKFLOWS:
            if name not in ("ci-pr.yml", "ci-main.yml", "ci-extended.yml", "release.yml"):
                continue
            with self.subTest(name=name):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows[name]["permissions"]["contents"] = "write"
                self.assert_policy(False, "permissions")
                self.workflows = deepcopy(WORKFLOWS)
                next(iter(self.workflows[name]["jobs"].values()))["permissions"] = {}
                self.assert_policy(False, "permission overrides")

    def test_all_remote_actions_are_pinned_and_checkout_uses_the_event(self) -> None:
        for update, expected in (
            ({"uses": "actions/checkout@v4"}, "immutable commit"),
            ({"with": {"persist-credentials": True}}, "persisted credentials"),
            ({"with": {"persist-credentials": False, "ref": "main"}}, "triggering repository"),
        ):
            with self.subTest(update=update):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows["ci-main.yml"]["jobs"]["ordinary"]["steps"][0].update(update)
                self.assert_policy(False, expected)

    def test_owned_work_is_not_disabled_or_masked(self) -> None:
        for file, job, script in (
            ("ci-pr.yml", "compiler-fast", "fast-compiler.sh"),
            ("ci-main.yml", "ordinary", "main-functional.sh"),
            ("ci-extended.yml", "extended", "extended.sh"),
            ("release.yml", "release", "build-alpha.sh"),
        ):
            for key, value in (
                ("if", False),
                ("continue-on-error", True),
                ("shell", "bash {0}"),
                ("run", "true"),
            ):
                with self.subTest(file=file, key=key):
                    self.workflows = deepcopy(WORKFLOWS)
                    steps = self.workflows[file]["jobs"][job]["steps"]
                    step = next(step for step in steps if script in step.get("run", ""))
                    step[key] = value
                    self.assert_policy(False)

    def test_artifact_uploads_cannot_escape_owned_roots_or_hide_missing_evidence(self) -> None:
        for file, job in (
            ("ci-main.yml", "ordinary"),
            ("ci-extended.yml", "extended"),
            ("release.yml", "release"),
        ):
            for key, value in (
                ("path", "dist-newstyle\n~/.cabal/store"),
                ("if-no-files-found", "ignore"),
                ("retention-days", 0),
                ("name", "anonymous"),
            ):
                if file == "ci-main.yml" and key == "if-no-files-found":
                    continue
                with self.subTest(file=file, key=key):
                    self.workflows = deepcopy(WORKFLOWS)
                    steps = self.workflows[file]["jobs"][job]["steps"]
                    next(
                        step
                        for step in steps
                        if step.get("uses", "").startswith("actions/upload-artifact@")
                    )["with"][key] = value
                    self.assert_policy(False)
            self.workflows = deepcopy(WORKFLOWS)
            steps = self.workflows[file]["jobs"][job]["steps"]
            steps.append(
                deepcopy(
                    next(
                        step
                        for step in steps
                        if step.get("uses", "").startswith("actions/upload-artifact@")
                    )
                )
            )
            self.assert_policy(False, "exactly one")

    def test_required_conditions_and_evidence_order_are_preserved(self) -> None:
        for file, job, role in (
            ("ci-main.yml", "ordinary", "collect-logs"),
            ("ci-extended.yml", "extended", "upload"),
            ("release.yml", "release", "upload"),
        ):
            with self.subTest(file=file):
                self.workflows = deepcopy(WORKFLOWS)
                steps = self.workflows[file]["jobs"][job]["steps"]
                step = next(
                    step
                    for step in steps
                    if step.get("id") == role
                    or (
                        role == "upload"
                        and step.get("uses", "").startswith("actions/upload-artifact@")
                    )
                )
                step["if"] = "always()" if file != "ci-extended.yml" else "success()"
                self.assert_policy(False, "condition" if role == "upload" else "ordinary failure")
        for file, job in (("ci-main.yml", "ordinary"), ("release.yml", "release")):
            self.workflows = deepcopy(WORKFLOWS)
            steps = self.workflows[file]["jobs"][job]["steps"]
            upload = next(
                step
                for step in steps
                if step.get("uses", "").startswith("actions/upload-artifact@")
            )
            steps.remove(upload)
            steps.insert(0, upload)
            self.assert_policy(False, "before uploading")

    def test_gate_and_classification_dependencies_cannot_be_bypassed(self) -> None:
        for job, key, value in (
            ("pr-gate", "needs", ["changes"]),
            ("pr-gate", "if", "success()"),
            ("compiler-fast", "if", True),
            ("docs-and-site", "if", False),
        ):
            with self.subTest(job=job, key=key):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows["ci-pr.yml"]["jobs"][job][key] = value
                self.assert_policy(False)
        self.workflows = deepcopy(WORKFLOWS)
        steps = self.workflows["ci-pr.yml"]["jobs"]["changes"]["steps"]
        step = next(step for step in steps if step.get("id") == "filter")
        step["with"]["filters"] += "  - '!scripts/**'\n"
        self.assert_policy(False, "only documented paths")

    def test_workload_boundaries_cover_added_workflows_and_scripts(self) -> None:
        for token in (
            "cabal bench jazz-bench",
            "program-corpus-spec",
            "bash scripts/ci/extended.sh",
            "bash scripts/ci/main-functional.sh",
        ):
            with self.subTest(token=token):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows["extra.yml"] = {
                    "on": ["pull_request"],
                    "jobs": {"extra": {"steps": [{"run": token}]}},
                }
                self.assert_policy(False, "workload")
        for name, token in (
            ("fast-compiler.sh", "program-corpus-spec"),
            ("main-functional.sh", "scripts/ci/extended.sh"),
        ):
            target = self.root / "scripts/ci" / name
            target.write_text(target.read_text() + f"\nbash {token}\n")
            self.assert_policy(False, "forbidden workload")

    def test_extended_environment_and_advisory_timings_are_preserved(self) -> None:
        for key, value in (("JAZZ_ARTIFACT_ROOT", "dist-newstyle"), ("JAZZ_BENCHMARK_LABEL", "")):
            self.workflows = deepcopy(WORKFLOWS)
            self.workflows["ci-extended.yml"]["jobs"]["extended"]["env"][key] = value
            self.assert_policy(False)
        self.workflows = deepcopy(WORKFLOWS)
        steps = self.workflows["ci-extended.yml"]["jobs"]["extended"]["steps"]
        next(step for step in steps if step.get("id") == "extended")["env"] = {
            "JAZZ_ARTIFACT_ROOT": "another-root"
        }
        self.assert_policy(False, "must not override")
        self.workflows = deepcopy(WORKFLOWS)
        self.workflows["ci-extended.yml"]["jobs"]["extended"]["steps"].append(
            {"run": "check-benchmark-regression-threshold"}
        )
        self.assert_policy(False, "timings are advisory")

    def test_concurrency_and_finite_work_are_preserved(self) -> None:
        for file in ("ci-pr.yml", "ci-main.yml", "ci-extended.yml", "release.yml"):
            for key, value in (
                ("group", "wrong"),
                ("cancel-in-progress", file not in ("ci-pr.yml", "ci-main.yml")),
            ):
                self.workflows = deepcopy(WORKFLOWS)
                self.workflows[file]["concurrency"][key] = value
                self.assert_policy(False, "concurrency" if key == "group" else "cancellation")
            self.workflows = deepcopy(WORKFLOWS)
            next(iter(self.workflows[file]["jobs"].values()))["timeout-minutes"] = 0
            self.assert_policy(False, "bounded timeout")


if __name__ == "__main__":
    unittest.main()
