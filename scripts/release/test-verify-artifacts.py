#!/usr/bin/env python3
"""Behavior tests for Jazz alpha release artifact verification."""

from __future__ import annotations

import hashlib
import io
import json
import os
import runpy
import shutil
import subprocess
import sys
import tarfile
import tempfile
import unittest
from pathlib import Path


VERIFY = Path(__file__).with_name("verify-artifacts.py")
BUILD = Path(__file__).with_name("build-alpha.sh")
VERSION = "0.1.0-alpha.1"
SYSTEM = "aarch64-darwin"
NIX_DEPENDENCY = "/nix/store/bbbbbbbbbbbbbbbbbbbbbbbbbbbbbbbb-runtime-dependency"
NIX_ROOT = "/nix/store/aaaaaaaaaaaaaaaaaaaaaaaaaaaaaaaa-jazz-0.1.0.0"


def evidence_files() -> dict[str, bytes]:
    label = f"release-{VERSION}"
    run_id = "20260801T120000000000Z"
    files = {
        "corpus/pass-one.txt": b"PASS: corpus fixture\nAll ProgramCorpus tests passed.\n",
        "corpus/pass-two.txt": b"PASS: corpus fixture\nAll ProgramCorpus tests passed.\n",
        "determinism/stats-one.stdout": b"720\n",
        "determinism/stats-one.stderr": b'{"runtime":"stats"}\n',
        "determinism/stats-two.stdout": b"720\n",
        "determinism/stats-two.stderr": b'{"runtime":"stats"}\n',
        "determinism/profile-one.stdout": b"720\n",
        "determinism/profile-one.stderr": b"",
        "determinism/profile-one.speedscope.json": b'{"$schema":"speedscope"}\n',
        "determinism/profile-two.stdout": b"720\n",
        "determinism/profile-two.stderr": b"",
        "determinism/profile-two.speedscope.json": b'{"$schema":"speedscope"}\n',
        f"benchmarks/{label}/{run_id}/results.csv": b"case,mean_seconds\nfactorial,0.012\n",
        f"benchmarks/{label}/{run_id}/environment.json": (
            json.dumps(
                {
                    "schema_version": 2,
                    "run_id": run_id,
                    "environment_label": label,
                    "time_mode": "cpu",
                    "run_timestamp": "2026-08-01T12:00:00Z",
                },
                sort_keys=True,
            ).encode("utf-8")
            + b"\n"
        ),
    }
    manifest = {
        "schema_version": 1,
        "artifacts": [
            {"path": path, "sha256": hashlib.sha256(contents).hexdigest()}
            for path, contents in sorted(files.items())
        ],
    }
    files["manifest.json"] = json.dumps(manifest, sort_keys=True).encode("utf-8") + b"\n"
    return files


def refresh_evidence_manifest(files: dict[str, bytes]) -> None:
    manifest = {
        "schema_version": 1,
        "artifacts": [
            {"path": path, "sha256": hashlib.sha256(contents).hexdigest()}
            for path, contents in sorted(files.items())
            if path != "manifest.json"
        ],
    }
    files["manifest.json"] = json.dumps(manifest, sort_keys=True).encode("utf-8") + b"\n"


class ArtifactVerifierTests(unittest.TestCase):
    @classmethod
    def setUpClass(cls) -> None:
        if shutil.which("nix-store") is None:
            raise unittest.SkipTest("nix-store is required for release verifier fixtures")
        temporary_parent = "/private/tmp" if Path("/private/tmp").is_dir() else None
        with tempfile.TemporaryDirectory(dir=temporary_parent) as temporary_directory:
            fixture_root = Path(temporary_directory)
            store_root = fixture_root / "store"
            payload = fixture_root / "jazz-verifier-fixture"
            (payload / "bin").mkdir(parents=True)
            jazz = payload / "bin/jazz"
            jazz.write_text("#!/usr/bin/env bash\n", encoding="utf-8")
            jazz.chmod(0o755)
            added = subprocess.run(
                [
                    "nix-store",
                    "--store",
                    f"local?root={store_root}",
                    "--add",
                    str(payload),
                ],
                text=True,
                capture_output=True,
                check=True,
            )
            cls.nix_root = added.stdout.strip()
            exported = subprocess.run(
                [
                    "nix-store",
                    "--store",
                    f"local?root={store_root}",
                    "--export",
                    cls.nix_root,
                ],
                capture_output=True,
                check=True,
            )
            cls.nix_export = exported.stdout

            non_jazz_payload = fixture_root / "not-jazz"
            non_jazz_payload.write_text("not a Jazz executable\n", encoding="utf-8")
            non_jazz_added = subprocess.run(
                [
                    "nix-store",
                    "--store",
                    f"local?root={store_root}",
                    "--add",
                    str(non_jazz_payload),
                ],
                text=True,
                capture_output=True,
                check=True,
            )
            cls.non_jazz_root = non_jazz_added.stdout.strip()
            non_jazz_exported = subprocess.run(
                [
                    "nix-store",
                    "--store",
                    f"local?root={store_root}",
                    "--export",
                    cls.non_jazz_root,
                ],
                capture_output=True,
                check=True,
            )
            cls.non_jazz_export = non_jazz_exported.stdout

    def setUp(self) -> None:
        self.temporary_directory = tempfile.TemporaryDirectory()
        self.release_directory = Path(self.temporary_directory.name) / VERSION
        self.release_directory.mkdir()
        self.write_valid_artifact_set()

    def tearDown(self) -> None:
        self.temporary_directory.cleanup()

    def archive(self, name: str, files: dict[str, bytes]) -> Path:
        destination = self.release_directory / name
        with tarfile.open(destination, "w:gz") as archive:
            for member_name, contents in files.items():
                member = tarfile.TarInfo(member_name)
                member.size = len(contents)
                member.mode = 0o644
                archive.addfile(member, io.BytesIO(contents))
        return destination

    def source_files(self) -> dict[str, bytes]:
        return {
            "jazz-0.1.0.0/jazz.cabal": b"name: jazz\nversion: 0.1.0.0\n",
            "jazz-0.1.0.0/flake.nix": b"{}\n",
            "jazz-0.1.0.0/flake.lock": b"{}\n",
            "jazz-0.1.0.0/src/Jazz/Compiler.hs": b"module Jazz.Compiler where\n",
            "jazz-0.1.0.0/app/Main.hs": b"module Main where\n",
            "jazz-0.1.0.0/jazz/Prelude.jz": b"identity = \\(value) -> value.\n",
            "jazz-0.1.0.0/test/Spec.hs": b"module Main where\n",
        }

    def docs_files(self) -> dict[str, bytes]:
        return {
            "index.html": b"<!doctype html><title>Jazz</title>\n",
            "docs/getting-started/overview.html": b"<!doctype html><title>Getting started</title>\n",
            "docs/language/overview.html": b"<!doctype html><title>Language</title>\n",
            "docs/reference/lexical-grammar.html": b"<!doctype html><title>Reference</title>\n",
            "assets/site.js": b";\n",
        }

    def write_valid_artifact_set(self) -> None:
        self.archive(
            f"jazz-{VERSION}-source.tar.gz",
            self.source_files(),
        )
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": self.nix_export,
                "nix-closure/root-store-path": f"{self.nix_root}\n".encode(),
                "nix-closure/store-paths": f"{self.nix_root}\n".encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.archive(
            f"jazz-{VERSION}-docs.tar.gz",
            self.docs_files(),
        )
        self.archive(
            f"jazz-{VERSION}-benchmark-evidence.tar.gz",
            evidence_files(),
        )
        self.write_checksums()

    def write_checksums(self) -> None:
        archive_paths = sorted(self.release_directory.glob("*.tar.gz"), key=lambda path: path.name)
        lines = [f"{hashlib.sha256(path.read_bytes()).hexdigest()}  {path.name}" for path in archive_paths]
        (self.release_directory / "SHA256SUMS").write_text("\n".join(lines) + "\n", encoding="utf-8")

    def run_verifier(
        self, environment: dict[str, str] | None = None
    ) -> subprocess.CompletedProcess[str]:
        return subprocess.run(
            [sys.executable, str(VERIFY), str(self.release_directory)],
            env=environment,
            text=True,
            capture_output=True,
            check=False,
        )

    def assert_rejected(self, expected: str) -> None:
        result = self.run_verifier()
        self.assertNotEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertIn(expected, result.stdout + result.stderr)

    def test_accepts_the_exact_valid_alpha_artifact_set(self) -> None:
        result = self.run_verifier()
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)
        self.assertEqual(result.stdout, f"Verified Jazz alpha artifacts for {VERSION} ({SYSTEM}).\n")

    def test_rejects_a_missing_artifact(self) -> None:
        (self.release_directory / f"jazz-{VERSION}-docs.tar.gz").unlink()
        self.assert_rejected("artifact set does not match the required files")

    def test_rejects_an_unexpected_filename(self) -> None:
        (self.release_directory / "notes.txt").write_text("not an artifact\n", encoding="utf-8")
        self.assert_rejected("artifact set does not match the required files")

    def test_rejects_duplicate_checksum_entries(self) -> None:
        checksums = self.release_directory / "SHA256SUMS"
        first_line = checksums.read_text(encoding="utf-8").splitlines()[0]
        checksums.write_text(checksums.read_text(encoding="utf-8") + first_line + "\n", encoding="utf-8")
        self.assert_rejected("duplicate SHA256SUMS entry")

    def test_rejects_an_incorrect_archive_hash(self) -> None:
        checksums = self.release_directory / "SHA256SUMS"
        lines = checksums.read_text(encoding="utf-8").splitlines()
        lines[0] = "0" * 64 + lines[0][64:]
        checksums.write_text("\n".join(lines) + "\n", encoding="utf-8")
        self.assert_rejected("SHA-256 mismatch")

    def test_rejects_unsafe_archive_paths(self) -> None:
        source_name = f"jazz-{VERSION}-source.tar.gz"
        self.archive(source_name, {"../escape": b"unsafe\n"})
        self.write_checksums()
        self.assert_rejected("unsafe archive member")

    def test_rejects_windows_style_archive_traversal(self) -> None:
        source_name = f"jazz-{VERSION}-source.tar.gz"
        self.archive(source_name, {r"..\escape": b"unsafe\n"})
        self.write_checksums()
        self.assert_rejected("unsafe archive member")

    def test_rejects_source_distribution_output_and_internal_paths(self) -> None:
        source_name = f"jazz-{VERSION}-source.tar.gz"
        self.archive(
            source_name,
            {
                **self.source_files(),
                "jazz-0.1.0.0/.codex/execution/queue.md": b"internal\n",
            },
        )
        self.write_checksums()
        self.assert_rejected("source archive contains forbidden path")

    def test_rejects_source_version_that_differs_from_the_alpha_line(self) -> None:
        source_name = f"jazz-{VERSION}-source.tar.gz"
        self.archive(
            source_name,
            {
                "jazz-0.2.0.0/jazz.cabal": b"name: jazz\nversion: 0.2.0.0\n",
                "jazz-0.2.0.0/src/Jazz/Compiler.hs": b"module Jazz.Compiler where\n",
            },
        )
        self.write_checksums()
        self.assert_rejected("source package version does not match the alpha version")

    def test_rejects_source_without_each_active_tree(self) -> None:
        for root in ("src", "app", "jazz", "test"):
            with self.subTest(root=root):
                files = self.source_files()
                for path in tuple(files):
                    if path.startswith(f"jazz-0.1.0.0/{root}/"):
                        del files[path]
                self.archive(f"jazz-{VERSION}-source.tar.gz", files)
                self.write_checksums()
                self.assert_rejected(
                    f"source archive is missing active {root}/ content"
                )

    def test_rejects_docs_without_the_static_index(self) -> None:
        self.archive(f"jazz-{VERSION}-docs.tar.gz", {"assets/site.js": b";\n"})
        self.write_checksums()
        self.assert_rejected("docs archive is missing index.html")

    def test_rejects_docs_without_each_required_public_route(self) -> None:
        for route in (
            "docs/getting-started/overview.html",
            "docs/language/overview.html",
            "docs/reference/lexical-grammar.html",
        ):
            with self.subTest(route=route):
                files = self.docs_files()
                del files[route]
                self.archive(f"jazz-{VERSION}-docs.tar.gz", files)
                self.write_checksums()
                self.assert_rejected(
                    f"docs archive is missing required public route: {route}"
                )

    def test_rejects_docs_that_violate_the_publication_boundary(self) -> None:
        cases = (
            ("assets/site.js", b"fetch('https://example.com/runtime.js')\n"),
            ("docs/status/index.html", b"<p>.codex/execution/queue.md</p>\n"),
        )
        for path, contents in cases:
            with self.subTest(path=path):
                self.write_valid_artifact_set()
                self.archive(
                    f"jazz-{VERSION}-docs.tar.gz",
                    {**self.docs_files(), path: contents},
                )
                self.write_checksums()
                self.assert_rejected("docs archive violates the publication boundary")
                self.assert_rejected(
                    "non-allowlisted remote URL" if path.endswith(".js") else "internal-only material"
                )

    def test_rejects_an_excessively_compressed_archive(self) -> None:
        docs = self.release_directory / f"jazz-{VERSION}-docs.tar.gz"
        self.archive(
            docs.name,
            {"index.html": b"<!doctype html>\n", "assets/padding.bin": b"0" * (20 * 1024 * 1024)},
        )
        self.write_checksums()
        self.assert_rejected("archive expands beyond its validation limit")

    def test_rejects_a_truncated_gzip_stream(self) -> None:
        docs = self.release_directory / f"jazz-{VERSION}-docs.tar.gz"
        docs.write_bytes(docs.read_bytes()[:-8])
        self.write_checksums()
        self.assert_rejected("archive is not a complete gzip stream")

    def test_rejects_nix_closure_without_its_recorded_root(self) -> None:
        absent_root = "/nix/store/cccccccccccccccccccccccccccccccc-jazz-0.1.0.0"
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": self.nix_export,
                "nix-closure/root-store-path": f"{absent_root}\n".encode(),
                "nix-closure/store-paths": f"{self.nix_root}\n".encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.write_checksums()
        self.assert_rejected("Nix closure root store path is absent")

    def test_rejects_a_corrupt_nix_closure_export(self) -> None:
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": b"not a Nix store export\n",
                "nix-closure/root-store-path": f"{self.nix_root}\n".encode(),
                "nix-closure/store-paths": f"{self.nix_root}\n".encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.write_checksums()
        self.assert_rejected("Nix runtime closure export cannot be imported")

    def test_rejects_nix_root_without_an_executable_jazz(self) -> None:
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": self.non_jazz_export,
                "nix-closure/root-store-path": f"{self.non_jazz_root}\n".encode(),
                "nix-closure/store-paths": f"{self.non_jazz_root}\n".encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.write_checksums()
        self.assert_rejected("Nix closure root does not provide executable bin/jazz")

    def test_rejects_nix_store_paths_not_present_in_the_export(self) -> None:
        advertised_paths = sorted((NIX_DEPENDENCY, self.nix_root))
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": self.nix_export,
                "nix-closure/root-store-path": f"{self.nix_root}\n".encode(),
                "nix-closure/store-paths": ("\n".join(advertised_paths) + "\n").encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.write_checksums()
        self.assert_rejected("Nix closure store paths do not match the imported export")

    def test_accepts_dependency_order_from_nix_import(self) -> None:
        advertised_paths = sorted((NIX_DEPENDENCY, NIX_ROOT))
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": b"fixture accepted by fake importer\n",
                "nix-closure/root-store-path": f"{NIX_ROOT}\n".encode(),
                "nix-closure/store-paths": ("\n".join(advertised_paths) + "\n").encode(),
                "nix-closure/system": f"{SYSTEM}\n".encode(),
            },
        )
        self.write_checksums()
        fake_bin = Path(self.temporary_directory.name) / "fake-bin"
        fake_bin.mkdir()
        fake_nix_store = fake_bin / "nix-store"
        fake_nix_store.write_text(
            f"""#!/usr/bin/env bash
set -euo pipefail
if [[ "$1" == "--store" && "$3" == "--import" ]]; then
  local_store="${{2#local?root=}}"
  mkdir -p "$local_store{NIX_ROOT}/bin"
  printf '#!/usr/bin/env bash\n' > "$local_store{NIX_ROOT}/bin/jazz"
  chmod +x "$local_store{NIX_ROOT}/bin/jazz"
  printf '%s\\n' '{NIX_ROOT}' '{NIX_DEPENDENCY}'
elif [[ "$1" == "--store" && "$3" == "--query" && "$4" == "--requisites" ]]; then
  printf '%s\\n' '{NIX_ROOT}' '{NIX_DEPENDENCY}'
else
  exit 64
fi
""",
            encoding="utf-8",
        )
        os.chmod(fake_nix_store, 0o755)
        environment = os.environ.copy()
        environment["PATH"] = str(fake_bin) + os.pathsep + environment["PATH"]
        result = self.run_verifier(environment)
        self.assertEqual(result.returncode, 0, result.stdout + result.stderr)

    def test_rejects_nix_closure_for_a_different_system(self) -> None:
        self.archive(
            f"jazz-{VERSION}-nix-{SYSTEM}.tar.gz",
            {
                "nix-closure/closure.nar": self.nix_export,
                "nix-closure/root-store-path": f"{self.nix_root}\n".encode(),
                "nix-closure/store-paths": f"{self.nix_root}\n".encode(),
                "nix-closure/system": b"x86_64-linux\n",
            },
        )
        self.write_checksums()
        self.assert_rejected("Nix closure system does not match")

    def test_rejects_duplicate_evidence_manifest_entries(self) -> None:
        files = evidence_files()
        manifest = json.loads(files["manifest.json"])
        manifest["artifacts"].append(dict(manifest["artifacts"][0]))
        files["manifest.json"] = json.dumps(manifest).encode("utf-8")
        self.archive(f"jazz-{VERSION}-benchmark-evidence.tar.gz", files)
        self.write_checksums()
        self.assert_rejected("duplicate artifact manifest path")

    def test_rejects_incorrect_evidence_manifest_hashes(self) -> None:
        files = evidence_files()
        manifest = json.loads(files["manifest.json"])
        manifest["artifacts"][0]["sha256"] = "0" * 64
        files["manifest.json"] = json.dumps(manifest).encode("utf-8")
        self.archive(f"jazz-{VERSION}-benchmark-evidence.tar.gz", files)
        self.write_checksums()
        self.assert_rejected("artifact manifest SHA-256 mismatch")

    def test_rejects_invalid_benchmark_metadata(self) -> None:
        files = evidence_files()
        metadata_name = next(path for path in files if path.endswith("environment.json"))
        metadata = json.loads(files[metadata_name])
        metadata["environment_label"] = "wrong-label"
        files[metadata_name] = json.dumps(metadata).encode("utf-8")
        manifest = {
            "schema_version": 1,
            "artifacts": [
                {"path": path, "sha256": hashlib.sha256(contents).hexdigest()}
                for path, contents in sorted(files.items())
                if path != "manifest.json"
            ],
        }
        files["manifest.json"] = json.dumps(manifest).encode("utf-8")
        self.archive(f"jazz-{VERSION}-benchmark-evidence.tar.gz", files)
        self.write_checksums()
        self.assert_rejected("benchmark environment label does not match its path")

    def test_rejects_mismatched_determinism_evidence(self) -> None:
        pairs = (
            ("determinism/stats-two.stdout", b"721\n", "runtime statistics stdout differs"),
            ("determinism/stats-two.stderr", b'{"runtime":"different"}\n', "runtime statistics stderr differs"),
            ("determinism/profile-two.stdout", b"721\n", "runtime profile stdout differs"),
            ("determinism/profile-two.stderr", b"unexpected\n", "runtime profile stderr differs"),
            (
                "determinism/profile-two.speedscope.json",
                b'{"$schema":"speedscope","different":true}\n',
                "Speedscope profiles differ",
            ),
        )
        for path, replacement, expected in pairs:
            with self.subTest(path=path):
                files = evidence_files()
                files[path] = replacement
                refresh_evidence_manifest(files)
                self.archive(f"jazz-{VERSION}-benchmark-evidence.tar.gz", files)
                self.write_checksums()
                self.assert_rejected(expected)

    def test_rejects_empty_required_determinism_evidence(self) -> None:
        for path in (
            "determinism/stats-one.stdout",
            "determinism/stats-one.stderr",
            "determinism/profile-one.stdout",
            "determinism/profile-one.speedscope.json",
        ):
            with self.subTest(path=path):
                files = evidence_files()
                files[path] = b""
                paired_path = path.replace("one", "two")
                files[paired_path] = b""
                refresh_evidence_manifest(files)
                self.archive(f"jazz-{VERSION}-benchmark-evidence.tar.gz", files)
                self.write_checksums()
                self.assert_rejected("determinism evidence must be nonempty")

    def test_build_alpha_rejects_a_mismatched_line_before_candidate_work(self) -> None:
        repository = Path(self.temporary_directory.name) / "mismatch-repository"
        (repository / "scripts/release").mkdir(parents=True)
        (repository / "scripts/ci").mkdir(parents=True)
        shutil.copy2(BUILD, repository / "scripts/release/build-alpha.sh")
        (repository / ".gitignore").write_text("/artifacts/\n", encoding="utf-8")
        (repository / "jazz.cabal").write_text(
            "name: jazz\nversion: 0.1.0.0\n",
            encoding="utf-8",
        )
        candidate_marker = repository / "artifacts/candidate-invoked"
        candidate = repository / "scripts/ci/release-candidate.sh"
        candidate.write_text(
            "#!/usr/bin/env bash\n"
            "set -euo pipefail\n"
            "mkdir -p artifacts\n"
            ": > artifacts/candidate-invoked\n",
            encoding="utf-8",
        )
        candidate.chmod(0o755)
        for command in (
            ("git", "init", "-q"),
            ("git", "config", "user.email", "fixture@example.com"),
            ("git", "config", "user.name", "Fixture"),
            ("git", "add", "."),
            ("git", "commit", "-qm", "fixture"),
        ):
            subprocess.run(command, cwd=repository, check=True)

        environment = os.environ.copy()
        environment["JAZZ_RELEASE_VERSION"] = "0.2.0-alpha.1"
        result = subprocess.run(
            ["bash", "scripts/release/build-alpha.sh"],
            cwd=repository,
            env=environment,
            text=True,
            capture_output=True,
            check=False,
        )

        self.assertNotEqual(result.returncode, 0)
        self.assertIn("does not match jazz.cabal version 0.1.0.0", result.stderr)
        self.assertFalse(candidate_marker.exists())

    def test_build_alpha_assembles_and_verifies_a_fixture_candidate(self) -> None:
        repository = Path(self.temporary_directory.name) / "fixture-repository"
        (repository / "scripts/release").mkdir(parents=True)
        (repository / "scripts/ci").mkdir(parents=True)
        (repository / "fixtures/docs").mkdir(parents=True)
        (repository / "fixtures/bin").mkdir(parents=True)
        (repository / "fixtures/nix-result/bin").mkdir(parents=True)
        (repository / "fixtures/evidence").mkdir(parents=True)
        shutil.copy2(BUILD, repository / "scripts/release/build-alpha.sh")
        shutil.copy2(VERIFY, repository / "scripts/release/verify-artifacts.py")
        shutil.copy2(
            VERIFY.parent.parent / "check-website-boundary.py",
            repository / "scripts/check-website-boundary.py",
        )
        (repository / "jazz.cabal").write_text(
            "name: jazz\nversion: 0.1.0.0\n",
            encoding="utf-8",
        )
        (repository / ".gitignore").write_text(
            "/artifacts/\n/website/build/\n", encoding="utf-8"
        )
        for relative_path, contents in self.docs_files().items():
            destination = repository / "fixtures/docs" / relative_path
            destination.parent.mkdir(parents=True, exist_ok=True)
            destination.write_bytes(contents)
        (repository / "fixtures/nix-result/bin/jazz").write_text(
            "#!/usr/bin/env bash\n", encoding="utf-8"
        )
        os.chmod(repository / "fixtures/nix-result/bin/jazz", 0o755)
        (repository / "fixtures/closure.nar").write_bytes(self.nix_export)
        (repository / "fixtures/bin/nix").write_text(
            "#!/usr/bin/env bash\nprintf 'aarch64-darwin'\n", encoding="utf-8"
        )
        os.chmod(repository / "fixtures/bin/nix", 0o755)
        (repository / "fixtures/bin/nix-store").write_text(
            f"""#!/usr/bin/env bash
set -euo pipefail
if [[ "$1" == "--query" && "$2" == "--outputs" ]]; then
  printf '%s\\n' '{NIX_ROOT}'
elif [[ "$1" == "--query" && "$2" == "--requisites" ]]; then
  printf '%s\\n' '{NIX_DEPENDENCY}' '{NIX_ROOT}'
elif [[ "$1" == "--export" ]]; then
  [[ "$2" == '{NIX_DEPENDENCY}' && "$3" == '{NIX_ROOT}' ]]
  command cat fixtures/closure.nar
elif [[ "$1" == "--store" && "$3" == "--import" ]]; then
  local_store="${{2#local?root=}}"
  mkdir -p "$local_store{NIX_ROOT}/bin"
  printf '#!/usr/bin/env bash\n' > "$local_store{NIX_ROOT}/bin/jazz"
  chmod +x "$local_store{NIX_ROOT}/bin/jazz"
  printf '%s\\n' '{NIX_DEPENDENCY}' '{NIX_ROOT}'
elif [[ "$1" == "--store" && "$3" == "--query" && "$4" == "--requisites" ]]; then
  printf '%s\\n' '{NIX_DEPENDENCY}' '{NIX_ROOT}'
else
  exit 64
fi
""",
            encoding="utf-8",
        )
        os.chmod(repository / "fixtures/bin/nix-store", 0o755)
        (repository / "fixtures/bin/readlink").write_text(
            f"#!/usr/bin/env bash\nprintf '%s\\n' '{NIX_ROOT}'\n", encoding="utf-8"
        )
        os.chmod(repository / "fixtures/bin/readlink", 0o755)
        for relative_path, contents in evidence_files().items():
            destination = repository / "fixtures/evidence" / relative_path
            destination.parent.mkdir(parents=True, exist_ok=True)
            destination.write_bytes(contents)
        source_fixture = repository / "fixtures/jazz-0.1.0.0.tar.gz"
        with tarfile.open(source_fixture, "w:gz") as archive:
            for name, contents in self.source_files().items():
                member = tarfile.TarInfo(name)
                member.size = len(contents)
                archive.addfile(member, io.BytesIO(contents))

        candidate = repository / "scripts/ci/release-candidate.sh"
        candidate.write_text(
            """#!/usr/bin/env bash
set -euo pipefail
[[ ! -e "$JAZZ_ARTIFACT_ROOT" ]]
[[ "$JAZZ_ARTIFACT_ROOT" != "$JAZZ_RELEASE_OUTPUT_ROOT" ]]
mkdir -p "$JAZZ_ARTIFACT_ROOT" "$JAZZ_RELEASE_SDIST_ROOT" "$(dirname "$JAZZ_NIX_RESULT")" website/build
sleep 0.5
cp -R fixtures/evidence/. "$JAZZ_ARTIFACT_ROOT/"
cp fixtures/jazz-0.1.0.0.tar.gz "$JAZZ_RELEASE_SDIST_ROOT/"
cp -R fixtures/nix-result "$JAZZ_NIX_RESULT"
cp -R fixtures/docs/. website/build/
""",
            encoding="utf-8",
        )
        os.chmod(candidate, 0o755)
        for command in (
            ("git", "init", "-q"),
            ("git", "config", "user.email", "fixture@example.com"),
            ("git", "config", "user.name", "Fixture"),
            ("git", "add", "."),
            ("git", "commit", "-qm", "fixture"),
        ):
            subprocess.run(command, cwd=repository, check=True)

        environment = os.environ.copy()
        environment["JAZZ_RELEASE_VERSION"] = VERSION
        environment["PATH"] = str(repository / "fixtures/bin") + os.pathsep + environment["PATH"]
        first = subprocess.Popen(
            ["bash", "scripts/release/build-alpha.sh"],
            cwd=repository,
            env=environment,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        second = subprocess.Popen(
            ["bash", "scripts/release/build-alpha.sh"],
            cwd=repository,
            env=environment,
            text=True,
            stdout=subprocess.PIPE,
            stderr=subprocess.PIPE,
        )
        results = []
        for process in (first, second):
            stdout, stderr = process.communicate(timeout=30)
            results.append((process.returncode, stdout, stderr))
        successes = [result for result in results if result[0] == 0]
        failures = [result for result in results if result[0] != 0]
        self.assertEqual(len(successes), 1, results)
        self.assertEqual(len(failures), 1, results)
        self.assertIn("release build is already in progress", failures[0][2])
        final_directory = repository / "artifacts/release" / VERSION
        verification = subprocess.run(
            [sys.executable, "scripts/release/verify-artifacts.py", str(final_directory)],
            cwd=repository,
            env=environment,
            text=True,
            capture_output=True,
            check=False,
        )
        self.assertEqual(verification.returncode, 0, verification.stdout + verification.stderr)
        status = subprocess.run(
            ["git", "status", "--porcelain"],
            cwd=repository,
            text=True,
            capture_output=True,
            check=True,
        )
        self.assertEqual(status.stdout, "")


class EvidenceVerifierTests(unittest.TestCase):
    def test_directory_rejects_symlinks_and_special_entries(self) -> None:
        for kind in ("symlink", "fifo"):
            with self.subTest(kind=kind), tempfile.TemporaryDirectory() as temporary:
                root = Path(temporary)
                evidence = root / "evidence"
                for name, contents in evidence_files().items():
                    destination = evidence / name
                    destination.parent.mkdir(parents=True, exist_ok=True)
                    destination.write_bytes(contents)
                if kind == "symlink":
                    entry = evidence / "corpus/pass-one.txt"
                    entry.rename(root / "pass-one.txt")
                    entry.symlink_to(root / "pass-one.txt")
                else:
                    entry = evidence / "unexpected"
                    os.mkfifo(entry)

                result = subprocess.run(
                    [sys.executable, str(VERIFY), "--evidence-directory", str(evidence), f"release-{VERSION}"],
                    text=True,
                    capture_output=True,
                    check=False,
                )
                self.assertEqual(1, result.returncode)
                self.assertIn(
                    f"unexpected evidence entry type: {entry.relative_to(evidence).as_posix()}",
                    result.stderr,
                )

    def test_directory_and_archive_share_validation(self) -> None:
        verifier = runpy.run_path(str(VERIFY))
        for mutation in ("valid", "digest", "missing", "determinism", "label"):
            with self.subTest(mutation=mutation), tempfile.TemporaryDirectory() as temporary:
                root = Path(temporary)
                evidence = root / "evidence"
                files = evidence_files()
                if mutation == "digest":
                    files["corpus/pass-one.txt"] += b"changed"
                elif mutation == "missing":
                    del files["manifest.json"]
                elif mutation == "determinism":
                    files["determinism/stats-two.stdout"] = b"different output"
                    refresh_evidence_manifest(files)
                label = "other-label" if mutation == "label" else f"release-{VERSION}"
                for name, contents in files.items():
                    destination = evidence / name
                    destination.parent.mkdir(parents=True, exist_ok=True)
                    destination.write_bytes(contents)
                result = subprocess.run(
                    [sys.executable, str(VERIFY), "--evidence-directory", str(evidence), label],
                    text=True,
                    capture_output=True,
                    check=False,
                )
                self.assertEqual(
                    result.returncode,
                    0 if mutation == "valid" else 1,
                    result.stdout + result.stderr,
                )
                archive_path = root / "evidence.tar.gz"
                with tarfile.open(archive_path, "w:gz") as archive:
                    for name, contents in files.items():
                        member = tarfile.TarInfo(name)
                        member.size = len(contents)
                        archive.addfile(member, io.BytesIO(contents))
                archive = verifier["CheckedArchive"](archive_path)
                try:
                    version = "0.2.0-alpha.1" if mutation == "label" else VERSION
                    if mutation == "valid":
                        verifier["verify_evidence"](archive, version)
                    else:
                        with self.assertRaises(verifier["VerificationError"]):
                            verifier["verify_evidence"](archive, version)
                finally:
                    archive.close()


if __name__ == "__main__":
    unittest.main()
