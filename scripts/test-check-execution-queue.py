#!/usr/bin/env python3
"""Behavioral coverage for structured dispatch state and its CLI."""

from __future__ import annotations

from copy import deepcopy
import importlib.util
from pathlib import Path
import shutil
import subprocess
import sys
import tempfile
import tomllib
import unittest

CHECKER = Path(__file__).with_name("check-execution-queue.py")
BASE = """curation_exhausted = false
blocked = []
curation = []

[[ready]]
id = "IMPLEMENT"
title = "Implement a change"
priority = "P1"
size = "S"
kind = "impl"
autonomous_ready = true
depends_on = []
plan = ".codex/plans/task.md"
plan_section = "Task 1"
target_paths = ["src/Impl.hs", "test/ImplSpec.hs"]
deliverable = "Ship the change"
verification = ["run-check --label 'a; b'", "run-second-check"]
last_verified = "2026-10-20"
"""


class QueueTests(unittest.TestCase):
    def setUp(self) -> None:
        self.directory = tempfile.TemporaryDirectory()
        self.addCleanup(self.directory.cleanup)
        self.root = Path(self.directory.name)
        for name in (
            "src/Impl.hs",
            "test/ImplSpec.hs",
            ".codex/plans/task.md",
            ".codex/execution/blocker-contracts.md",
        ):
            target = self.root / name
            target.parent.mkdir(parents=True, exist_ok=True)
            target.write_text("Plain prose needs no machine-readable headings.\n")
        self.queue = tomllib.loads(BASE)

    def validate(self, queue: dict | None = None) -> list[str]:
        spec = importlib.util.spec_from_file_location("queue_checker", CHECKER)
        module = importlib.util.module_from_spec(spec)
        spec.loader.exec_module(module)
        return module.validate(self.root, self.queue if queue is None else queue)

    def run_cli(self, contents: str | bytes | None) -> subprocess.CompletedProcess[str]:
        script = self.root / "scripts/check-execution-queue.py"
        script.parent.mkdir(exist_ok=True)
        shutil.copyfile(CHECKER, script)
        if contents is not None:
            data = contents.encode("utf-8") if isinstance(contents, str) else contents
            (self.root / ".codex/execution/queue.toml").write_bytes(data)
        return subprocess.run([sys.executable, str(script)], text=True, capture_output=True)

    def test_toml_is_the_only_machine_state(self) -> None:
        result = self.run_cli(BASE)
        self.assertEqual(0, result.returncode, result.stderr)
        self.assertIn("Execution queue checks passed", result.stdout)
        self.assertFalse((self.root / ".codex/execution/queue.md").exists())

    def test_valid_queue_preserves_order_and_command_contents(self) -> None:
        before = deepcopy(self.queue)
        self.assertEqual([], self.validate())
        self.assertEqual(before, self.queue)

    def test_cli_rejects_missing_malformed_and_duplicate_toml(self) -> None:
        for source in (None, "[broken", BASE + "curation_exhausted = true\n", b"\xff"):
            with self.subTest(source=source):
                result = self.run_cli(source)
                self.assertEqual(1, result.returncode)
                self.assertIn("FAIL:", result.stderr)
                self.assertNotIn("Traceback", result.stderr)

    def test_last_verified_requires_calendar_date_spelling(self) -> None:
        for value in ("20261020", "2026-W43-2"):
            with self.subTest(value=value):
                self.queue["ready"][0]["last_verified"] = value
                self.assertIn(
                    "ready[1]: last_verified must be a calendar date in YYYY-MM-DD form",
                    self.validate(),
                )

    def test_required_fields_have_real_types_and_values(self) -> None:
        changes = {
            "id": "",
            "title": "-",
            "priority": "P4",
            "size": "XL",
            "kind": "other",
            "autonomous_ready": "yes",
            "plan": "missing.md",
            "plan_section": "",
            "target_paths": [],
            "deliverable": "",
            "verification": [],
            "depends_on": "OTHER",
            "last_verified": "2026-02-30",
        }
        for key, value in changes.items():
            with self.subTest(key=key):
                candidate = deepcopy(self.queue)
                candidate["ready"][0][key] = value
                self.assertTrue(self.validate(candidate))
        for section in ("ready", "blocked", "curation"):
            for value in ({}, ["not a record"]):
                candidate = deepcopy(self.queue)
                candidate[section] = value
                self.assertTrue(self.validate(candidate))
        self.queue["curation_exhausted"] = "yes"
        self.assertTrue(self.validate())

    def test_unknown_fields_do_not_silently_disable_policy(self) -> None:
        self.queue["done"] = [{"id": "OLD"}]
        self.assertTrue(self.validate())
        del self.queue["done"]
        self.queue["ready"][0]["autonomus_ready"] = True
        self.assertTrue(self.validate())

    def test_targets_remain_concrete_files_inside_the_repository(self) -> None:
        external = self.root.parent / "outside-queue-target"
        (self.root / "src/link").symlink_to(external)
        for target in (
            ".",
            "src",
            "missing.hs",
            "../outside",
            str(self.root / "src/Impl.hs"),
            "src/link",
            "-",
            4,
        ):
            with self.subTest(target=target):
                self.queue["ready"][0]["target_paths"] = [target]
                self.assertTrue(self.validate())
        self.queue["ready"][0]["target_paths"] = [".codex/plans/task.md"]
        self.assertTrue(self.validate())
        self.queue["ready"][0]["kind"] = "docs"
        self.assertEqual([], self.validate())

    def blocker(self) -> dict:
        return {
            "id": "BLOCKED",
            "title": "A blocked change",
            "blocked_on": "A decision",
            "reason": "Needs a decision",
            "notes": ".codex/execution/blocker-contracts.md",
            "candidate_child_id": "CHILD",
            "last_verified": "2026-10-20",
        }

    def test_dependencies_use_ids_without_relying_on_record_order(self) -> None:
        self.queue["blocked"] = [self.blocker()]
        self.queue["ready"][0]["depends_on"] = ["BLOCKED"]
        self.assertEqual([], self.validate())
        for identity in ("MISSING", "IMPLEMENT"):
            self.queue["ready"][0]["depends_on"] = [identity]
            self.assertTrue(self.validate())
        self.queue["blocked"][0]["id"] = "IMPLEMENT"
        self.assertTrue(self.validate())

    def test_empty_state_requires_explicit_exhaustion(self) -> None:
        self.queue["ready"] = []
        self.assertTrue(self.validate())
        self.queue["curation_exhausted"] = True
        self.assertEqual([], self.validate())

    def test_curation_matches_the_structured_blocker_contract(self) -> None:
        self.queue["ready"] = []
        self.queue["blocked"] = [self.blocker()]
        self.queue["curation"] = [
            {
                "blocked_id": "BLOCKED",
                "candidate_child_id": "CHILD",
                "kind": "impl",
                "why_next": "Unblock the change",
                "target_paths": ["src/Impl.hs", "src/New.hs"],
                "verification": ["check"],
                "promotion_check": "Approve the plan",
            }
        ]
        self.assertEqual([], self.validate())
        valid = deepcopy(self.queue)
        for section, key, value in (
            ("curation", "blocked_id", "MISSING"),
            ("curation", "candidate_child_id", "OTHER"),
            ("curation", "candidate_child_id", "BLOCKED"),
            ("curation", "why_next", ""),
            ("curation", "promotion_check", ""),
            ("curation", "target_paths", ["src/New.hs"]),
            ("curation", "verification", []),
            ("blocked", "notes", "missing.md"),
            ("blocked", "blocked_on", ""),
        ):
            with self.subTest(section=section, key=key):
                self.queue = deepcopy(valid)
                self.queue[section][0][key] = value
                self.assertTrue(self.validate())
        self.queue = deepcopy(valid)
        self.queue["curation_exhausted"] = True
        self.assertTrue(self.validate())
        self.queue = deepcopy(valid)
        self.queue["curation"] *= 4
        self.assertTrue(self.validate())


if __name__ == "__main__":
    unittest.main()
