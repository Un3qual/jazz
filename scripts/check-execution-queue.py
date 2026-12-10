"""Validate the repository's structured execution queue."""

from __future__ import annotations

from datetime import date
from pathlib import Path
import sys
import tomllib

DOC_SUFFIXES = {".md", ".markdown", ".rst", ".txt"}
KINDS = {"impl", "docs", "coordination"}
READY_FIELDS = {
    "id",
    "title",
    "priority",
    "size",
    "kind",
    "autonomous_ready",
    "depends_on",
    "plan",
    "plan_section",
    "target_paths",
    "deliverable",
    "verification",
    "last_verified",
}
BLOCKED_FIELDS = {"id", "title", "blocked_on", "reason", "notes", "last_verified"}
CURATION_FIELDS = {
    "blocked_id",
    "candidate_child_id",
    "kind",
    "why_next",
    "target_paths",
    "verification",
    "promotion_check",
}


def validate(root: Path, queue: dict) -> list[str]:
    root = root.resolve()
    failures: list[str] = []

    def fail(context: str, message: str) -> None:
        failures.append(f"{context}: {message}")

    def text(context: str, key: str, value) -> bool:
        valid = isinstance(value, str) and bool(value.strip()) and value != "-"
        if not valid:
            fail(context, f"{key} must be a nonempty string")
        return valid

    def strings(context: str, key: str, value, required: bool = True) -> list[str]:
        if not isinstance(value, list) or (required and not value):
            fail(context, f"{key} must be {'a nonempty' if required else 'an'} array of strings")
            return []
        return [item for item in value if text(context, key, item)]

    def path(context: str, value, existing: bool = True, document: bool = False) -> Path | None:
        if not text(context, "path", value):
            return None
        relative = Path(value)
        target = root / relative
        if (
            relative.is_absolute()
            or ".." in relative.parts
            or relative == Path(".")
            or not target.resolve().is_relative_to(root)
        ):
            fail(context, f"path must be concrete and repo-relative: {value}")
            return None
        if target.exists() and not target.is_file() or existing and not target.is_file():
            fail(context, f"missing or non-file path: {value}")
            return None
        if document and target.suffix.lower() not in DOC_SUFFIXES:
            fail(context, f"expected a text document: {value}")
            return None
        return relative

    def targets(context: str, row: dict, existing: bool) -> None:
        paths = [
            path(context, item, existing)
            for item in strings(context, "target_paths", row.get("target_paths"))
        ]
        if row.get("kind") == "impl" and not any(
            item is not None
            and (root / item).is_file()
            and "docs" not in item.parts
            and item.suffix.lower() not in DOC_SUFFIXES
            for item in paths
        ):
            fail(context, "impl requires at least one existing non-doc target")

    if set(queue) - {"curation_exhausted", "ready", "blocked", "curation"}:
        fail("queue", "unknown top-level fields")
    exhausted = queue.get("curation_exhausted")
    if not isinstance(exhausted, bool):
        fail("queue", "curation_exhausted must be a boolean")
    rows: dict[str, list[dict]] = {}
    for section in ("ready", "blocked", "curation"):
        value = queue.get(section)
        if not isinstance(value, list) or any(not isinstance(row, dict) for row in value):
            fail(section, "must be an array of records")
            value = []
        rows[section] = value
    if len(rows["curation"]) > 3:
        fail("curation", "at most 3 candidates are allowed")
    if not rows["ready"]:
        if not rows["curation"] and exhausted is not True:
            fail("queue", "empty ready requires curation candidates or explicit exhaustion")
        if rows["curation"] and exhausted is True:
            fail("queue", "exhausted queue cannot contain curation candidates")

    owners: dict[str, dict] = {}
    for section, fields, optional in (
        ("ready", READY_FIELDS, set()),
        ("blocked", BLOCKED_FIELDS, {"plan", "candidate_child_id"}),
        ("curation", CURATION_FIELDS, set()),
    ):
        for index, row in enumerate(rows[section], 1):
            context = f"{section}[{index}]"
            if set(row) - fields - optional:
                fail(context, "unknown fields: " + ", ".join(sorted(set(row) - fields - optional)))
            for key in fields - {"autonomous_ready", "depends_on", "target_paths", "verification"}:
                text(context, key, row.get(key))
            if section != "curation":
                identity = row.get("id")
                if isinstance(identity, str):
                    if identity in owners:
                        fail(context, f"duplicate id: {identity}")
                    owners[identity] = row
                last_verified = row.get("last_verified", "")
                try:
                    valid_date = date.fromisoformat(last_verified).isoformat() == last_verified
                except (TypeError, ValueError):
                    valid_date = False
                if not valid_date:
                    fail(context, "last_verified must be a calendar date in YYYY-MM-DD form")
            if section == "blocked":
                path(context, row.get("notes"), document=True)
                if "plan" in row:
                    path(context, row["plan"], document=True)
                if "candidate_child_id" in row:
                    text(context, "candidate_child_id", row["candidate_child_id"])
                continue
            if not isinstance(row.get("kind"), str) or row["kind"] not in KINDS:
                fail(context, "unsupported kind")
            strings(context, "verification", row.get("verification"))
            targets(context, row, existing=section == "ready")
            if section == "ready":
                path(context, row.get("plan"), document=True)
                if not isinstance(row.get("priority"), str) or row["priority"] not in {
                    "P1",
                    "P2",
                    "P3",
                }:
                    fail(context, "unsupported priority")
                if not isinstance(row.get("size"), str) or row["size"] not in {"S", "M", "L"}:
                    fail(context, "unsupported size")
                if not isinstance(row.get("autonomous_ready"), bool):
                    fail(context, "autonomous_ready must be a boolean")

    for row in rows["ready"]:
        identity = row.get("id")
        for dependency in strings(
            str(identity), "depends_on", row.get("depends_on"), required=False
        ):
            if dependency == identity or dependency not in owners:
                fail(str(identity), f"self or unresolved dependency: {dependency}")

    blocked = {row.get("id"): row for row in rows["blocked"] if isinstance(row.get("id"), str)}
    candidates: set[str] = set()
    for row in rows["curation"]:
        child = row.get("candidate_child_id")
        if not isinstance(child, str):
            continue
        if child in candidates or child in owners:
            fail("curation", f"candidate id already exists: {child}")
        candidates.add(child)
        owner = row.get("blocked_id")
        contract = blocked.get(owner) if isinstance(owner, str) else None
        if contract is None:
            fail(child, "blocked_id must name a blocked record")
        elif contract.get("candidate_child_id") != child:
            fail(child, "candidate_child_id must match its structured blocker contract")
    return failures


def main(arguments: list[str]) -> int:
    if len(arguments) > 1:
        print("usage: check-execution-queue.py [repository-root]", file=sys.stderr)
        return 2
    root = (Path(arguments[0]) if arguments else Path(__file__).resolve().parent.parent).resolve()
    try:
        with (root / ".codex/execution/queue.toml").open("rb") as source:
            failures = validate(root, tomllib.load(source))
    except (OSError, tomllib.TOMLDecodeError, UnicodeDecodeError) as error:
        failures = [str(error)]
    for failure in failures:
        print(f"FAIL: {failure}", file=sys.stderr)
    if failures:
        return 1
    print("Execution queue checks passed.")
    return 0


if __name__ == "__main__":
    raise SystemExit(main(sys.argv[1:]))
