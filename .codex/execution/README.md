# Execution Dispatch

Read [queue.toml](queue.toml) first. It is the only machine dispatch state.
[queue.md](queue.md) is a human entry point; plans and blocker notes explain work
without supplying state to the validator.

Use `docs/project/status.md` for shipped implementation status,
`.codex/plans/` for active implementation instructions, and `docs/language/`
and `docs/reference/` for public behavior.

## Selection rules

1. Select the highest-priority `ready` record with `kind = "impl"`,
   `autonomous_ready = true` and satisfied `depends_on` IDs.
2. Prefer implementation work. Choose documentation or coordination only when it
   directly unblocks implementation or closes a queue with no executable work.
3. Verify only the selected record and its named plan section. Do not scan old
   plans to invent work.
4. If `ready` is empty, use the ordered `curation` records to promote one child
   or replace it with a better source-backed candidate.
5. If both are empty and `curation_exhausted = true`, stop: there is no named
   candidate. Exhaustion is an explicit boolean, never inferred from prose.
6. Execute a meaningful batch, verify it, commit it, and update its plan and state.
   Update public documentation only when shipped behavior changes.
7. Remove completed records after recording their verified commit in the plan.
   Do not accumulate a second changelog in the queue.

## Records

Python 3.11 or later reads TOML with its standard `tomllib`. Edit TOML directly;
there is no generated Markdown mirror or custom writer.

```toml
curation_exhausted = false
blocked = []
curation = []

[[ready]]
id = "JN-EXAMPLE-001"
title = "Implement the approved change"
priority = "P1"
size = "S"
kind = "impl"
autonomous_ready = true
depends_on = []
plan = ".codex/plans/approved-change.md"
plan_section = "Task 1"
target_paths = ["src/Jazz/Compiler/Driver.hs"]
deliverable = "The concrete implementation outcome."
verification = ["cabal test loader-spec --jobs=1"]
last_verified = "2026-10-20"
```

Paths are repository-relative concrete files. Ready targets must exist, and an
implementation must include at least one existing non-documentation file.
Curation may additionally name planned new files. Arrays retain their order and
literal contents: commas in paths and semicolons in commands need no escaping
beyond ordinary TOML strings. Dependencies name live ready/blocked IDs.

Priorities are `P1`–`P3`, sizes `S`/`M`/`L`, and kinds `impl`, `docs`
or `coordination`. Readiness and exhaustion are booleans. Dates use
`YYYY-MM-DD`. All three record collections must exist, using `[]` when empty.

Each `[[blocked]]` record contains `id`, `title`, `blocked_on`, `reason`,
`notes` (a text-document path) and `last_verified`. It can also name a `plan`
and a `candidate_child_id`. The structured record owns the blocker and candidate
identity; the notes explain the missing decision and recommended unblocker.
Do not infer these fields from note headings or “Candidate child” phrases.

Each `[[curation]]` record contains `blocked_id`, `candidate_child_id`,
`kind`, `why_next`, `target_paths`, `verification` and `promotion_check`.
Its owner must be a blocked record whose `candidate_child_id` matches.
Candidate IDs must be unique and not already be live queue IDs. Keep at most
three candidates. A nonexhausted empty ready queue needs at least one candidate.

## Verification

Run `bash scripts/check-execution-queue.sh` after edits and
`bash scripts/test-check-execution-queue.sh` after validator changes.
The checks cover typed fields, readiness, dependencies, unique IDs, candidate
ownership, paths and plan/note existence. Document structure and presentation
do not determine dispatch state.
