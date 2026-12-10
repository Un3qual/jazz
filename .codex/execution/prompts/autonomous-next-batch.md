Start in autonomous execution mode.

1. Read `.codex/execution/queue.toml` first and treat it as the dispatch source of truth.
2. Select the highest-priority record in `ready` with `kind = "impl"`, `autonomous_ready = true`, and satisfied `depends_on` IDs. Fall back to a record with `kind = "docs"` or `kind = "coordination"` only when no executable implementation record exists and the fallback is autonomous-ready, has satisfied dependencies, and directly unblocks implementation or closes the queue.
3. Verify status only for that entry and the exact linked plan section needed to confirm the next executable batch. Do not scan unrelated docs unless the queue entry is insufficient.
4. Execute one meaningful implementation batch. A valid batch is expected to modify at least one non-doc file when implementation-ready work exists. For compiler work, prefer the repository root.
5. Queue and plan updates are required follow-through. If shipped status or public behavior changes, also update `docs/project/status.md` and the relevant `docs/language/` or `docs/reference/` owner. Documentation alone does not count as a successful batch while implementation work exists.
6. Update queue metadata and the linked plan's progress, run the listed verification, and make one commit at the verified milestone boundary.
7. If `ready` has records but none is eligible for autonomous execution, surface the relevant records for curated execution.
8. If `ready` is empty and `curation` has records, use the ordered candidates and the matching `blocked` record's `notes` to surface the exact candidate to promote, including the missing implementation-plan action.
9. If `ready` and `curation` are empty and `curation_exhausted = true`, stop after reporting that all source-backed candidates are exhausted. Do not scan broadly or invent work.

Do not create a PR unless the queue entry explicitly requires it.
Do not end the session with a docs-only diff unless no executable implementation batch exists and the docs change is the smallest unblocker.
