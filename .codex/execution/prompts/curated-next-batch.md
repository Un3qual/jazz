Start in curated execution mode.

1. Read `.codex/execution/queue.toml` first and treat it as the dispatch source of truth.
2. Consider only the top 2-3 records in `ready` with `kind = "impl"` and satisfied `depends_on` IDs. Records with `autonomous_ready = false` are eligible for manual selection.
3. If no implementation record meets those criteria, consider records with `kind = "docs"` or `kind = "coordination"` and satisfied `depends_on` IDs that directly unblock implementation or close the queue.
4. Verify status only for those entries and the exact linked plan sections needed to confirm the next executable batch. Do not scan the wider `docs/` tree unless the queue entry is insufficient.
5. Choose one meaningful implementation batch. A valid batch is expected to modify at least one non-doc file when implementation-ready work exists. For compiler work, prefer the repository root.
6. Execute the batch. Queue and plan updates are required follow-through. If shipped status or public behavior changes, also update `docs/project/status.md` and the relevant `docs/language/` or `docs/reference/` owner. Documentation alone does not complete the batch while implementation work exists.
7. Update queue metadata and the linked plan's progress, run the listed verification, and make one commit at the verified milestone boundary.
8. Use subagents only if the selected batch has 2+ disjoint implementation tracks.
9. If a candidate entry is docs-only, stale, or under-specified while linked implementation work remains, narrow or rewrite it to the next concrete implementation batch before executing.
10. If `ready` is empty and `curation` has records, use only the ordered candidates and the matching `blocked` record's `notes`. Promote exactly one candidate into `ready` with a linked implementation plan, or replace that candidate with a better bounded candidate.
11. If `ready` and `curation` are empty and `curation_exhausted = true`, stop after reporting that all source-backed candidates are exhausted. Do not scan broadly or invent work.
12. If no executable implementation batch exists after checking `curation`, move or keep the item in `blocked` with a concrete reason and do only the smallest docs or coordination change needed to restore flow.

Do not create a PR unless the queue entry explicitly requires it.
Do not end the session with a docs-only diff unless step 10, step 11, or step 12 applies.
