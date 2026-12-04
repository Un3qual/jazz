# Compiler integration and follow-ups

This is the consolidated implementation record for the compiler snapshot at
`80982f55452571d04001c1007eee817714c14f6d`. The integration branch starts at
`85a5deb896645b3ec3dc3ecfc418d71c6834f58e`, the verified GitHub `main` base.

The [project status](../../docs/project/status.md) records shipped features.
The [language guide](../../docs/language/overview.md),
[reference](../../docs/reference/cli.md), and [accepted RFCs](../../rfcs/accepted/)
remain the public behavior and design authorities. Use the
[execution queue](../execution/queue.toml) and [blocker contracts](../execution/blocker-contracts.md)
for active work. The integration snapshot has an empty ready queue.

## Compiler and runtime boundaries

- The active Haskell compiler checks and resolves source under `src/Jazz/` and
  prepares code for the interpreter. A diagnostic-only compile checks source
  and coherence. An executable build also lowers and links. Dependency modules
  contribute definitions and defaults, and the selected entry owns active work.
- Checked modules publish their interfaces and checked code with explicit
  lifetimes. Lowering owns program-wide addresses and scope-local selection
  cells. The runtime preserves lazy evaluation, caller and host observation,
  and per-invocation ownership of deferred cells and dictionary memoization.
- Effect markers and purity checks remain the current language boundary. Native
  compilation and self-hosting are deferred. The historical hosted and optional
  backend boundaries are recorded in [RFC 0016](../../rfcs/accepted/0016-optional-backend-removal.md)
  and [RFC 0022](../../rfcs/accepted/0022-hosted-compiler-removal.md). The Jazz
  standard library under `jazz/` remains part of the active implementation.

## Capabilities and library migration

[RFC 0019](../../rfcs/accepted/0019-generic-capabilities-and-library-names.md)
records constructor kinds, canonical type applications, generic capability
implementations, ordered prerequisites, defaults, and transitive evidence.
The implementation under `src/Jazz/Compiler/TypeInference/` retains the full
unifier and inference for unsigned recursive bindings. Sealed method schemes
carry their receiver constraints. Coherence is checked when combining visible
implementations.

The library migration verified 183 public value renames, including the removal
of redundant collection-module prefixes from public functions. Two capability
names also changed, from `Eq` to `Equatable` and from `Ord` to `Comparable`.
See the [standard library](../../docs/standard-library/overview.md) for current
use. The archive retains the exact rename inventory and test evidence.

## Module APIs and operators

[RFC 0021](../../rfcs/accepted/0021-module-reexports-and-operator-transport.md)
records explicit re-exports and transport of imported custom operators. Resolution
keeps defining identities, namespace visibility, and operator fixity through
facades. Explicit constructor and class member selections preserve the accepted
visibility union across import routes. `src/Jazz/Compiler/Modules/` owns loading,
interfaces, and visibility. `test/Jazz/Compiler/Modules/` exercises the graph,
selection, and compile/run contracts. The archive retains the implementation plan,
feature research, and the exact conformance cases.

## Audit closeout

The closeout accounted for all 47 findings. It retained 36 in full, carried
three partial implementations, and deferred eight. JA-044 preserves the parsed
warning-layer order with one fold. JA-046 remains deferred after the metadata
trial used 29.60% more CPU and 72 additional allocated bytes per short code-only
diagnostic.

The final branch qualification compared `3929e9560` with the audit baseline
`873703b88` across 53 primary and supplemental benchmark boundaries. It recorded
wall time, CPU, allocation, peak RSS and held heap. Capability and symbolic
diagnostics used 14.86% and 13.50% less CPU, respectively. The wide re-export
whole run used 19.14% less CPU and 8.19% less allocation. Dense stress cases
showed repeatable peak RSS increases of roughly 1–2 MiB with a 4 MiB nursery.
That tradeoff was accepted for integration. Held dense checked functions and
active linked executables matched in size. The held class-interface increase
reflects published receiver-bearing schemes.

In the archived cumulative tables, the held roots labeled as tokens for
`class-import-512` and `audit-literals` are a fully forced module interface and
a fully forced parsed source, respectively. The byte readings measure those
products. The RTS mutator and GC deltas include the final forced collection,
which runs after the loop's wall and process CPU timers stop.

The retained compiler passed 46 optimized suites, six executable examples,
and the Haskell quality gate. The cumulative diagnostic and runtime verification
transcripts matched exactly.

### Conditions for revisiting deferred work

| Finding                      | Reopen when                                                                                                                       |
| ---------------------------- | --------------------------------------------------------------------------------------------------------------------------------- |
| JA-005 fixed spellings       | A smaller shared projection preserves the direct lexer path and its measured CPU cost.                                            |
| JA-012 scope preparation     | A classified handoff deletes enough reservation and collection plumbing and preserves dense resolver peaks.                       |
| JA-013 scope graphs          | A compact SCC input preserves independent graph demand, cycle order, and peak memory. The warning-use map already lands directly. |
| JA-016 import selection      | Sharing keys keeps first-miss ordering and the early failed selector path. Explicit exports already reuse membership work.        |
| JA-025 recipe order          | Source order becomes available without a second index and per-recipe lookup.                                                      |
| JA-028 proof publication     | A cheaper nonempty-proof update maintains direct template enumeration. Empty proofs already seal during admission.                |
| JA-032 coverage shape lookup | Reuse pays only for shapes actually queried, including sparse sites.                                                              |
| JA-033 coverage availability | An owner can supply detached constructor membership without keeping type environment payloads.                                    |
| JA-039 numeric metadata      | One catalogue compiles to projections as cheap as the current integer path.                                                       |
| JA-045 parse failures        | One typed failure owner replaces existing adapters and preserves rejected source lifetimes.                                       |
| JA-046 type diagnostics      | The common shallow projection avoids allocations or a representative workload justifies the cost of sharing deep cause traversal. |

## Archived implementation records

The local `codex/audit-compiler-stages` and
`codex/compiler-complexity-instance-audit` branches preserve the complete plans,
review notes, benchmark inputs, raw samples, and logs at the snapshot commit.
The integration branch retains this index and the live dispatch notes.
Use `git show <commit>:<path>` in a checkout that has the archive commit to
retrieve a record.

| Record                                         | Path at `80982f554`                                                             |
| ---------------------------------------------- | ------------------------------------------------------------------------------- |
| Compiler audit and stage reports               | `.codex/plans/2026-11-22-compiler-stage-simplification-audit.md`                |
| Batch sequence and closeout                    | `.codex/plans/2026-11-22-compiler-simplification-batch-plan.md`                 |
| Final cumulative qualification and raw samples | `.codex/plans/2026-12-03-compiler-simplification-final-qualification/README.md` |
| Runtime execution boundary                     | `.codex/plans/2026-11-06-execution-boundary-replacement-design.md`              |
| Hosted compiler removal                        | `.codex/plans/2026-09-15-remove-hosted-compiler.md`                             |
| Module re-export implementation                | `.codex/plans/2026-09-15-module-reexports-and-operator-transport.md`            |
| Generic capabilities and library migration     | `.codex/plans/2026-09-13-generic-capabilities-and-library-names.md`             |
| Exact standard-library rename inventory        | `.codex/plans/2026-09-13-stdlib-api-renames.csv`                                |
| Tooling cleanup implementation                 | `.codex/plans/2026-10-20-tooling-cleanups.md`                                   |
