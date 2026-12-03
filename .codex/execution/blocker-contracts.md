# Blocker Unblocker Contracts

This file explains `.codex/execution/queue.toml` blocked records. The TOML
record owns candidate IDs and dispatch state; headings and prose here are notes. Use it before opening old plan history.

Use `docs/project/status.md` for shipped status. Public behavior belongs in
`docs/language/` and `docs/reference/`; accepted architectural boundaries live
in `rfcs/accepted/`.

When `ready` is empty:

1. Read `.codex/execution/queue.toml`.
2. Use the ordered `curation` candidates in that file. If that
   collection is empty and `curation_exhausted = true`, stop
   after reporting that all source-backed candidates are exhausted.
3. Open only the matching section below and its named active plan, public
   owner, or accepted RFC.
4. Promote exactly one child by creating or updating its implementation plan,
   then add its dispatch record to `ready`.

A blocked row should not send an executor on a broad docs scan. If the contract
below is stale, refresh this file and the queue row instead of searching
unrelated plans.

## Promotion Contract Template

Each blocked item should answer these questions:

- `Smallest unblocker`: the next action that can make progress.
- `Decision needed`: the exact missing product, language, or runtime decision.
- `Recommended default`: the default to take if no stronger source contradicts
  it.
- `Candidate child`: the child row or child plan to create next.
- `Target paths`: concrete files for that child, with non-doc paths for
  implementation candidates.
- `Verification`: exact commands to close the child.
- `Not in scope`: the work that must not be smuggled into the child.

## Current Blockers

### JN-RUNTIME-CELL-LIFETIME-PLAN-001

- Historical boundary (`2026-09-26`): the elaboration redesign uses one evaluation
  session, fixes the source factory-capture defect, and exposes `RuntimeSession`
  for resumed evaluation. Evaluated programs retain that session with their
  exports. See the [integration notes](../plans/compiler-integration.md#compiler-and-runtime-boundaries).
- Verification: source captures remain distinct with observation disabled or
  enabled; resumed evaluations preserve captures despite matching source IDs;
  cycle diagnostics, effect memoization, all 47 suites, and corpus budgets pass.
- Current boundary (`2026-11-06`): the maintainer retired mixed Haskell/Jazz
  embedding and runtime module-cell publication. Normal execution returns output,
  termination and observations; no returned program session or rich runtime import
  bridge remains. Internal sessions, allocator ordering, cell state and dictionary
  owner guards remain. Same-cell cleanup/cache and profile-continuation tests use
  those internals directly. See the [integration notes](../plans/compiler-integration.md#compiler-and-runtime-boundaries).
- Remaining decision: none for the current product. A new requirement for raw
  inter-program or cross-allocator value transport needs a separate design.
- Smallest unblocker: an explicit portability requirement and a design that
  preserves cache ownership, cycle guards, and effects across those sessions.
- Candidate child: none. No additional source-language implementation is authorized.
- Target paths if reopened: `src/Jazz/Compiler/Runtime/Session.hs`,
  `src/Jazz/Compiler/Runtime/Types.hs`, `src/Jazz/Compiler/Modules/Runtime.hs`.
- Not in scope: treating raw transfer as safe without a retained owner, changing
  recursion/effect semantics, or claiming a benchmark speedup from simplification.

### JN-BOOTSTRAP-INTERPRETER-PROFILE-PLAN-001

- Retained implementation: the Haskell compiler, analyzed-core interpreter,
  Jazz standard library, runtime host boundary, and stack-safe evaluation.
- Historical frontend decision: [RFC 0004](../../rfcs/accepted/0004-hosted-canonical-compiler.md).
  Its hosted obligations and [RFC 0016](../../rfcs/accepted/0016-optional-backend-removal.md)'s
  frontend retention are superseded by
  [RFC 0022](../../rfcs/accepted/0022-hosted-compiler-removal.md).
- Integration notes: [hosted compiler removal](../plans/compiler-integration.md#compiler-and-runtime-boundaries).
  Historical hosted/backend plans do not authorize restoring a second compiler.
- Smallest unblocker: an explicit self-hosting or native execution goal and a
  fresh accepted design for integration and verification.
- Decision needed: the executable goal, implementation boundary, and evidence.
- Recommended default: focus on the Haskell compiler and Jazz standard library.
- Candidate child: none; self-hosting is deferred.
- Target paths: determined by a fresh design, not a retained alternate frontend.
- Verification: a future child must name behavioral and integration checks.
- Not in scope: restoring hosted code, mirrored schemas, automatic interpreter
  cutover, or native target selection without a separate accepted decision.

### JN-MODULE-REBASE-PLAN-001

- Current behavior: explicit local and imported exports, namespace separation,
  grouped constructors/classes from the chosen owner's public view, original
  nominal and runtime identity, diamond coalescing, transitive implementations,
  and qualified custom operators with imported fixity are implemented.
- Completed contract: [RFC 0021](../../rfcs/accepted/0021-module-reexports-and-operator-transport.md),
  implemented through `467fcbfd` by `JN-MODULE-API-COMPOSITION-001`.
- Smallest unblocker: none currently promotion-ready.
- Decision needed: accept a concrete further module API delta separately.
- Recommended default: keep original public targets and fixity in the existing
  module records, with dependency discovery before the single full body parse.
- Ready child: none.
- Candidate child: none.
- Implementation receipt: [module re-exports and operator transport](../plans/compiler-integration.md#module-apis-and-operators).
  Verification after rebasing onto PR #163 is recorded in that plan.
  Hosted parity and scale obligations are retired under RFC 0022.
- Target paths and verification: determined by a separately accepted child.
- Not in scope: whole-module wildcard re-exports, renamed exports, new operator
  characters, cyclic modules, package resolution, effect-system changes, or
  unrelated compiler representations.

### JN-USER-DEFINED-OPERATORS-PLAN-001

- Current behavior: source-local fixity and RFC 0020 ordinary dispatch remain
  implemented. RFC 0021 adds explicit operator import/export, qualified infix
  uses, function values, and sections carrying the original defining fixity.
- Completed contract: [RFC 0021](../../rfcs/accepted/0021-module-reexports-and-operator-transport.md),
  implemented through `467fcbfd` by the shared module API child.
- Smallest unblocker: none currently promotion-ready.
- Decision needed: accept a concrete further operator delta separately.
- Recommended default: retain the existing compiler records, ordinary function
  dispatch, parser tables, and original runtime cells.
- Ready child: none.
- Candidate child: none.
- Implementation receipt: [module APIs and operators](../plans/compiler-integration.md#module-apis-and-operators).
  Verification after rebasing onto PR #163 is recorded in that plan.
  Hosted parity and scale obligations are retired under RFC 0022.
- Target paths and verification: determined by a separately accepted child.
- Not in scope: new operator spellings, new precedence ranges, a separate
  operator runtime, or restoring the removed backend.

### JN-TYPE-GRAMMAR-CLOSURE-PLAN-001

- Retained baseline: ordinary schemes, inferred constraints, numeric defaulting,
  explicit type application, analyzed runtime evidence, constructor kinds,
  canonical applications, generic heads, prerequisite solving, rigid method
  checking, superclass evidence, and rejection of overlapping visible heads.
  RFC 0019 and its library integration are complete.
- Smallest unblocker: none; no independently accepted solver child remains.
- Decision needed: a separate accepted contract for further solver work.
- Candidate child: none.
- Deferred: functional dependencies, associated types, higher-rank types,
  numeric promotion changes, accepting overlapping instances, and speculative rewrites.

### JN-PATTERN-FUTURE-FORMS-PLAN-001

- Smallest unblocker: none is promotion-ready after guard-only case-arm
  semantics, top-level case-arm or-patterns, and lambda-parameter or-patterns
  landed.
- Decision needed: deferred by maintainer on `2026-06-30`; keep pattern
  synonyms blocked for now. Define a separate pattern-synonym contract only if
  future pattern forms are explicitly reopened.
- Recommended default: keep pattern synonyms blocked with no candidate child
  until a concrete binder/type/runtime contract, syntax, target paths, and
  focused verification are accepted.
- Candidate child: none currently.
- Target paths: not set until the next pattern-synonym or future-form contract
  is accepted.
- Verification: `bash scripts/check-execution-queue.sh`;
  `bash scripts/check-docs.sh`.
- Not in scope: re-promoting guards, top-level case-arm or-patterns, or
  lambda-parameter or-patterns, adding multiple pattern forms at once, pattern
  synonyms without a concrete contract, nested/grouped or-patterns, lambda
  guards, generic solver behavior, or any legacy compiler work.

### JN-PRIMITIVE-SURFACE-EXPANSION-PLAN-001

- Smallest unblocker: none currently promotion-ready after the direct typed
  integer-to-`Float`/`Float64` promotion child landed.
- Decision needed: choose a later primitive delta separately. Direct binary
  typed integral promotion is now implemented only for arithmetic, comparison,
  and equality with a `Float`/`Float64` peer.
- Recommended default: keep mixed-width float behavior, `Float16`/`Float32`
  promotion, operator-value or section promotion, user-defined operator
  behavior, and broader solver/defaulting behavior blocked behind their own
  contracts.
- Candidate child: none currently.
- Target paths: not set until the next primitive contract is accepted.
- Verification: `bash scripts/check-execution-queue.sh`;
  `bash scripts/check-docs.sh`.
- Not in scope: re-promoting `JN-PRIMITIVE-LITERAL-SUFFIX-CONTRACT-001`,
  changing the completed suffix, Float64 integer-literal, or typed
  integer-to-Float64 children, callable identity semantics, user-defined
  operator behavior, typeclass solver behavior, implicit promotion into
  `Float16` or `Float32`, mixed-width arithmetic, or operator value/section
  promotion.

### JN-RUNTIME-PRODUCTIZE-CLOSURE-PLAN-001

- Smallest unblocker: none is promotion-ready after the CLI help output child
  and explicit `-` stdin source selector child landed.
- Decision needed: choose a later runtime product delta separately if product
  work continues.
- Recommended default: keep the compile/run/help/stdin-selector baseline
  closed. Do not reopen runtime architecture, compile output, run output, stdin
  source selection, packaging, generated artifacts, or backend generation.
- Candidate child: none currently.
- Target paths: not set until the next product delta is accepted.
- Verification: `bash scripts/check-execution-queue.sh`;
  `bash scripts/check-docs.sh`.
- Not in scope: a second backend pipeline, generated artifact output, a bare
  `help` subcommand, or changes to compile/run/help/stdin semantics without a
  new contract.

### JN-PURITY-EFFECT-TYPING-PLAN-001

- Smallest unblocker: none currently; broader effect typing remains blocked
  after final defaulting and compiler-owned runtime evidence landed.
- Decision needed: none until module-method/export behavior and a concrete
  effect-system contract are clearer.
- Recommended default: do not promote partial effect typing opportunistically.
- Candidate child: none currently.
- Target paths: not set until a future effect-system contract is accepted.
- Verification: `bash scripts/check-execution-queue.sh`;
  `bash scripts/check-docs.sh`.
- Not in scope: runtime enforcement, inferred effects, effect types,
  cross-module purity graphs, or effect typing in signatures before a future
  contract lands.

### JN-ABSTRACTION-SEMANTICS-PLAN-001

- Completed accepted contract: [RFC 0019](../../rfcs/accepted/0019-generic-capabilities-and-library-names.md), with compiler and library implementation through `99a15625`.
- Retained baseline: one-parameter generic classes, inferred constructor kinds,
  ordinary methods, defaults, superclasses, transitive instance transport,
  bundled collection capabilities, all 183 public renames, Text mapping, and
  explicit-import Reduce. All required verification gates passed.
- Smallest unblocker: none; no source-backed next curation target remains.
- Decision needed: a separate accepted contract for further capability work.
- Ready child: none.
- Candidate child: none.
- Implementation receipt: [capabilities and library migration](../plans/compiler-integration.md#capabilities-and-library-migration).
- Deferred: functional dependencies, associated types, multi-parameter classes,
  automatic destination selection, Empty, parenthesized application heads,
  new class selectors, and broader hosted compiler work.
