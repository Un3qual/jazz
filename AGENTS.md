# Jazz Repository Guidance

Make sure you commit along the way as needed.

## General Rules

- Prefer concise solutions for current problems. Still keep in mind future plans, but channel "YAGNI". Don't overcomplicate a solution "just in case" things may change or requirements may expand in the future.
- Don't add unnecessary regression tests for every single review comment. Analyze whether it is worth adding a regression test before blindly adding one when the issue may just be something like a one time typo or mistake.
- Overall, be deliberate about each test you add and consider if it is actually needed, if it will prevent future issues, etc.
- Judge compiler improvements by correctness, source complexity, CPU performance,
  allocation and runtime memory. Compiled binary size is not a priority for
  deciding whether to keep or reject an improvement.

## Haskell Style

- Use advanced Haskell features and language extensions when they simplify or reduce code, or improve maintainability. Evaluate the concrete benefit rather than avoiding features categorically.
- Keep algorithms navigable: extract independently meaningful stages into typed top-level helpers when a local group mixes responsibilities or hides significant inputs. Keep small context-specific helpers local.
- Prefer source lines around 100 columns; rework executable expressions beyond 120 columns. Wrap signatures, constructor applications, comprehensions and diagnostic builders at meaningful boundaries. Preserve literal contents and explicit catalogues when their shape is useful.
- Use normal multiline layout for cases, lets and do blocks instead of semicolon-packed expressions. Use standard Control/Data combinators when they make effect, failure and traversal order clearer.
- Formatter and linter success do not replace review of function scope, nesting, names and data flow. Preserve lazy evaluation, diagnostic ordering and speculation boundaries when simplifying plumbing.

## Active Compiler Paths

- `src/` contains the active Haskell compiler and runtime implementation.
- `jazz/` contains the active Jazz-authored standard library.
- `app/` contains the active command-line entry point.
- `test/` contains the active compiler, runtime, CLI, and repository tests.
- These root directories are the only active compiler paths.

## Execution Rules

- Dispatch work from `.codex/execution/queue.toml` and keep active implementation plans under `.codex/plans/`.
- Treat `.codex/execution/` and `.codex/plans/` as internal project state; neither location defines public language behavior.
- Implement compiler behavior, APIs, runtime, parser, analyzer, and code generation in the active root paths only.
- Point implementation documentation to root paths such as `src/Jazz/`, `jazz/`, `app/`, and `test/Jazz/`.
- Treat `docs/language/` and `docs/reference/` as the public language contract.
- Treat current `src/`, `jazz/`, and `test/` behavior as implementation evidence, accepted RFCs as authoritative durable decisions, and roadmap material as non-normative.

## Compiler Implementation Policy

- The Haskell compiler is the sole active compiler implementation; new features
  do not require hosted frontend parity or mirrored schemas.
- Preserve the Jazz standard library and ordinary language/runtime coverage.
- Self-hosting is deferred under RFC 0022 and requires an explicit execution
  goal and fresh accepted design. Historical plans do not authorize restoration.
