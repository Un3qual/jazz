# Jazz RFCs

RFCs record durable language and compiler decisions. They explain why a
boundary exists and what future changes must preserve; they are not task plans,
release notes, or user documentation.

## Status directories

- `accepted/` contains decisions that govern ongoing work. An accepted RFC may
  be amended or superseded only by another accepted RFC.
- `proposed/` contains reviewable proposals. A proposal has no authority over
  public documentation, implemented behavior, or an accepted RFC.
- Active implementation plans and execution state belong under `.codex/`, not
  in this tree.

RFCs are repository design records. The public documentation website reads
only `docs/` and does not publish this directory.

## Accepted decisions

| RFC                                                                  | Decision                                         |
| -------------------------------------------------------------------- | ------------------------------------------------ |
| [0001](accepted/0001-language-authority-and-change-control.md)       | Language authority and change control            |
| [0002](accepted/0002-repository-productization.md)                   | Repository productization                        |
| [0003](accepted/0003-bootstrap-interpreter-profile.md)               | Bootstrap interpreter profile                    |
| [0004](accepted/0004-hosted-canonical-compiler.md)                   | Hosted canonical compiler                        |
| [0005](accepted/0005-typed-core-elaboration.md)                      | Typed-core elaboration                           |
| [0006](accepted/0006-lowered-ir-contract.md)                         | Lowered IR contract                              |
| [0007](accepted/0007-runtime-host-boundary.md)                       | Runtime host boundary                            |
| [0008](accepted/0008-parser-scale-and-performance-tiers.md)          | Parser scale and performance tiers               |
| [0009](accepted/0009-typed-core-closure-and-recursion.md)            | Typed-core closures and recursion                |
| [0010](accepted/0010-typed-core-conditional-control-flow.md)         | Typed-core conditional control flow              |
| [0011](accepted/0011-typed-core-scalar-pattern-cases.md)             | Typed-core scalar pattern cases                  |
| [0012](accepted/0012-static-pattern-coverage.md)                     | Static pattern coverage                          |
| [0013](accepted/0013-typed-core-tail-position-lowering.md)           | Typed-core tail-position lowering                |
| [0014](accepted/0014-typed-core-managed-text.md)                     | Typed-core managed Text                          |
| [0015](accepted/0015-typed-core-managed-products-and-variants.md)    | Typed-core managed products and variants         |
| [0016](accepted/0016-optional-backend-removal.md)                    | Optional backend removal                         |
| [0017](accepted/0017-alias-qualified-classes.md)                     | Alias-qualified classes                          |
| [0018](accepted/0018-direct-analyzed-runtime-facts.md)               | Direct analyzed runtime facts                    |
| [0019](accepted/0019-generic-capabilities-and-library-names.md)      | Generic capabilities and library names           |
| [0020](accepted/0020-operators-as-functions.md)                      | Operators as functions                           |
| [0021](accepted/0021-module-reexports-and-operator-transport.md)     | Module re-exports and operator transport         |
| [0022](accepted/0022-hosted-compiler-removal.md)                     | Hosted compiler removal                          |
| [0023](accepted/0023-explicit-recursive-groups.md)                   | Explicit recursive groups (superseded)           |
| [0024](accepted/0024-explicit-case-arm-terminators.md)               | Explicit case-arm terminators                    |
| [0025](accepted/0025-direct-kernel-builtins.md)                      | Direct kernel builtins                           |
| [0026](accepted/0026-lambda-only-implicit-recursion.md)              | Lambda-only implicit self-recursion (superseded) |
| [0027](accepted/0027-consistent-numeric-values-and-ambient-scope.md) | Consistent numeric values and ambient scope      |
| [0028](accepted/0028-explicit-pattern-lambda-delimiters.md)          | Explicit pattern-lambda delimiters               |
| [0029](accepted/0029-compiler-complexity-behavior-clarifications.md) | Compiler complexity behavior clarifications      |
| [0030](accepted/0030-scope-wide-bindings-and-initialization.md)      | Scope-wide bindings and initialization           |
| [0031](accepted/0031-qualified-syntax-and-module-parsing.md)         | Qualified syntax and module parsing              |
| [0032](accepted/0032-uniform-explicit-type-argument-order.md)        | Uniform explicit type-argument order             |
| [0033](accepted/0033-runtime-numeric-conversion-checks.md)           | Runtime numeric conversion checks                |

RFCs 0023 and 0026 are historical decisions superseded by
[RFC 0030](accepted/0030-scope-wide-bindings-and-initialization.md).

## Proposed decisions

None currently.

## Process

Open a proposal only for a decision that should outlive its implementation
plan. Number it when it is ready for review, place it under `proposed/`, and
describe one coherent decision. Record alternatives only when they clarify the
selected boundary.

Acceptance requires maintainer approval, a coherent durable boundary, and an
explicit distinction between current behavior and any authorized future
contract delta. A future delta need not already match the current public
contract or implementation; acceptance constrains subsequent work without
claiming that the behavior is available. Move the file to `accepted/` and
change its status in the same change.

When an accepted semantic delta is implemented, update the public contract,
implementation, behavior tests, rationale, and any required migration notes in
one coordinated change. Until then, existing public documentation and verified
implementation remain the operational truth.

## Template

```markdown
# RFC NNNN: Title

Status: Proposed
Date: YYYY-MM-DD
Supersedes: None.

## Decision

State the durable choice and its boundaries.

## Context

Explain the problem, relevant constraints, and why a durable decision is
needed.

## Consequences

Describe the benefits, costs, follow-up requirements, and explicit non-goals.
```
