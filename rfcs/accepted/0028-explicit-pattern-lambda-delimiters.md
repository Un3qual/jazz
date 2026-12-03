# RFC 0028: Explicit pattern-lambda delimiters

Status: Accepted
Date: 2026-09-25
Supersedes: RFC 0024's preservation of implicit pattern-lambda clause boundaries.

## Decision

Pattern lambdas use braces and period-terminated clause bodies:
`\{ | (0) -> 10. | (_) -> 20. }`. At least one clause is required, and
the final clause also ends with a period. Ordinary `\(x) -> x` lambdas
retain their syntax. The maintainer authorized explicit delimiters following
the twelfth complexity review.

## Context

Implicit clause boundaries required scanning balanced parentheses after a pipe
to guess whether a clause was beginning. Braces and periods let clause bodies
use the ordinary expression grammar, including nested pattern lambdas and pipes.

## Consequences

Existing pattern lambdas require migration; the old unbraced form is no longer
accepted. Wrap the clauses in braces and add a period after each body. A binding
or expression statement still needs its own period after the closing brace.
Clause order, equal arity, currying, or-patterns, recursion, coverage checking,
and lowering to lambdas and a case retain their existing behavior. No second
parser mode or new core representation is added.
