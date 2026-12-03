# RFC 0024: Explicit case-arm terminators

Status: Accepted
Date: 2026-09-24
Supersedes: Implicit boundaries between case-arm bodies.

## Decision

Every case arm ends in a period: `case x { | 0 -> a. | _ -> b. }`.
The maintainer selected this syntax to simplify parsing. The final arm also
requires its period. Pattern-lambda clauses keep their existing syntax.

## Context

Using `|` both within expressions and between unterminated arms required
speculative pattern parsing and precedence-dependent boundary rules. Explicit
terminators let case bodies use the ordinary expression grammar.

## Consequences

Existing case expressions require migration. Pipes, guards and top-level
or-patterns retain their expression and pattern behavior. Historical parser
plans that preserve implicit boundary heuristics do not constrain this change.
