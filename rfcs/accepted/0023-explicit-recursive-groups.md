# RFC 0023: Explicit recursive groups

Status: Accepted
Date: 2026-09-23
Supersedes: Implicit mutual-recursion discovery across ordinary statements.

> Superseded by [RFC 0030](0030-scope-wide-bindings-and-initialization.md).

## Decision

Declare mutually recursive bindings together in `rec { ... }.`. The maintainer
selected explicit groups while retaining sequential bindings and rebinding.
This is an authorized language change; existing public documentation describes
operational behavior until implementation and migration ship together.

A recursive group contains named bindings and their immediately preceding
signatures. Each name occurs once in a group. All group names are visible in
every member initializer, shadowing earlier bindings with those names. The group
does not introduce a private scope: its bindings remain visible afterwards.
Inference checks the members once, in source order, using shared monotypes,
then generalizes the group together. Ordinary statements cannot be interleaved
with its members. Nested expression blocks may contain their own groups.

Outside a group, bindings remain sequential and may be rebound. Initializers
refer to the nearest earlier declaration when one exists. Existing direct
self-recursion remains supported. A reference to a later ordinary binding is
an error, even when the two bindings would form an inferred cycle.

## Context

Implicit interleaved groups require speculative inference, cached previews,
invalidation, rollback, and variable reservations merely to decide what an
intervening statement may use. Explicit groups give that boundary to the author
and allow those mechanisms to be deleted. Move dependencies before a group and
uses after it when migrating; do not silently reorder effectful expressions.

## Consequences

The runtime remains lazy and preserves definition-site captures, evidence
passing, numeric representations, and binding memoization. This decision does
not remove capabilities, numeric widths, or the Jazz standard library.

## Verification policy

Tests protect accepted and rejected programs, inferred polymorphism, lexical
capture, diagnostics, and execution. Exact fresh-variable counts and speculative
work are implementation details, not compatibility requirements. Historical
completed plans that froze them do not constrain this redesign. Prefer ordinary
Jazz source fixtures and a shared assertion runner to one Haskell wrapper per
program. Compiler-invariant tests remain appropriate where they establish a
soundness property that source-level tests cannot observe.
