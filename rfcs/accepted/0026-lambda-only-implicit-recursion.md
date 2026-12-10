# RFC 0026: Lambda-only implicit self-recursion

Status: Accepted
Date: 2026-09-24
Supersedes: RFC 0023 allowance for implicit self-recursion through arbitrary initializers.

> Superseded by [RFC 0030](0030-scope-wide-bindings-and-initialization.md).

## Decision

An ordinary binding may introduce its own name into its initializer only when
the initializer is a lambda. Parenthesized and pattern lambdas count as lambdas.
An earlier binding with the same name still takes precedence outside `rec`.

Other initializers use ordinary sequential lookup. Self-recursion through an
`if`, `case`, block, alias, section, or application requires `rec { ... }.`.
This also applies to alias-only self cycles. An unresolved reference reports the
ordinary unbound-name diagnostic; signatures do not change lexical visibility.
Nonrecursive bindings and aliases of existing names need no group.

Explicit groups retain RFC 0023 visibility, signatures, group generalization,
and source order. Their initializers may produce functions through any of the
supported expression forms. Evaluation remains lazy, with runtime cycle checks.

## Context

The maintainer approved retaining concise recursive lambda definitions while
requiring explicit groups for elaborate recursive initializers. Syntax now
selects implicit visibility. Checked binding types select runtime function setup;
neither decision needs speculative callable-shape discovery through aliases,
branches, or lazily tied definition environments.

## Consequences

Migrate a non-lambda self-recursive definition by wrapping the binding and its
adjacent signature in a single-member `rec` group. This does not change the
selected branch, captured earlier values, or evaluation order. Runtime alias
cycles and the separately tracked escaped-closure lifetime defect remain distinct.
