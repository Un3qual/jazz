# RFC 0030: Scope-wide bindings and initialization

Status: Accepted
Date: 2026-12-03
Supersedes: RFC 0023 explicit recursive groups and RFC 0026 lambda-only implicit self-recursion.

## Decision

Each lexical scope reserves its value bindings and signatures before resolving
initializers. A name has one value binding and at most one signature per scope.
The signature can appear before or after its definition. A nested value binding
shadows the outer value throughout the nested scope, including in its initializer.

Direct and mutual recursion use ordinary bindings. The compiler derives dependency
components from resolved references, checks unsigned recursive members against
shared monotypes, and generalizes the component after checking its members. An
explicit universal signature permits polymorphic recursion when the body satisfies
the full signature. Independent components have no specified checking tie order.

Execution visits active statements in source order. An earlier use can initialize a
later binding and cache its value. Reaching the declaration reuses the value, so
dependent initializers may run early without moving independent statements.
Imported modules leave their initializers available on demand.

The compiler rejects certain unconditional initialization cycles with `E2021`.
Other cycles are diagnosed with `E3021` if execution reenters an initializer that
is already running. Calls through completed recursive closures are ordinary calls.

## Context

This records the approved scope-wide declaration and automatic recursion rules
shipped by the elaboration replacement, and the subsequent approval to let
checking choose the diagnostic order among independent components. Reserving
bindings once makes forward uses and recursive uses follow the same lookup rule.
Keeping execution order separate from dependency checking preserves when explicit
statements run while letting an earlier statement demand its dependencies.

## Consequences

Remove the `rec { ... }.` wrapper from older recursive declarations. Give repeated
bindings distinct names or place them in explicit nested scopes. When a nested
initializer needs an outer value, choose a different name for the new binding.
