# RFC 0029: Compiler complexity behavior clarifications

Status: Accepted
Date: 2026-10-01
Supersedes: [RFC 0021](0021-module-reexports-and-operator-transport.md) on body resolution before export selection and structural ordering of sibling dependencies.

## Decision

The maintainer approved these rules, which the compiler implements.

- At the selected parser failure location, retain distinct merged expectations
  in stable order with the offending token or end-of-input and its location.
- Each capability constraint and implementation has one parenthesized target
  type. Empty, absent and multiple targets fail parsing with `E0001`. The one
  type may be a tuple or an application with several type arguments.
- Within an unmarked declaration, reject each explicit reference to a known
  marked callable, including passing, storing, returning, capturing and uses in
  unreachable branches. Enforce the restriction through nested declarations
  and lambdas, even when an inner declaration has a marker. A known marked
  scalar remains allowed, and applying one reports `E2006` without `E1010`.
- Resolve the unit body before public export selection in ordinary, standalone
  and Prelude entry paths. Type checking follows export selection.
- Traverse sibling dependencies in ascending structural module-path order,
  placing `A::B` before `A1`. Keep the graph dependency-first and preserve
  runtime activation rules.
- Report a deterministic, readable missing witness that respects which
  constructors are nameable in source. The compiler may choose any valid
  witness that meets these rules.
  Keep the exhaustiveness and unreachable-arm rules of
  [RFC 0012](0012-static-pattern-coverage.md).

## Context

Compiler simplification exposed behavior tied to duplicated parser expectations,
entry-specific resolution order, rendered module paths, repeated coverage rows and
incomplete callable classification. This RFC retains the single-target
capability model of [RFC 0019](0019-generic-capabilities-and-library-names.md)
and defines where malformed target lists are rejected. It replaces earlier
implementation defaults for parser expectations, explicit references to marked
callables, and missing-witness selection.

## Boundaries

Purity enforcement is retained. `alias = identity emit!.` is rejected when `emit!`
is known callable; `alias! = identity emit!.` is allowed outside an enclosing
unmarked declaration. An ordinary generic `identity = \(x) -> x.` remains
unmarked. The interim rule does not infer hidden effects through arbitrary
higher-order or container flows; a full effect system remains a separate design.
Forward and recursive callable classification must complete at a checking
boundary rather than treating an unresolved type variable as a known scalar.
Independent diagnostics from failed checking remain available without publishing
a successful checked tree or duplicating marker reports.

Runtime action order, shared recursive/deferred cells, dictionary memoization,
failure sharing, callable attribution and escaped closures remain unchanged.
Dependency modules install their bindings without activating their top-level
expression actions; the entry path keeps its existing activation behavior.
Float validation preserves exact range checks and exact-decimal-to-Double-then-
width rounding. Required expression-block results and supported implementation
heads retain their existing language rules.

## Consequences

Malformed capability target cardinalities now use a syntax error rather than a
later declaration error. Write a compound target inside the singular target
parentheses, such as `C((Int, Text))` or `C(Result(Text, Int))`.

Pure declarations that explicitly reference a known marked callable must be
marked or reorganized so the reference belongs exclusively to a marked
declaration outside an unmarked declaration. Marking a nested helper alone does
not permit that reference inside an unmarked outer body.

Consumers of malformed-input diagnostic text or exact missing-witness strings
should use the stable diagnostic code and semantic facts. Diagnostic location,
parse commitment, visibility and independent error collection retain their
specified boundaries. Update the relevant public contract and behavior tests
when changing these rules.
