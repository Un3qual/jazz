# RFC 0029: Compiler complexity behavior clarifications

Status: Accepted
Date: 2026-10-01
Supersedes: Earlier incidental parser expectation, dependency tie, marker-scope and exact witness-selection behavior where specified below.

## Decision

The maintainer approved these bounded changes during the compiler complexity
discussion and its independent review. Acceptance authorizes implementation;
the status table distinguishes that authority from shipped behavior.

| Clause           | Authorized behavior                                                                                                                                                                                                                                                                                                                                                                    | Implementation                          |
| ---------------- | -------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------------- | --------------------------------------- |
| D15              | At the selected parser failure location, retain distinct merged expectations in stable order with the offending token or end-of-input and its location.                                                                                                                                                                                                                                | Implemented; compiler complexity task 3 |
| D17              | Each capability constraint and implementation has one parenthesized target type. Empty, absent and multiple targets fail parsing with E0001. The one type may be a tuple or an application with several type arguments.                                                                                                                                                                | Implemented; compiler complexity task 3 |
| D51/D52; R02/R03 | Within an unmarked declaration, reject each explicit reference to a known marked callable, including passing, storing, returning, capturing and unreachable branches. Restrictions also apply through nested declarations and lambdas; an inner marker cannot lift an outer unmarked restriction. A known marked scalar remains allowed, and applying one retains E2006 without E1010. | Implemented in Task 9                   |
| D13              | Resolve the unit body before public export selection in ordinary, standalone and Prelude entry paths. Type checking still follows export selection.                                                                                                                                                                                                                                    | Implemented — Task 11                   |
| D14              | Traverse sibling dependencies in ascending structural module-path order, placing `A::B` before `A1`. Preserve dependency-first topology and runtime activation semantics.                                                                                                                                                                                                              | Implemented — Task 11                   |
| D46; R01         | Non-exhaustiveness may choose a different valid missing witness. Its choice remains deterministic, readable and compatible with source constructor nameability; exhaustiveness and unreachable-arm results remain unchanged.                                                                                                                                                           | Implemented — Task 12                   |

## Context

Compiler simplification exposed behavior tied to duplicated parser expectations,
entry-specific resolution order, rendered module paths, repeated coverage rows and
incomplete callable classification. These approved clarifications give those paths
one explicit contract while retaining their checking and runtime boundaries.
All clauses in the implementation table are now implemented.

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
with the implementation of each clause.

Implementation evidence lives in the compiler complexity plan and receipts under
`.codex/plans/`; those execution records do not define public language semantics.
