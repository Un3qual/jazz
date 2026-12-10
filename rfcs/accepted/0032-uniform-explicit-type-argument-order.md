# RFC 0032: Uniform explicit type-argument order

Status: Accepted
Date: 2026-09-25
Supersedes: Class-parameter-first explicit type application in [RFC 0019](0019-generic-capabilities-and-library-names.md).

## Decision

Explicit type arguments for ordinary bindings and class methods follow the
first occurrence of each quantified variable in the function type, reading
from left to right. Variables appearing only in constraints follow the
variables in the function type. Direct method references, aliases, and module
exports preserve the order in the binding scheme. Constructors continue to use
the parameter order of their data declaration, including unused parameters.

The argument must have the kind of the selected parameter. Class evidence is
selected through ordinary constraints once their targets are determined.

## Context

Giving class parameters special precedence made explicit application depend on
whether a method was referenced directly or through a binding. A shared
instantiation rule gives both forms the same behavior and keeps type argument
order in the scheme that carries the other polymorphism facts.

This RFC records the rule specified in maintainer commit
`51f0df9828581179cd30a1129f91d4e53c20007b` and the subsequent authorization and
implementation recorded in `0865371116f0154424a6643df80cebd85a13baed` on 2026-09-25.

## Consequences

For a method with scheme `@{C(a)}: b -> a -> b`, `@Bool` selects `b`. The
second value argument can determine `a` and its implementation of `C`. Existing
explicit applications that intended to select the class parameter may need a
type annotation or a value argument to fix the target. See the public
[types and signatures guide](../../docs/language/types-and-signatures.md).
