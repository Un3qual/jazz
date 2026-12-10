---
title: Types and signatures
description: Write primitive, function, tuple, list, generic, and constrained Jazz types.
sidebar_position: 4
---

Jazz infers the type of each expression. An explicit signature documents and
constrains that result; the program is rejected when the implementation cannot
satisfy it. Type variables allow one definition to work uniformly across
several concrete types, while capability constraints require specific
operations from those types.

Malformed or unsupported type syntax is a parser error (`E0001`). Each capability
constraint has one parenthesized target type; absent, empty or multiple targets
are syntax errors. The target may itself be a tuple or a type application with
several arguments. Superclass and implementation prerequisites must still refer
to the permitted bound variables; elaboration rejects invalid prerequisite
shapes. Unknown types and incompatible kinds are rejected during type checking (`E2009`).
Diagnostics identify the relevant signature or name.

Every variable in an authored signature is universally quantified. The body must
work for every choice of that variable, independently of captured values. An
annotation cannot make a captured monomorphic value polymorphic. Each use of a
signed binding gets a fresh instantiation, including recursive uses.

Constraints are validated and then normalized: exact duplicates and constraints
already implied by a stronger superclass promise need only one dictionary. Their
removal does not remove any authored type parameter. No redundancy warning is
currently emitted.

Numeric operations require matching operand types; `Int` and `Float` are the
aliases of `Int64` and `Float64`, including in capability implementations.
Inferred types use the concrete width names. Operators call ordinary functions and have the same
argument rules, including when used as values or sections. Use the target-named
conversion functions for mixed concrete types. [Runtime values](../reference/runtime-values.md)
lists the built-in types and their conversion behavior. A fractional literal
without a suffix always has type `Float64`; `x : Float32. x = 1.5.` is therefore
a type error. Write `x = 1.5f32.` or `x = toFloat32 1.5.` for that signature.

Named types can carry type parameters:

Fragment:

<!-- jazz-example: fragment -->

```jazz
data Box a = Box a.
extract : Box(Int) -> Int.
```

Parameters can also stand for type constructors. Jazz infers their kinds from
the declaration: complete value types have kind `Type`, and `List` has kind
`Type -> Type`.

Fragment:

<!-- jazz-example: fragment -->

```jazz
data Wrapped f a = Wrapped f(a).
keep : Wrapped(List, Int) -> Wrapped(List, Int).
keep = \(item) -> item.
```

Named constructors may be partially applied when an argument expects a
constructor. `List(a)` and `[a]` are equivalent. Datatype fields and term
signatures require complete types. Applying `Int` as a constructor,
overapplying a constructor, or forming an infinite kind is an error. An unused
parameter defaults to `Type` when its declaration group is checked; importing
the type preserves those fixed kinds.

This signature requires equality for its element type, while `identity` is
unconstrained:

Fragment:

<!-- jazz-example: fragment -->

```jazz
contains : @{Equatable(a)}: [a] -> a -> Bool.

identity : a -> a.
identity = \(item) -> item.
identity @Int 1.
```

Explicit type application selects the first generalized variable appearing in
the function type, reading left to right. Variables occurring only in constraints
follow those in the function type. This rule applies to ordinary bindings and
class methods; aliases and module exports preserve the order. Constructors use
their data declaration's parameter order, including unused parameters. For a method
of type `@{C(a)}: b -> a -> b`, `@Bool` selects `b`, while the second value
argument can determine `a` and its implementation. Adding a constraint does not
move its target ahead of variables in the function type.

The argument must have the selected parameter's kind. Constructors, aliases,
and qualified names all support `@`; parentheses around a name do not change
its meaning. A value without quantified parameters rejects `@`. To use explicit
application on a computed expression, first assign it to a polymorphic binding.

<!-- jazz-example: fragment -->

```jazz
data Wrapped f a = Wrapped f(a).
Wrapped @List [True].
```

See [capabilities](capabilities.md) for constraint selection and the
[expression grammar](../reference/expression-grammar.md) for exact type syntax.
