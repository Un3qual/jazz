---
title: Bindings and functions
description: Define values, write lambdas, use partial application, and express recursion.
sidebar_position: 3
---

A binding gives an expression a name within its lexical scope. A signature
anywhere in the same scope constrains its inferred type; a disagreement is a
compile-time error. Duplicate signatures and signatures without a local binding
are errors. Imports precede other module statements. Signatures and binding bodies share
the module-wide declarations and imported names.

Fragment:

<!-- jazz-example: fragment -->

```jazz
sumValues : Int -> Int -> Int.
sumValues = \(left, right) -> left + right.
increment = sumValues 1.
increment 41.
```

Functions are curried. Supplying fewer arguments than a function accepts
returns another function, which is why `sumValues 1` can define `increment` above.
An ordinary lambda checks each parameter pattern when that argument is supplied.
A lambda with several parameters therefore has the same application behavior as
nested single-parameter functions. A function with several clauses waits for all
its arguments, then tries complete rows in source order. Partial application does
not select a clause early.

Each parameter row must bind distinct names, including names inside tuple,
constructor and alias patterns. Thus `\(x, x) -> x` is rejected in either function
syntax. Explicit nesting, such as `\(x) -> \(x) -> x`, can still shadow an outer
parameter. Alternatives within an or-pattern bind the same set of names.

Pattern lambdas enclose their clauses in braces and end every body with a period:

Fragment:

<!-- jazz-example: fragment -->

```jazz
classify = \{
  | (0) -> "zero".
  | (_) -> "other".
}.
classify 3.
```

At least one clause is required. All clauses have the same number of parameters,
and the final body needs its period too. Braces also delimit a nested pattern
lambda, so its clauses cannot be mistaken for clauses of the enclosing lambda.
Pipes remain available in patterns and body expressions. See
[control flow](control-flow.md) for exhaustiveness and clause selection.

To migrate an old unbraced pattern lambda, add braces around its clauses and a
period after each body. Keep the binding or expression statement's period after
the closing brace. Ordinary `\(x) -> x` lambdas are unchanged.

Local bindings are visible throughout their scope. A nested binding shadows an
outer name throughout the nested scope, including in its own initializer. Thus
`x = x + 1.` refers to itself; use a distinct name when computing a new value
from an outer binding.

Ordinary bindings generalize variables that are independent of their captured
environment, including constructor aliases and inferred numeric helpers. Each
use receives its own instantiation. Numeric literals still choose their ordinary
default types at their binding dependency-component boundary; an enclosing use
cannot later change a separately bound literal's default. A captured parameter
or a concrete signature still restricts the binding. An alias must satisfy its authored signature even when it names a kernel
primitive.

Direct and mutual recursion need no extra declaration form:

Fragment:

<!-- jazz-example: fragment -->

```jazz
even = \(n) -> if n == 0 then True else odd (n - 1).
odd = \(n) -> if n == 0 then False else even (n - 1).
even 4.
```

Inference discovers dependency components from resolved references. Mutually
recursive values without signatures are checked against shared monotypes and
generalized together. An explicit universal signature permits polymorphic
recursive uses; the body must satisfy that complete promise. Independent components
use source order to break ties. This inference order does not reorder runtime
statements.

Conditional or computed functions use the same visibility rule:

Fragment:

<!-- jazz-example: fragment -->

```jazz
fast = True.
countdown = if fast
  then \(n) -> if n == 0 then 0 else countdown (n - 1)
  else \(n) -> n.
countdown 3.
```

Bindings initialize once when execution reaches their declaration or an earlier
use demands them. A cached value is reused at later uses and at its declaration. Module
constructors, classes, implementations and default methods are also available
throughout the body, including to earlier initializers. This visibility does not
reorder explicit effects. Separate function invocations have separate local cells;
an escaping closure retains the cells it captures.
Certain initialization cycles, such as `x = x.`, `x = y. y = x.`, and
`x = x + 1.`, are compile-time errors (`E2021`). Other cycles are detected if
execution demands a value that is already being initialized (`E3021`). The
static check does not combine conditional branches or inspect called function
bodies. A cycle through an unchosen branch can therefore be harmless.

Migrate an authored `rec { ... }.` group by removing its wrapper. Replace repeated
same-scope bindings with distinct names or explicit nested scopes.

Application binds tighter than infix operators. Explicit type application uses
`@Type`, as described in [types and signatures](types-and-signatures.md).
