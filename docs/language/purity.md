---
title: Effect markers
description: Explicit callable-reference rules for Jazz declarations marked with !.
sidebar_position: 10
---

Jazz uses a trailing `!` as an interim effect marker. The compiler enforces
these rules for bindings and methods:

- An unmarked declaration cannot explicitly reference a known callable whose
  name ends in `!`. This includes calls, aliases, passing, storing, returning and
  capturing the callable, including in unreachable branches.
- The restriction extends through nested declarations and lambdas. A nested
  marked declaration cannot lift an enclosing unmarked restriction.
- A marked declaration may reference either kind of name when it is outside an
  enclosing unmarked declaration. Top-level expression statements are permissive.

Fragment:

<!-- jazz-example: fragment -->

```jazz
import IO as Console.
emit! = \(item) -> Console::writeStdout! item.
direct! = \(item) -> emit! item.
emitAlias! = emit!.
```

Naming either `direct!` or `emitAlias!` without the final `!` is an `E1010`
error. Callable classification uses checked declaration identities and types,
including forward and recursive references. A failed enclosing expression still
allows independent declarations to be checked. Checking a rejected body can stop
before collecting further callable facts, so secondary marker diagnostics can be
omitted. The restrictions above still apply to every otherwise well-typed body.

Marked scalar values remain valid: `n! = 1. n = n!.` is accepted. Applying the
scalar, as in `n! 0`, produces the ordinary application type error `E2006`,
without `E1010`. A trailing marker alone does not make a value callable.

The [IO module](../standard-library/io.md) follows this naming convention.
The absence of a marker does not prove that a function is free of effects.

A full effect system remains deferred. The bounded rule rejects
`alias = identity emit!.` because it explicitly mentions a known marked callable.
It also covers ordinary higher-order calls and `$` in unmarked declarations.
It does not infer effects through an unmarked function parameter: a helper
`invoke = \(f, x) -> f x.` remains valid, and a marked entry point can pass
`emit!` to that helper. Effect types, effect polymorphism, effects hidden inside
returned values or containers, and runtime marker checks are outside this rule.
