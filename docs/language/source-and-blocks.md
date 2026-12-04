---
title: Source and blocks
description: Learn Jazz source units, statement terminators, comments, and block evaluation.
sidebar_position: 2
---

Jazz evaluates executable statements in source order. Local value bindings are
visible throughout their module or block, including before their declarations. A terminal top-level expression is the result of a standalone program.
A program ending with a declaration has no output.

Fragment:

<!-- jazz-example: fragment -->

```jazz
answer : Int.
answer = 40 + 2.
answer.
```

Blocks introduce a lexical scope. Their statements run in order, bindings are
visible throughout the block, and a terminal expression supplies
the block's value. Constraints on that returned value participate in the enclosing
binding or call, just as they do for an unwrapped value. Discarded expressions
still need their constraints satisfied. An expression block must end with an
expression; an empty block or one ending with a declaration is a compile-time
`E2020` error. Standalone programs and modules may contain only declarations.

Fragment:

<!-- jazz-example: fragment -->

```jazz
{
  left = 20.
  right = 22.
  left + right.
}
```

Each local value name has one binding per scope. A second binding of the same
name is a compile-time error. A nested scope may shadow an outer name; closures
retain the binding identities selected where they were defined. Warnings can
report outer-name shadowing and unused bindings. Prelude names are ambient
imports and may be shadowed by local bindings.

A forward reference initializes its dependency when first needed. The result is
cached, so reaching the dependency's later declaration does not initialize it
again. Explicit expression statements keep their source order. Direct and mutual
[recursion](bindings-and-functions.md) use ordinary bindings.

A module owns an entire source unit and cannot be nested. Imports, data types,
capabilities, and operators belong at source or module scope; expression blocks
contain ordinary bindings, signatures, and expressions. See the
[expression grammar](../reference/expression-grammar.md) for the exact forms
and [lexical grammar](../reference/lexical-grammar.md) for comments and
terminators.
