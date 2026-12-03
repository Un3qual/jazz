---
title: Lexical grammar
description: Reference Jazz tokens, identifiers, literals, comments, escapes, and punctuation.
sidebar_position: 1
---

## Whitespace and comments

Unicode whitespace separates tokens. `#` starts a comment that continues to
the next newline. Jazz has no block-comment form.

## Identifiers

An identifier starts with a Unicode alphabetic character or `_`. Continuation
characters may also contain Unicode alphanumerics, `_`, `'`, and `!`. The `!`
suffix has [effect-marker meaning](../language/purity.md), but is lexically part of the
identifier.

Reserved words are `module`, `import`, `as`, `data`, `value`, `type`,
`constructor`, `class`, `impl`, `operator`, `if`, `then`, `else`, `case`,
and `of`. They cannot be used as ordinary names. `True` and `False` are literal
names. The fixity options `tier`, `precedence`, `left`, `right`, and `nonassoc`
remain ordinary identifiers outside an operator declaration. `trait` is also
an ordinary identifier.

Builtin declaration names are reserved across value, type, constructor, class,
method and lexical binder positions: `True`, `False`, `Int`, `Float`, `Bool`,
`Char`, `Text`, `List`, `Int8`, `Int16`, `Int32`, `Int64`, `UInt8`, `UInt16`,
`UInt32`, `UInt64`, `Float16`, `Float32`, and `Float64`. Module path segments and
import aliases are ordinary identifiers, including builtin spellings. Reserved
keywords cannot be module segments in either source or `--entry-module`.

## Literals

Integers are unsigned decimal digit sequences; negative values are expressed
with subtraction. Fractional literals require adjacent whole, dot, and
fractional digits, such as `1.25`. Without a suffix, the type is always
`Float64`. Optional adjacent suffixes `f16`, `f32`, and `f64` select a concrete
floating width; surrounding type signatures do not change it. Other suffix spellings are not numeric
syntax.

Character literals use single quotes and contain exactly one Unicode scalar.
Text literals use double quotes. Both accept `\\`, `\'`, `\"`, `\n`, `\r`,
`\t`, `\0`, and `\u{HEX}` with one to six hexadecimal digits. Surrogates,
values above `0x10FFFF`, raw newlines, invalid escapes, and unterminated
literals are `E0001` errors.

## Symbols

Structural symbols are `::`, `:`, `@`, `=`, `->`, `.`, braces, parentheses,
brackets, comma, and backslash. Operator runs use characters from
`!$%&*+-/<=>?^|~`. The lexer consumes the complete run before recognizing exact
structural spellings such as `=` and `->`. Neither `:` nor `@` belongs to an
operator run. Arrow and several comment-like symbols are reserved from
user-defined operators. `:` introduces a signature; `::` qualifies a name.

All tokens retain one-based line and column positions for
[diagnostics](diagnostics.md).
