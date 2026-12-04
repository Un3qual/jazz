---
title: CLI reference
description: Reference Jazz command-line modes, source selection, Prelude control, and runtime observations.
sidebar_position: 4
---

```text
Usage: jazz [--run] [options] [source.jz]
       jazz [--run] --entry-module Module::Path [--module-root DIR...] [options]
```

## Modes and source selection

| Form                  | Behavior                                  |
| --------------------- | ----------------------------------------- |
| no source or `-`      | read standalone source from stdin         |
| `source.jz`           | read one standalone source file           |
| `--entry-module A::B` | load a module graph; default root is `.`  |
| `--run`               | evaluate and print the final value        |
| no `--run`            | parse and analyze; clean success is quiet |

Repeated `--module-root DIR` flags preserve order and require an entry module.
A source selector and entry module are mutually exclusive.

A required space-separated value cannot start with `-`, except for the single
dash. Prefix filesystem paths with `./` when their names begin with a dash;
`--runtime-profile=--trace.json` also accepts an explicit leading-dash path.
A following option reports the missing value before any input is read. Help
retains priority even when it follows an option that normally requires a value.

Source files, module files, Prelude input and stdin are decoded as UTF-8.
Missing files, failed reads or decoding, and successful empty input remain distinct.
Final CLI stdout and stderr output is UTF-8. A final write or flush failure exits
with status 2 and reports `E5006` on stderr when possible.

## Prelude and warnings

`--prelude PATH` selects an explicit Prelude; `--no-prelude` disables it. They
cannot be combined. `JAZZ_PRELUDE` is used only when neither CLI form selects a
Prelude.

`--list-implementation=haskell|jazz` selects the bundled Prelude's list `map`
and `filter`, including `List::map` and `List::filter` when the loaded List source
matches the bundled standard library. Custom modules are unchanged. The default is `haskell`,
which uses the interpreter's existing Haskell kernels. `jazz` executes ordinary
Jazz traversal functions; it requires the bundled Prelude, so it cannot be
combined with `--prelude`, `--no-prelude`, or `JAZZ_PRELUDE`. A space-separated
value is also accepted. This comparison option leaves other collection instances
unchanged and works in compile and run modes, including runtime observations.

`--stdlib-implementation=haskell|jazz` independently selects List reverse,
Text length/equality/concat/fromChars, Prelude `hd`/`tl`, Boolean equality/show,
and Char `isHexDigit`. The default is `haskell`; the space-separated form is
also accepted. Internal Prelude reversals follow this switch, including those
used by Jazz map/filter. List length/equality and Boolean `not` already use Jazz.
The same bundled-Prelude requirement applies, and only exact bundled List/Text/Char
sources (allowing CRLF) are selectable. Custom modules keep their own definitions.

Jazz implementations use ordinary calls, branches and traversal over the existing
Haskell scalar/storage primitives. Empty `hd`/`tl` branches retain the native
`E3009`/`E3010` error kernels; nonempty access is Jazz pattern matching.
`isHexDigit` remains ASCII-only, and Text length counts Unicode characters.
Jazz concat/fromChars repeatedly append packed text, so growing inputs can cause
quadratic copying. This flag is for implementation/profile comparisons and does
not enable a text builder or change the default backend.

Warning controls include `-Wcategory`, `-Wno-category`,
`-Werror=category`, `-Werror`, and `-Wnone`. `--warnings-config PATH` selects a
config file. Resolution precedence is CLI, environment, project config, then
the silent default. Environment variables are `JAZZ_WARNING_FLAGS`,
`JAZZ_WARNING_ERROR_FLAGS`, and `JAZZ_WARNING_CONFIG`; the default project file
is `.jazz-warnings`.

## Runtime observations

`--runtime-stats`, `--runtime-stats=human`, and `--runtime-stats=json` report
deterministic semantic statistics on stderr. `--runtime-profile=PATH` writes a
deterministic Speedscope profile atomically. These options require `--run`.

Determinism applies to repeated execution with the same compiler and inputs.
Evaluator transitions, continuation depth, cache activity, and profile event times
can change when the implementation changes. Compare these measurements using the
same compiler version; their exact values are not a language compatibility contract.

Profile time counts semantic transitions, not elapsed time or CPU samples.
A transition can perform different amounts of native work. Each source lambda
body has an identity based on its owner and node, with curry stages distinguished;
its display name does not determine aggregation. Supplied implementation bodies
remain distinct, inherited defaults share their source body, and logical method
calls remain separate from body execution. Full profiles retain event history.

Closure capture statistics count the references retained in each closure's
environment. Ordinary bindings, evidence parameters and dictionary-selection
references each count once. The counters do not inspect method tables.

`--help` and `-h` print help to stdout without reading source, Prelude, or
configuration files. After successful run-mode evaluation, [`IO.exit!`](../standard-library/io.md)
may request any process status from `0` through `255`; that status becomes the
CLI status and suppresses the final-value print. Invalid arguments and read
failures for positional input, stdin, an explicitly selected Prelude, or a
warning config file exit with status 2. Module graph read failures and other
compile or runtime errors exit with status 1. See [diagnostics](diagnostics.md).
