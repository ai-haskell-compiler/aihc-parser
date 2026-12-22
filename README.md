# aihc-parser

[![CI](https://github.com/ai-haskell-compiler/aihc-parser/actions/workflows/ci.yml/badge.svg)](https://github.com/ai-haskell-compiler/aihc-parser/actions/workflows/ci.yml)
[![GHC compatibility](https://github.com/ai-haskell-compiler/aihc-parser/actions/workflows/minimum-ghc.yml/badge.svg)](https://github.com/ai-haskell-compiler/aihc-parser/actions/workflows/minimum-ghc.yml)
[![Hackage](https://img.shields.io/hackage/v/aihc-parser.svg)](https://hackage.haskell.org/package/aihc-parser)

`aihc-parser` is a Haskell parser library. It parses modules, declarations,
expressions, patterns, and types into an AST, and can pretty-print that AST
back to source code.

Its goal is to accept exactly the same Haskell as GHC. One known difference is
that it rejects a float literal with an exponent of more than 100000, or less
than -100000. If you find a different one, please report it.

## Status

| Metric | Progress |
| --- | ---: |
| Parser tests | <!-- AUTO-GENERATED: START parser-progress --> `2460/2460` (`100.00%`) ●●●●● <!-- AUTO-GENERATED: END parser-progress --> |
| Lexer tests | <!-- AUTO-GENERATED: START lexer-progress --> `114/114` (`100.00%`) ●●●●● <!-- AUTO-GENERATED: END lexer-progress --> |
| Stackage packages parsed | <!-- AUTO-GENERATED: START stackage-progress --> `3327/3327` (`100.00%`) ●●●●● <!-- AUTO-GENERATED: END stackage-progress --> |

A weekly workflow updates these numbers. Stackage coverage shows how many
packages of a Stackage snapshot `aihc-parser` accepts. A package is a pass if
the parser accepts each source file that the `.cabal` file declares. Packages
that do not download, or that declare no Haskell sources, are not counted, and
neither are individual files that `ghc-lib-parser` rejects as well: GHC is the
reference, so a file GHC cannot parse says nothing about `aihc-parser`.

## A Quick Taste

```console
% echo 'main = putStrLn "hello world"' | aihc-parser-dev
Module {[DeclValue (PatternBind (PVar "main") (EApp (EVar "putStrLn") (EString "hello world")))]}
```

It understands modern GHC syntax too:

```console
% echo 'x = (.f.g)' | aihc-parser-dev -XOverloadedRecordDot
Module {[DeclValue (PatternBind (PVar "x") (EParen (EGetFieldProjection ["f", "g"])))]}
```

`aihc-parser-dev` reads from standard input and defaults to Haskell2010. Use
`--pretty` to emit Haskell source, `--language-edition GHC2024` to select an
edition, and `-XExtension`/`-XNoExtension` to enable or disable extensions.

Use it for source inspection, syntax-aware rewriting, Haskell syntax
experiments, or compiler-adjacent tools that want a regular library API instead
of reaching into GHC internals.

## What It Supports

`aihc-parser` tracks GHC's parser behavior. The test suite checks both whether
syntax is accepted and whether `aihc-parser` builds the same AST that GHC does.

For the current support overview, see
[aihc-parser-supported-extensions.md](docs/aihc-parser-supported-extensions.md).

## Optional Instances

The `Data`, `Generic`, and `NFData` instances take a long time to compile, so
the main library does not include them. They are in public sublibraries:

| Sublibrary            | Module                          | Instances                                               |
| --------------------- | ------------------------------- | ------------------------------------------------------- |
| `aihc-parser:data`    | `Aihc.Parser.Instances.Data`    | `Data` for the AST and `LexTokenKind`                   |
| `aihc-parser:generic` | `Aihc.Parser.Instances.Generic` | `Generic` for the AST, the tokens, and the parser types |
| `aihc-parser:nfdata`  | `Aihc.Parser.Instances.NFData`  | `NFData` for the AST, the tokens, and the parser types  |

To use the `NFData` instances, add the sublibrary to `build-depends`:

```cabal
build-depends:
  aihc-parser:{aihc-parser, nfdata}
```

Then import the module to bring the instances into scope:

```haskell
import Aihc.Parser.Instances.NFData ()
```

## Flat Parser

The public sublibrary `aihc-parser:flat` has a second, faster parser for the
full grammar. It makes the same AST as the main parser. The test suite runs the
two parsers on the same input and makes sure that they agree.
[BENCHMARKS.md](BENCHMARKS.md) compares their speed.

To use it, add the sublibrary to `build-depends`:

```cabal
build-depends:
  aihc-parser:{aihc-parser, flat}
```

The module `Aihc.Parser.Flat` has functions with the same names, arguments, and
result types as the functions of `Aihc.Parser`. Thus you can change the import
to change the parser:

```haskell
{-# LANGUAGE OverloadedStrings #-}

import Aihc.Parser.Flat (defaultConfig, parseModule)

parsed = parseModule defaultConfig "main = pure ()"
```

It also has `parseModuleImports`, which parses only the module header and the
imports.

`parseModuleWithWarnings` gives the same warnings as the main parser for a module
without errors. The flat parser gives no token trace.

## Caveats

`aihc-parser` is ready to try, but it has not had anything like GHC's years of
production exposure.

The intended behavior is exact GHC compatibility. Rejecting code that GHC
accepts is a bug. Accepting code that GHC rejects is also a bug, but that class
of bug is harder to test exhaustively, so some cases almost certainly remain.

## What Gets Tested

The test suite uses golden examples, GHC oracle checks, package fixtures, and
generated syntax. The core properties are:

- `parse ∘ pretty = id`: pretty-printed ASTs parse back to the same
  `aihc-parser` AST.
- `to_ghc_ast ∘ parse = ghc_parse`: parsed ASTs convert to exactly the same
  GHC AST that `ghc-lib-parser` produces.
- `parse`, `pretty`, `parens`, and shorthand rendering do not throw on generated
  inputs.

## Development

Run the complete local CI suite with `just check`, or the hermetic suite with
`nix flake check`. Run `just qc` for continuous deep QuickCheck fuzzing.

Run `just reports` (or `nix run .#generate-reports`) to update the status table
and [aihc-parser-supported-extensions.md](docs/aihc-parser-supported-extensions.md).
Run `just stackage-coverage` to measure the Stackage coverage only. Both
commands download the snapshot packages, so the first run takes a long time.

## Performance

[BENCHMARKS.md](BENCHMARKS.md) shows the parser time and the memory use
relative to `ghc-lib-parser`, measured on a Stackage snapshot. Every column is
a fraction of the baseline's, so lower is better.

Run `just benchmarks` (or `nix run .#generate-benchmarks`) to measure again and
write a new `BENCHMARKS.md`. The tool downloads the snapshot packages, so the
first run takes a long time.

The report also measures `aihc-parser` compiled by AIHC. A pinned AIHC
release compiles `tooling/aihc-parser-bench-aihc` in the Nix sandbox, with the
dependencies that `tooling/aihc-parser-bench-aihc/aihc.lock` gives
(`nix build .#aihc-parser-bench-aihc`). The release exists for macOS on ARM64
and Linux on AMD64 only. On other systems, the report does not have this row.

For optimisation work, `just bench-aihc-base` (or `nix run .#bench-aihc-base`)
is the short inner loop. Each iteration scans `core-libs/aihc-base` from the
`aihc` repository for its 263 Haskell files, reads them, parses them, and
forces every resulting `Module` with `deepseq`, which is what a downstream
compiler pass actually does with a parse tree. The file IO is inside the
measured time, as it would be for a real build. One iteration takes roughly
165 ms, and the corpus is pinned by commit in `flake.lock`, so numbers stay
comparable across machines and across days.

Forcing runs in two phases, mirroring a compiler front end: first the module
head and import list of *every* module, which is what a driver needs before it
can order the batch, and only then the declarations and parse errors. Every
parse tree therefore stays live for the whole iteration, so peak heap reflects
holding the batch rather than one module at a time.

The benchmark executable links against the threaded RTS, matching how AIHC
itself is built, but defaults to `-N1`: this workload is sequential, and the
parallel GC a larger `-N` turns on costs wall time and adds variance. `-rtsopts`
is on, so `+RTS -N4 -RTS` is still available for a deliberate experiment.

```bash
nix run .#bench-aihc-base -- --warmup 1 --iterations 5 --gc-stats +RTS -T -RTS
```

`Allocated` and `Max live` from `--gc-stats` are byte-identical between runs of
the same binary, so they are the better primary signal; treat wall time as
confirmation. Bumping the pinned commit in `flake.nix` changes the corpus and
makes new numbers incomparable with old ones.
