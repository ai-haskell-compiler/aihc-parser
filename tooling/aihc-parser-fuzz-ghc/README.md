# aihc-parser-fuzz-ghc

This package is a target for the coverage-guided fuzzer `aihc fuzz`.
The program reads one module from its standard input.
It parses the module with `aihc-parser` and with `ghc-lib-parser`.
It fails in these conditions:

- Only one of the two parsers gives an error.
- The two parsers give different syntax trees.
- `aihc-parser` or the comparison raises an exception.
- The program uses more time or memory than the limits of the fuzzer.

The base language is Haskell2010.
An input adds extensions with `LANGUAGE` pragmas.
The two parsers use the same extensions.

## Run the fuzzer

The [README of `aihc-parser-fuzz`](../aihc-parser-fuzz/README.md) tells how to
build `aihc`.
At this time, build it from the commit `69af3ffb1`.
The commit `2d8f6ea2c` of AIHC (pull request 4840) and the commits up to
`e62870647` cannot compile `ghc-lib-parser` 9.14.1.
The type checker reports an unsolved constraint in `GHC/Parser.y`.
Then, run this command in the root of this repository:

```bash
AIHC_CORE_LIBS_ROOT=/path/to/aihc aihc fuzz aihc-parser-fuzz-ghc \
  --seeds test/Test/Fixtures/oracle \
  --dictionary tooling/aihc-parser-fuzz/haskell.dict \
  --max-time 600
```

The corpus and the failures go into `.aihc-fuzz/aihc-parser-fuzz-ghc`.
Git ignores this directory.

To see the details of a failure, give the file to the program with the option
`--explain`:

```bash
cabal run aihc-parser-fuzz-ghc -- --explain < .aihc-fuzz/aihc-parser-fuzz-ghc/failures/FILE
```

For each defect, add a small test to the test suite of `aihc-parser`.

## How the comparison works

`aihc-parser-compat` converts the syntax tree of `aihc-parser` to the syntax
tree of GHC.
Then, a generic comparison finds the first difference between the two GHC trees.
The generic comparison examines each field, and it gives the position of the
difference.

An error message has the constructors at the difference, or the type of the
error.
It does not contain text of the input.
Thus, the fuzzer keeps one input for each type of defect.

A failure is not always a defect of `aihc-parser`.
It can also be a defect of the conversion in `aihc-parser-compat`.

Examine the message `only aihc-parser gives an error` with special care.
The parser of GHC accepts many inputs that a later stage of GHC rejects, for
example `x = [1, :3]` and `data M.A`.
`aihc-parser` is correct when it rejects such an input.
Compile the input with `ghc` to find out.

## Limits

The comparison ignores these parts:

- Source locations, comments, and the source text of literals.
- The contents of pragmas that `aihc-parser` keeps as raw text, for example
  `INLINE`, `SPECIALIZE`, `MINIMAL`, `COMPLETE`, and `ANN`.
- The category and the text of a `WARNING` or a `DEPRECATED` pragma.

The program accepts these inputs without a comparison:

- Modules with `CPP`, `DependentTypes`, or `NoListTuplePuns`.
- Modules that `aihc-parser` rejects and the renamer of GHC always rejects.
  Examples are an empty `do` block, and an expression at the top level without
  `TemplateHaskell`.
