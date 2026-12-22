# aihc-parser-fuzz

This package is a target for the coverage-guided fuzzer `aihc fuzz`.
The program reads one module from its standard input.
It fails in these conditions:

- A parser raises an exception.
- The megaparsec parser and the flat parser disagree about the header
  extensions, the tokens, the imports, the module, or the existence of an error.
- A parser uses more time or memory than the limits of the fuzzer.

The base language is Haskell2010.
An input adds extensions with `LANGUAGE` pragmas.

## Run the fuzzer

The command `aihc fuzz` is not in a release of AIHC at this time.
Build `aihc` from the `main` branch of the
[AIHC repository](https://github.com/ai-haskell-compiler/aihc).
A build in that checkout does not contain the core libraries.
Thus, set `AIHC_CORE_LIBS_ROOT` to the root of the checkout.
Then, run this command in the root of this repository:

```bash
AIHC_CORE_LIBS_ROOT=/path/to/aihc aihc fuzz aihc-parser-fuzz \
  --seeds test/Test/Fixtures/oracle \
  --dictionary tooling/aihc-parser-fuzz/haskell.dict \
  --max-time 600
```

The corpus and the failures go into `.aihc-fuzz/aihc-parser-fuzz`.
Git ignores this directory.

To see a failure again, give the file to the program:

```bash
aihc-parser-fuzz < .aihc-fuzz/aihc-parser-fuzz/failures/FILE
```

For each defect, add a small test to the test suite of `aihc-parser`.

## Dictionary

`haskell.dict` has the keywords, the operators, the pragmas, and the extensions
that change the syntax.
When the lexer gets a new token, add the token to this file.
