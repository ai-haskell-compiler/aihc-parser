# aihc-parser-flatparse-layout

This package is a prototype. It examines one question: can a parser that
uses [flatparse](https://hackage.haskell.org/package/flatparse) do the
Haskell layout rule, including the parse-error(t) rule?

The answer is yes, if the parser makes the layout decisions. The token
stream does not change.

## The problem

The Haskell Report closes an implicit layout block when the next token `t`
is not valid in the block but a `}` is valid (the parse-error(t) rule).
Thus the lexer cannot close all blocks alone. The parser must help.

The main `aihc-parser` uses megaparsec. Its parser tells the token stream
to add a virtual `}` (see `closeImplicitLayout` in
`src/Aihc/Parser/Internal/Common.hs`). That works because the layout state is
part of the megaparsec input, so backtracking also restores it.

flatparse does not support this:

- The input is a strict `ByteString`. There is no stream type, so the parser
  cannot add a token to the input.
- The only state that flatparse restores on backtracking is the reader
  environment and one `Int`. Mutable state in `ParserIO` or `ParserST` is
  not restored.

## The design

A flatparse lexer (`Aihc.Parser.FlatLayout.Lexer`) reads the UTF-8 bytes of
the source once. For each token it writes a tag byte and three byte offsets
(start, end, and start of the line) into growable unboxed arrays. It makes no
record and no `Text` for a token. The tag bytes become the `ByteString` that
the parser reads, so the byte offset of a tag is the token index. The parser
gets the text of a token as a slice of the source, without a copy, only when
the syntax tree needs it. It computes the column of a token from the offsets
only for a token that starts a line or opens a block.

The parser in `Aihc.Parser.FlatLayout` does the layout rule:

| Layout part | flatparse mechanism |
| --- | --- |
| The current block and its indentation | The reader environment. A block parser sets it with `local`. |
| A token that starts a line at or to the left of the block indentation | The token primitive fails (`layoutGuard`). This stops the current item. |
| A virtual `;` | A parser that consumes nothing (`virtualSemi`). It records a grant in the `Int` state, so that the token is visible again. |
| A virtual `{` | The block parser grants the first token of the block. |
| A virtual `}` | The block parser returns. |
| The parse-error(t) rule | An item stops where it cannot continue. No separator follows, so the block returns, and the enclosing parser continues at the same token. |

The `Int` state holds one grant: the token index and the block indentation
of the token that already has its virtual `{` or `;`. Because the grant
includes the indentation, a grant for an inner block does not apply to an
outer block.

The special cases of the current layout engine in
`src/Aihc/Parser/Lex/Layout.hs` become plain grammar:

- `)`, `]`, `,`, `in`, `then`, `else`, and `where` close a block because no
  item can continue at them.
- `where` at the indentation of a `case` block: the block takes a virtual
  `;`, no alternative can start at `where`, and the block returns. The
  `where` then belongs to the declaration.
- DoAndIfThenElse: the `if` parser accepts an optional `;` before `then`
  and before `else`. No counter of nested `if` expressions is necessary.
- An empty block (`let in 1`): when the next token is not to the right of
  the enclosing block, the block parser returns an empty block.

## Commitment

flatparse backtracks on each failure. If an item fails after it consumed
tokens, the parser goes back to the start of the item, and the block ends
at the wrong place. Then the error message points to the wrong token, or
the parser can accept a wrong program.

The prototype uses `commit` (flatparse `cut`) after the first tokens of a
construct, for example after `=`, `->`, or `case`. A failure after that
point is an error, and an error does not backtrack. The test
`3:3: unexpected 'B', expecting an expression` shows the effect: without the
commitment, the `case` block would end before `A`, and the error would be at
a different token.

A full grammar needs this commitment at each place where megaparsec commits
now.

## Token trace

A token trace in the parser state does not work with flatparse, because
the state does not go back when the parser backtracks. The syntax tree of
the prototype keeps each layout decision (block kinds and the semicolons of
`if`). `layoutTokens` rebuilds the token stream with the virtual tokens
from the syntax tree.

## Tests

The tests in `test/Main.hs`:

- compare the layout decisions with expected text that has explicit braces,
- compare the layout-resolved token stream with the token trace of the
  main `aihc-parser` (`parseModuleWithTrace`),
- parse the explicit-brace form again and compare the syntax trees,
- check the error messages.

Run them with:

```bash
cabal test aihc-parser-flatparse-layout
```

## Limits

- The lexer knows only a part of Haskell 2010: ASCII identifiers, qualified
  names, operators, decimal numbers, characters, strings without gaps, line
  comments, and nested block comments. Pragmas are comments. It has no
  extensions.
- The grammar is small: function bindings, guards, `where`, `let`, `case`,
  `do`, `if`, lambdas, tuples, lists, and infix operators without fixity.
- There are no type signatures, data declarations, imports, or extensions.
- NondecreasingIndentation, MultiWayIf, `\case`, and Template Haskell quotes
  are not implemented. Each one is a parameter of the block parser.
- Error messages give only one expected item. flatparse does not merge the
  expected items of the alternatives.
