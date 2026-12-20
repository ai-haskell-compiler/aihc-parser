{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.FlatLayout.Lexer
-- Description : A flatparse lexer that writes a compact token array
-- License     : Unlicense
--
-- The lexer reads the UTF-8 bytes of the source once. For each token it
-- writes a tag byte and three offsets into growable unboxed arrays (see
-- "Aihc.Parser.FlatLayout.Tokens"). It does not make a record or a 'Text'
-- for a token.
--
-- The lexical syntax is a small part of Haskell 2010: identifiers with ASCII
-- letters, qualified names, operators, decimal numbers, characters and
-- strings, special characters, line comments, and nested block comments.
-- Pragmas are block comments. Other characters become 'TagUnsupported'
-- tokens.
module Aihc.Parser.FlatLayout.Lexer
  ( lexSource,
  )
where

import Aihc.Parser.FlatLayout.Tokens
import Control.Monad (forM_)
import Control.Monad.ST (ST, runST)
import Data.Array.Base (unsafeAt, unsafeRead, unsafeWrite)
import Data.Array.ST (STUArray, getBounds, newArray_)
import Data.Array.Unboxed (UArray)
import Data.Array.Unsafe (unsafeFreeze)
import Data.ByteString (ByteString)
import Data.ByteString qualified as BS
import Data.ByteString.Internal qualified as BSI
import Data.Char (isAsciiLower, isAsciiUpper)
import Data.STRef (STRef, newSTRef, readSTRef, writeSTRef)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Encoding qualified as TE
import Data.Word (Word8)
import FlatParse.Basic qualified as FB
import Foreign.Storable (pokeByteOff)

-- | A lexer error: the byte offset and the message.
type LexError = (Int, Text)

type L s = FB.ParserST s LexError

-- | The growable arrays of the lexer.
data Bufs s = Bufs
  { bufTags :: !(STUArray s Int Word8),
    bufStarts :: !(STUArray s Int Int),
    bufEnds :: !(STUArray s Int Int),
    bufLineStarts :: !(STUArray s Int Int)
  }

-- | Lex a source. The result is the tag bytes for flatparse and the token
-- table. The last token is always 'TagEOF'.
lexSource :: Text -> Either Text (ByteString, TokTable)
lexSource src = runST $ do
  ref <- newBufs (BS.length bytes `div` 4 + 16) >>= newSTRef
  result <- FB.runParserST (tokens ref len 0 0) bytes
  case result of
    FB.OK count _ -> do
      Bufs tags starts ends lineStarts <- readSTRef ref
      tagBytes <- copyTags tags count
      starts' <- unsafeFreeze starts
      ends' <- unsafeFreeze ends
      lineStarts' <- unsafeFreeze lineStarts
      pure $
        Right
          ( tagBytes,
            TokTable
              { tokTableCount = count,
                tokTableSource = src,
                tokTableSourceBytes = bytes,
                tokTableStarts = starts',
                tokTableEnds = ends',
                tokTableLineStarts = lineStarts'
              }
          )
    FB.Err (off, msg) -> pure (Left (formatLexError off msg))
    FB.Fail -> pure (Left "lexer failed")
  where
    bytes = TE.encodeUtf8 src
    len = BS.length bytes
    formatLexError off msg =
      let (line, col) = offsetLineCol bytes off
       in T.concat [T.pack (show line), ":", T.pack (show col), ": ", msg]

newBufs :: Int -> ST s (Bufs s)
newBufs n =
  Bufs
    <$> newArray_ (0, n - 1)
    <*> newArray_ (0, n - 1)
    <*> newArray_ (0, n - 1)
    <*> newArray_ (0, n - 1)

-- | Store token @i@. Double the arrays when they are full.
push :: STRef s (Bufs s) -> Int -> Tag -> Int -> Int -> Int -> ST s ()
push ref i tag start end lineStart = do
  b0 <- readSTRef ref
  (_, hi) <- getBounds (bufTags b0)
  b <-
    if i <= hi
      then pure b0
      else do
        b1 <- newBufs (2 * (hi + 1))
        let copy from to = forM_ [0 .. hi] (\k -> unsafeRead from k >>= unsafeWrite to k)
        copy (bufTags b0) (bufTags b1)
        copy (bufStarts b0) (bufStarts b1)
        copy (bufEnds b0) (bufEnds b1)
        copy (bufLineStarts b0) (bufLineStarts b1)
        writeSTRef ref b1
        pure b1
  unsafeWrite (bufTags b) i (fromIntegral (fromEnum tag))
  unsafeWrite (bufStarts b) i start
  unsafeWrite (bufEnds b) i end
  unsafeWrite (bufLineStarts b) i lineStart

copyTags :: STUArray s Int Word8 -> Int -> ST s ByteString
copyTags tags count = do
  frozen <- freezeWord8 tags
  pure $ BSI.unsafeCreate count $ \p ->
    forM_ [0 .. count - 1] (\k -> pokeByteOff p k (unsafeAt frozen k))

freezeWord8 :: STUArray s Int Word8 -> ST s (UArray Int Word8)
freezeWord8 = unsafeFreeze

-------------------------------------------------------------------------------
-- The lexer

-- | The byte offset of the parser.
offset :: Int -> L s Int
offset len = do
  FB.Pos p <- FB.getPos
  pure (len - p)

-- | Lex all tokens. Return the number of tokens.
tokens :: STRef s (Bufs s) -> Int -> Int -> Int -> L s Int
tokens ref len = go
  where
    go !i !lineStart0 = do
      lineStart <- trivia len lineStart0
      start <- offset len
      FB.branch
        FB.eof
        ( do
            FB.liftST (push ref i TagEOF len len lineStart)
            pure (i + 1)
        )
        ( do
            tag <- token start
            end <- offset len
            FB.liftST (push ref i tag start end lineStart)
            go (i + 1) lineStart
        )

-- | Skip spaces and comments. Return the offset of the start of the current
-- line.
trivia :: Int -> Int -> L s Int
trivia len = go
  where
    go !lineStart =
      (FB.skipSatisfyAscii (== '\n') >> offset len >>= go)
        FB.<|> (FB.skipSatisfyAscii isSpaceNoNewline >> go lineStart)
        FB.<|> (lineComment >> go lineStart)
        FB.<|> (blockComment len lineStart >>= go)
        FB.<|> pure lineStart

isSpaceNoNewline :: Char -> Bool
isSpaceNoNewline c = c == ' ' || c == '\t' || c == '\r' || c == '\f' || c == '\v'

-- | Two or more dashes and then no other symbol character.
lineComment :: L s ()
lineComment = do
  FB.byteString "--"
  FB.skipMany (FB.skipSatisfyAscii (== '-'))
  FB.fails (FB.skipSatisfyAscii isSymbolChar)
  FB.skipMany (FB.skipSatisfy (/= '\n'))

-- | A nested block comment. Return the offset of the start of the current
-- line after the comment.
blockComment :: Int -> Int -> L s Int
blockComment len lineStart0 = do
  open <- offset len
  FB.byteString "{-"
  go open (1 :: Int) lineStart0
  where
    go open !depth !lineStart =
      (FB.byteString "-}" >> if depth == 1 then pure lineStart else go open (depth - 1) lineStart)
        FB.<|> (FB.byteString "{-" >> go open (depth + 1) lineStart)
        FB.<|> (FB.skipSatisfyAscii (== '\n') >> offset len >>= go open depth)
        FB.<|> (FB.skipAnyChar >> go open depth lineStart)
        FB.<|> FB.err (open, "unterminated block comment")

isSymbolChar :: Char -> Bool
isSymbolChar c = c `elem` ("!#$%&*+./<=>?@\\^|-~:" :: String)

isIdentChar :: Char -> Bool
isIdentChar c = FB.isLatinLetter c || FB.isDigit c || c == '_' || c == '\''

-- | One token at offset @start@. The input is not at the end and not at
-- trivia.
token :: Int -> L s Tag
token start = do
  c <- FB.lookahead FB.anyChar
  case c of
    '(' -> special TagLParen
    ')' -> special TagRParen
    '[' -> special TagLBracket
    ']' -> special TagRBracket
    ',' -> special TagComma
    ';' -> special TagSemicolon
    '{' -> special TagLBrace
    '}' -> special TagRBrace
    '`' -> special TagBacktick
    '"' -> stringLit start
    '\'' -> charLit FB.<|> unsupported
    _
      | c == '_' || isAsciiLower c -> varIdOrKeyword
      | isAsciiUpper c -> conIdOrQualified
      | FB.isDigit c -> number
      | isSymbolChar c -> symbol
      | otherwise -> unsupported
  where
    special tag = tag <$ FB.skipAnyAsciiChar
    unsupported = TagUnsupported <$ FB.skipAnyChar

varIdOrKeyword :: L s Tag
varIdOrKeyword = keyword <$> FB.byteStringOf (FB.skipSome (FB.skipSatisfyAscii isIdentChar))
  where
    keyword name =
      case name of
        "_" -> TagUnderscore
        "let" -> TagLet
        "in" -> TagIn
        "where" -> TagWhere
        "case" -> TagCase
        "of" -> TagOf
        "do" -> TagDo
        "if" -> TagIf
        "then" -> TagThen
        "else" -> TagElse
        "module" -> TagModule
        _
          | name `elem` reserved -> TagUnsupported
          | otherwise -> TagVarId
    reserved = ["class", "data", "default", "deriving", "foreign", "import", "infix", "infixl", "infixr", "instance", "newtype", "type"]

-- | A constructor, a module name, or a qualified name.
conIdOrQualified :: L s Tag
conIdOrQualified = do
  conId
  FB.withOption qualifier pure (pure TagConId)
  where
    conId = do
      FB.skipSatisfyAscii isAsciiUpper
      FB.skipMany (FB.skipSatisfyAscii isIdentChar)
    -- A dot and then the next part of the name, without spaces.
    qualifier = do
      FB.skipSatisfyAscii (== '.')
      c <- FB.lookahead FB.anyChar
      if
        | isAsciiUpper c -> conIdOrQualified
        | c == '_' || isAsciiLower c -> do
            FB.skipSome (FB.skipSatisfyAscii isIdentChar)
            pure TagVarId
        | isSymbolChar c -> do
            FB.skipSome (FB.skipSatisfyAscii isSymbolChar)
            pure (if c == ':' then TagConSym else TagVarSym)
        | otherwise -> FB.failed

symbol :: L s Tag
symbol = classify <$> FB.byteStringOf (FB.skipSome (FB.skipSatisfyAscii isSymbolChar))
  where
    classify name =
      case name of
        "=" -> TagEquals
        "|" -> TagPipe
        "<-" -> TagLeftArrow
        "->" -> TagRightArrow
        "\\" -> TagBackslash
        _
          | name `elem` ["::", "..", "=>", "@", "~"] -> TagUnsupported
          | BS.head name == 58 -> TagConSym
          | otherwise -> TagVarSym

-- | Decimal digits, an optional fraction, and an optional exponent.
number :: L s Tag
number = do
  digits
  FB.optional_ (FB.skipSatisfyAscii (== '.') >> digits)
  FB.optional_ $ do
    FB.skipSatisfyAscii (\c -> c == 'e' || c == 'E')
    FB.optional_ (FB.skipSatisfyAscii (\c -> c == '+' || c == '-'))
    digits
  pure TagLiteral
  where
    digits = FB.skipSome (FB.skipSatisfyAscii FB.isDigit)

charLit :: L s Tag
charLit = do
  FB.skipSatisfyAscii (== '\'')
  (FB.skipSatisfyAscii (== '\\') >> FB.skipAnyChar) FB.<|> FB.skipSatisfy (\c -> c /= '\'' && c /= '\n')
  FB.skipSatisfyAscii (== '\'')
  pure TagLiteral

stringLit :: Int -> L s Tag
stringLit start = do
  FB.skipSatisfyAscii (== '"')
  go
  where
    go =
      (FB.skipSatisfyAscii (== '"') >> pure TagLiteral)
        FB.<|> (FB.skipSatisfyAscii (== '\\') >> FB.skipAnyChar >> go)
        FB.<|> (FB.skipSatisfy (/= '\n') >> go)
        FB.<|> FB.err (start, "unterminated string literal")
