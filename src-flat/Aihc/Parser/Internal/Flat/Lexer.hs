{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# OPTIONS_GHC -fmax-worker-args=16 #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Lexer
-- Description : The lexer of the flatparse parser
--
-- This lexer gives the same tokens as the lexer of "Aihc.Parser" before
-- its layout algorithm, without the comments. It writes the tokens directly
-- into an array.
--
-- The lexer reads the UTF-8 bytes of the input 'Text'. The position, the
-- line, the column and the other lexer state are arguments of the main
-- loop. Thus the lexer makes no state record for each step.
--
-- The lexer reads the frequent forms itself: white space, comments,
-- identifiers, operators, special characters, decimal integers, and
-- character and string literals without escapes. For each other form, the
-- lexer gives one step to the old lexer ('scanOneToken'). The old lexer
-- then reads the trivia and the token at this position. Thus the two lexers
-- agree on the rare forms, such as pragmas, line directives, escapes,
-- floating point literals, Template Haskell quotes and quasi-quotes.
module Aihc.Parser.Internal.Flat.Lexer
  ( lexFlatTokens,
  )
where

import Aihc.Parser.Internal.Testing
  ( LexToken (..),
    LexTokenKind (..),
    LexerEnv (..),
    LexerState (..),
    TokenOrigin (..),
    arrowOpTokenKind,
    isConIdStart,
    isIdentStart,
    isIdentTail,
    isSymbolicOpChar,
    isVarIdentifierStartChar,
    keywordTokenKind,
    mkLexerEnv,
    prevTokenAllowsRecordDot,
    prevTokenAllowsTightPrefix,
    reservedOpTokenKind,
    scanOneToken,
    tokenEndsWithHash,
    unicodeOpTokenKind,
  )
import Aihc.Parser.Syntax
  ( Extension (..),
    NumericType (TInteger),
    memberExtension,
    sourceSpanEndCol,
    sourceSpanEndLine,
    sourceSpanEndOffset,
    sourceSpanSourceName,
    sourceSpanStartCol,
    sourceSpanStartLine,
    sourceSpanStartOffset,
    pattern SourceSpan,
  )
import Control.Monad.ST (ST, runST)
import Data.Char (chr, isDigit, isSpace)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..))
import Data.Text.Unsafe (Iter (..), iterArray)
import Data.Word (Word8)
import GHC.Arr
  ( Array,
    STArray (..),
    newSTArray,
    numElementsSTArray,
    unsafeFreezeSTArray,
    unsafeReadSTArray,
    unsafeWriteSTArray,
  )

-- | The tokens of the input, without comments. The last token is 'TkEOF'.
-- The source name goes into the spans of the tokens.
lexFlatTokens :: FilePath -> [Extension] -> Text -> Array Int LexToken
lexFlatTokens sourceName exts (Text arr off0 len0) = runST $ do
  buf0 <- newBuf (len0 `quot` 3 + 16)
  Buf marr count <- go buf0 off0 1 1 True noPrevious True False (T.pack sourceName)
  case marr of
    STArray _ _ _ m -> unsafeFreezeSTArray (STArray 0 (count - 1) count m)
  where
    end = off0 + len0
    lenv = mkLexerEnv exts
    extSet = lexerExtensions lenv
    has ext = memberExtension ext extSet
    hasMagicHash = has MagicHash
    hasArrows = has Arrows
    hasUnicode = has UnicodeSyntax
    hasRecordDot = has OverloadedRecordDot
    hasUnboxed = has UnboxedTuples || has UnboxedSums
    hasThQuotes = has TemplateHaskellQuotes || has TemplateHaskell
    hasImplicitParams = has ImplicitParams
    hasMultilineStrings = has MultilineStrings
    minusNeedsOldLexer = has NegativeLiterals || has LexicalNegation || hasMagicHash

    -- The byte at an index, or 0 after the end of the input.
    byteAt :: Int -> Word8
    byteAt i
      | i < end = A.unsafeIndex arr i
      | otherwise = 0
    {-# INLINE byteAt #-}

    -- The character at an index, or NUL after the end of the input.
    charAt :: Int -> Char
    charAt i
      | i >= end = '\0'
      | otherwise =
          let b = A.unsafeIndex arr i
           in if b < 0x80
                then chr (fromIntegral b)
                else case iterArray arr i of Iter c _ -> c
    {-# INLINE charAt #-}

    slice :: Int -> Int -> Text
    slice s e = Text arr s (e - s)
    {-# INLINE slice #-}

    isSymbolicAt :: Int -> Bool
    isSymbolicAt i = isSymbolicOpChar (charAt i)
    {-# INLINE isSymbolicAt #-}

    -- The main loop. The arguments are the token buffer, the byte index,
    -- the line, the column, whether only white space comes before the
    -- index on its line, the kind of the previous token ('noPrevious'
    -- before the first token), whether trivia
    -- comes directly before the index, whether the lexer is inside a pragma
    -- that 'TkPragmaOpen' opened, and the source name.
    --
    -- The loop and the helpers that it calls have no local definitions
    -- that use the loop arguments. Thus a step allocates no closures.
    go ::
      Buf s ->
      Int ->
      Int ->
      Int ->
      Bool ->
      LexTokenKind ->
      Bool ->
      Bool ->
      Text ->
      ST s (Buf s)
    go !buf !p !line !col !atLS prev !hadTriv !inPrag !src
      | p >= end =
          push
            buf
            LexToken
              { lexTokenKind = TkEOF,
                lexTokenText = "",
                lexTokenSpan = mkSpan src line col line col p p,
                lexTokenOrigin = FromSource,
                lexTokenAtLineStart = atLS
              }
      | otherwise =
          case stepAt p prev hadTriv of
            Step e kind txt ->
              case advance arr p e line col atLS of
                (# line', col', atLS' #) -> do
                  buf' <-
                    push
                      buf
                      LexToken
                        { lexTokenKind = kind,
                          lexTokenText = txt,
                          lexTokenSpan = mkSpan src line col line' col' p e,
                          lexTokenOrigin = FromSource,
                          lexTokenAtLineStart = atLS
                        }
                  go buf' e line' col' atLS' kind False inPrag src
            Trivia e ->
              case advance arr p e line col atLS of
                (# line', col', atLS' #)
                  -- A block comment without a line break keeps the line
                  -- start flag.
                  | A.unsafeIndex arr p == 123 && line' == line ->
                      go buf e line' col' atLS prev True inPrag src
                  | otherwise -> go buf e line' col' atLS' prev True inPrag src
            NeedOldLexer -> do
              result <- oldLexerStep buf p line col atLS prev hadTriv inPrag src
              case result of
                OldLexerDone buf' -> pure buf'
                OldLexerNext buf' st' ->
                  go
                    buf'
                    (end - textByteLength (lexerInput st'))
                    (lexerLine st')
                    (lexerCol st')
                    (lexerAtLineStart st')
                    (fromMaybe noPrevious (lexerPrevTokenKind st'))
                    (lexerHadTrivia st')
                    (lexerInPragma st')
                    (lexerLogicalSourceName st')

    -- Give one step to the old lexer. The result is the buffer and the
    -- state of the old lexer after the step. This function does not call
    -- the main loop, thus the main loop is a simple loop.
    oldLexerStep ::
      Buf s ->
      Int ->
      Int ->
      Int ->
      Bool ->
      LexTokenKind ->
      Bool ->
      Bool ->
      Text ->
      ST s (OldLexerResult s)
    oldLexerStep buf p line col atLS prev hadTriv inPrag src =
      case scanOneToken lenv st of
        Nothing -> pure (OldLexerDone buf)
        Just (tok, st') ->
          case lexTokenKind tok of
            TkLineComment -> pure (OldLexerNext buf st')
            TkBlockComment -> pure (OldLexerNext buf st')
            TkEOF -> OldLexerDone <$> push buf tok
            _ -> (`OldLexerNext` st') <$> push buf tok
      where
        st =
          LexerState
            { lexerInput = slice p end,
              lexerLogicalSourceName = src,
              lexerLine = line,
              lexerCol = col,
              lexerByteOffset = p - off0,
              lexerAtLineStart = atLS,
              lexerPrevTokenKind = if isNoPrevious prev then Nothing else Just prev,
              lexerHadTrivia = hadTriv,
              lexerInPragma = inPrag
            }

    -- The trivia or the token at index @p@. White space, line comments
    -- and block comments are trivia. Pragmas, line directives and
    -- unterminated comments go to the old lexer.
    stepAt :: Int -> LexTokenKind -> Bool -> Step
    stepAt p prev hadTriv =
      case A.unsafeIndex arr p of
        b
          | b >= 0x80 ->
              case iterArray arr p of
                Iter c _
                  | isSpace c -> Trivia (spaceEnd p)
                  | otherwise -> scanToken p prev hadTriv
          | isAsciiSpace b || b == 10 || b == 9 -> Trivia (spaceEnd p)
        45
          | byteAt (p + 1) == 45 && isLineCommentAt (p + 2) -> Trivia (findNewline (p + 2))
        123
          | byteAt (p + 1) == 45 ->
              if byteAt (p + 2) == 35
                then NeedOldLexer
                else case blockCommentEnd (p + 2) 1 of
                  -1 -> NeedOldLexer
                  e -> Trivia e
        35 -> NeedOldLexer
        _ -> scanToken p prev hadTriv

    -- The token at index @p@. The arguments are the index, the kind of the
    -- previous token, and whether trivia comes directly before the index.
    scanToken :: Int -> LexTokenKind -> Bool -> Step
    scanToken p prev hadTriv =
      case A.unsafeIndex arr p of
        b
          | b >= 0x80 ->
              case iterArray arr p of
                Iter c w
                  | isIdentStart c -> identifierAt p c w
                  | isSymbolicOpChar c -> operatorAt p c prev hadTriv
                  | otherwise -> NeedOldLexer
          | isAsciiIdentStart b -> identifierAt p (chr (fromIntegral b)) 1
          | isAsciiDigit b -> numberAt p
        45
          | minusNeedsOldLexer -> NeedOldLexer
          | otherwise -> operatorAt p '-' prev hadTriv
        123 -> simple p 1 TkSpecialLBrace
        40
          | hasUnboxed && byteAt (p + 1) == 35 -> simple p 2 TkSpecialUnboxedLParen
          | hasArrows && byteAt (p + 1) == 124 && not (isSymbolicAt (p + 2)) ->
              simple p 2 TkBananaOpen
          | otherwise -> simple p 1 TkSpecialLParen
        41 -> simple p 1 TkSpecialRParen
        93 -> simple p 1 TkSpecialRBracket
        125 -> simple p 1 TkSpecialRBrace
        44 -> simple p 1 TkSpecialComma
        59 -> simple p 1 TkSpecialSemicolon
        96 -> simple p 1 TkSpecialBacktick
        91 -> leftBracketAt p
        34 -> stringLiteralAt p
        39 -> charLiteralAt p
        33 -> prefixSensitiveAt p '!' TkPrefixBang prev hadTriv
        126 -> prefixSensitiveAt p '~' TkPrefixTilde prev hadTriv
        37 -> prefixSensitiveAt p '%' TkPrefixPercent prev hadTriv
        64 -> atSignAt p prev hadTriv
        36 -> dollarAt p prev hadTriv
        63
          | hasImplicitParams && isVarIdentifierStartChar (charAt (p + 1)) -> NeedOldLexer
          | otherwise -> operatorAt p '?' prev hadTriv
        124
          | hasThQuotes && byteAt (p + 1) == 124 && byteAt (p + 2) == 93 ->
              simple p 3 TkTHTypedQuoteClose
          | hasThQuotes && byteAt (p + 1) == 93 -> simple p 2 TkTHExpQuoteClose
          | otherwise -> operatorAt p '|' prev hadTriv
        b
          | isAsciiSymbolic b -> operatorAt p (chr (fromIntegral b)) prev hadTriv
          | otherwise -> NeedOldLexer

    simple :: Int -> Int -> LexTokenKind -> Step
    simple p n kind = Step (p + n) kind (slice p (p + n))
    {-# INLINE simple #-}

    identifierAt :: Int -> Char -> Int -> Step
    identifierAt p c w = gatherName p (identTailEnd (p + w)) False (isConIdStart c) p

    -- Read the segments of a qualified name. The arguments are the start
    -- of the name, the end of the name so far, whether the name has a
    -- qualifier, whether the last segment is a conid, and the start of the
    -- last segment.
    gatherName :: Int -> Int -> Bool -> Bool -> Int -> Step
    gatherName p !q qualified lastCon segStart
      | lastCon,
        byteAt q == 46,
        byteAt (q - 1) /= 35,
        c' <- charAt (q + 1),
        isIdentStart c' =
          gatherName p (identTailEnd (q + 1 + charWidth (byteAt (q + 1)))) True (isConIdStart c') (q + 1)
      | lastCon,
        byteAt q == 46,
        isSymbolicAt (q + 1) =
          let opEnd = symbolEnd (q + 1)
              modName = slice p q
              opChars = slice (q + 1) opEnd
              kind
                | byteAt (q + 1) == 58 = TkQConSym modName opChars
                | otherwise = TkQVarSym modName opChars
           in Step opEnd kind (slice p opEnd)
      | qualified =
          let modName = slice p (segStart - 1)
              name = slice segStart q
              kind
                | isConIdStart (charAt segStart) = TkQConId modName name
                | name == "do" && has QualifiedDo = TkQualifiedDo modName
                | name == "mdo" && has QualifiedDo && has RecursiveDo = TkQualifiedMdo modName
                | otherwise = TkQVarId modName name
           in Step q kind (slice p q)
      | otherwise =
          let txt = slice p q
              kind =
                case keywordTokenKind extSet txt of
                  Just kw -> kw
                  Nothing
                    | lastCon -> TkConId txt
                    | otherwise -> TkVarId txt
           in Step q kind txt

    operatorAt :: Int -> Char -> LexTokenKind -> Bool -> Step
    operatorAt p c prev hadTriv
      | hasArrows && opLen == 1 && c == '|' && byteAt e == 41 = simple p 2 TkBananaClose
      | opLen == 1,
        c == '.',
        not hadTriv,
        not (isNoPrevious prev),
        isVarIdentifierStartChar (charAt e) =
          if
            | tokenEndsWithHash prev ->
                Step e (TkError "unexpected record-dot access after hash-ending token") (slice p e)
            | hasRecordDot && prevTokenAllowsRecordDot prev -> Step e TkRecordDot (slice p e)
            | otherwise -> plainOperator p e c
      | otherwise = plainOperator p e c
      where
        e = symbolEnd p
        opLen = e - p

    plainOperator :: Int -> Int -> Char -> Step
    plainOperator p e c =
      let txt = slice p e
          kind =
            case reservedOpTokenKind txt of
              Just reserved -> reserved
              Nothing
                | hasArrows, Just arrowKind <- arrowOpTokenKind txt -> arrowKind
                | hasUnicode -> unicodeOpTokenKind hasArrows txt c
                | c == ':' -> TkConSym txt
                | otherwise -> TkVarSym txt
       in Step e kind txt

    -- @!@, @~@ and @%@ are prefix operators before an atom when they are
    -- in a prefix position.
    prefixSensitiveAt :: Int -> Char -> LexTokenKind -> LexTokenKind -> Bool -> Step
    prefixSensitiveAt p c kind prev hadTriv
      | isSymbolicOpChar next = operatorAt p c prev hadTriv
      | isPrefixPosition prev hadTriv && canStartPrefixPatternAtom next = simple p 1 kind
      | otherwise = operatorAt p c prev hadTriv
      where
        next = charAt (p + 1)

    atSignAt :: Int -> LexTokenKind -> Bool -> Step
    atSignAt p prev hadTriv
      | startsWithSplice (p + 1) = simple p 1 TkTypeApp
      | isSymbolicOpChar next = operatorAt p '@' prev hadTriv
      | not hadTriv = simple p 1 TkReservedAt
      | canStartTypeAtom next = simple p 1 TkTypeApp
      | otherwise = Step (p + 1) (TkVarSym "@") (slice p (p + 1))
      where
        next = charAt (p + 1)

    dollarAt :: Int -> LexTokenKind -> Bool -> Step
    dollarAt p prev hadTriv
      | hasThQuotes && byteAt (p + 1) == 36 && spliceStart (p + 2) = simple p 2 TkTHTypedSplice
      | hasThQuotes && spliceStart (p + 1) = simple p 1 TkTHSplice
      | otherwise = operatorAt p '$' prev hadTriv
      where
        spliceStart q =
          let next = charAt q
           in not (isSymbolicOpChar next) && isPrefixPosition prev hadTriv && canStartSpliceAtom next

    leftBracketAt :: Int -> Step
    leftBracketAt p
      | hasThQuotes =
          case (byteAt (p + 1), byteAt (p + 2), byteAt (p + 3)) of
            (101, 124, 124) -> simple p 4 TkTHTypedQuoteOpen -- [e||
            (124, 124, _) -> simple p 3 TkTHTypedQuoteOpen -- [||
            (101, 124, _) -> simple p 3 TkTHExpQuoteOpen -- [e|
            (124, _, _) -> simple p 2 TkTHExpQuoteOpen -- [|
            (100, 124, _) -> simple p 3 TkTHDeclQuoteOpen -- [d|
            (116, 124, _) -> simple p 3 TkTHTypeQuoteOpen -- [t|
            (112, 124, _) -> simple p 3 TkTHPatQuoteOpen -- [p|
            _ -> plainLeftBracket p
      | otherwise = plainLeftBracket p

    -- A quasi-quoter and a @|@ go to the old lexer. It then looks for the
    -- @|]@ that closes the quote.
    plainLeftBracket :: Int -> Step
    plainLeftBracket p
      | isIdentStart (charAt (p + 1)) && byteAt (quoterEnd (p + 1)) == 124 = NeedOldLexer
      | otherwise = simple p 1 TkSpecialLBracket

    numberAt :: Int -> Step
    numberAt p
      | A.unsafeIndex arr p == 48 && isBaseMarker (byteAt (p + 1)) = NeedOldLexer
      | b1 == 46 && isAsciiDigit (byteAt (e + 1)) = NeedOldLexer
      | b1 == 101 || b1 == 69 || b1 == 95 = NeedOldLexer
      | b1 == 35 && hasMagicHash = NeedOldLexer
      | e - p > 18 = NeedOldLexer
      | otherwise = Step e (TkInteger (toInteger (digitsValue p e 0)) TInteger) (slice p e)
      where
        e = digitsEnd p
        b1 = byteAt e

    -- A character literal, a Template Haskell name quote or a promotion
    -- tick. The forms that this function does not know go to the old
    -- lexer.
    charLiteralAt :: Int -> Step
    charLiteralAt p
      | p + 1 >= end = NeedOldLexer
      | b1 == 92 =
          -- An escape. A valid character literal has one escape and then
          -- the closing quote.
          case escapeAt (p + 2) of
            (# q, code #)
              | code >= 0,
                byteAt q == 39 ->
                  charToken (q + 1) (chr code)
              | otherwise -> NeedOldLexer
      | b1 == 39 =
          -- @''@: a type name quote, or a form for the old lexer.
          if hasThQuotes && (isIdentStart c2 || c2 == '(' || c2 == '[')
            then simple p 2 TkTHTypeQuoteTick
            else NeedOldLexer
      | c1 < ' ' || c1 == '\DEL' = NeedOldLexer
      | byteAt (p + 1 + w1) == 39 = charToken (p + 2 + w1) c1
      -- Not a valid character literal: the body has more than one
      -- character.
      | hasThQuotes = simple p 1 TkTHQuoteTick
      | isPromotionStart (charAt (horizontalSpaceEnd (p + 1))) =
          Step (p + 1) (TkVarSym "'") (slice p (p + 1))
      | otherwise = NeedOldLexer
      where
        b1 = A.unsafeIndex arr (p + 1)
        c1 = charAt (p + 1)
        w1 = charWidth b1
        c2 = charAt (p + 2)
        charToken e c
          | hasMagicHash && byteAt e == 35 = NeedOldLexer
          | otherwise = Step e (TkChar c) (slice p e)

    horizontalSpaceEnd !i
      | byteAt i == 32 || byteAt i == 9 = horizontalSpaceEnd (i + 1)
      | otherwise = i

    stringLiteralAt :: Int -> Step
    stringLiteralAt p
      | hasMultilineStrings && byteAt (p + 1) == 34 && byteAt (p + 2) == 34 = NeedOldLexer
      | otherwise = stringBody p (p + 1) (p + 1) []

    -- Read the body of a string literal. The arguments are the start of
    -- the literal, the index, the start of the current plain segment, and
    -- the decoded pieces before the segment in reverse order.
    stringBody :: Int -> Int -> Int -> [Text] -> Step
    stringBody p !i !segStart pieces
      | i >= end = NeedOldLexer
      | otherwise =
          case A.unsafeIndex arr i of
            34
              | hasMagicHash && byteAt (i + 1) == 35 -> NeedOldLexer
              | otherwise ->
                  let body =
                        case pieces of
                          [] -> slice (p + 1) i
                          _ -> T.concat (reverse (slice segStart i : pieces))
                   in Step (i + 1) (TkString body) (slice p (i + 1))
            92 ->
              case escapeAt (i + 1) of
                (# q, code #)
                  | code >= 0 -> stringBody p q q (T.singleton (chr code) : slice segStart i : pieces)
                  | code == escapeEmpty -> stringBody p q q (slice segStart i : pieces)
                  | otherwise -> NeedOldLexer
            _ -> stringBody p (i + 1) segStart pieces

    -- The escape after a backslash at index @i@: the index after the
    -- escape and the code of the character. The code is 'escapeEmpty' for
    -- @\\&@ and for a gap, and 'escapeInvalid' for an invalid escape. The
    -- rules are the rules of 'parseEscapeWithLength' of the old lexer.
    escapeAt :: Int -> (# Int, Int #)
    escapeAt i
      | i >= end = (# i, escapeInvalid #)
      | otherwise =
          case A.unsafeIndex arr i of
            97 -> (# i + 1, 7 #) -- a
            98 -> (# i + 1, 8 #) -- b
            102 -> (# i + 1, 12 #) -- f
            110 -> (# i + 1, 10 #) -- n
            114 -> (# i + 1, 13 #) -- r
            116 -> (# i + 1, 9 #) -- t
            118 -> (# i + 1, 11 #) -- v
            92 -> (# i + 1, 92 #)
            34 -> (# i + 1, 34 #)
            39 -> (# i + 1, 39 #)
            38 -> (# i + 1, escapeEmpty #) -- &
            94
              | b <- byteAt (i + 1), b >= 64, b <= 95 -> (# i + 2, fromIntegral b - 64 #)
              | otherwise -> (# i, escapeInvalid #)
            120 -> numericEscape 16 (i + 1) (i + 1) 0 -- x
            111 -> numericEscape 8 (i + 1) (i + 1) 0 -- o
            b
              | isAsciiDigit b -> numericEscape 10 i i 0
              | isSpace (charAt i) ->
                  let j = gapSpaceEnd i
                   in if byteAt j == 92 then (# j + 1, escapeEmpty #) else (# i, escapeInvalid #)
              | otherwise -> namedEscape i namedEscapes

    numericEscape :: Int -> Int -> Int -> Int -> (# Int, Int #)
    numericEscape !base !start !i !acc
      | Just d <- digitValue base (byteAt i) =
          -- Stop the value above the limit, so that it cannot overflow.
          numericEscape base start (i + 1) (min 0x110000 (acc * base + d))
      | i == start || acc > 0x10FFFF = (# i, escapeInvalid #)
      | otherwise = (# i, acc #)

    gapSpaceEnd !i
      | i < end, isSpace (charAt i) = gapSpaceEnd (i + charWidth (A.unsafeIndex arr i))
      | otherwise = i

    namedEscape :: Int -> [(Text, Char)] -> (# Int, Int #)
    namedEscape i table =
      case table of
        [] -> (# i, escapeInvalid #)
        (name, c) : rest
          | name `T.isPrefixOf` slice i (min end (i + 3)) -> (# i + T.length name, fromEnum c #)
          | otherwise -> namedEscape i rest

    -- Helpers that do not use the lexer state.

    -- The end of a run of white space.
    spaceEnd !i
      | i >= end = i
      | otherwise =
          let b = A.unsafeIndex arr i
           in if b < 0x80
                then if isAsciiSpace b || b == 10 || b == 9 then spaceEnd (i + 1) else i
                else case iterArray arr i of
                  Iter c w
                    | isSpace c -> spaceEnd (i + w)
                    | otherwise -> i

    isLineCommentAt i =
      let j = skipDashes i
       in j >= end || not (isSymbolicAt j)
    skipDashes i
      | byteAt i == 45 = skipDashes (i + 1)
      | otherwise = i

    findNewline i
      | i >= end = end
      | A.unsafeIndex arr i == 10 = i
      | otherwise = findNewline (i + 1)

    -- The index after the @-}@ that closes a block comment, or -1.
    blockCommentEnd :: Int -> Int -> Int
    blockCommentEnd !i !depth
      | i >= end = -1
      | otherwise =
          case A.unsafeIndex arr i of
            123
              | i + 1 < end && A.unsafeIndex arr (i + 1) == 45 -> blockCommentEnd (i + 2) (depth + 1)
            45
              | i + 1 < end && A.unsafeIndex arr (i + 1) == 125 ->
                  if depth == 1 then i + 2 else blockCommentEnd (i + 2) (depth - 1)
            _ -> blockCommentEnd (i + 1) depth

    -- The end of an identifier tail, with the @#@ marks of MagicHash.
    identTailEnd i =
      let j = identCharsEnd i
       in if hasMagicHash then hashesEnd j else j
    identCharsEnd !i
      | i >= end = i
      | otherwise =
          let b = A.unsafeIndex arr i
           in if b < 0x80
                then if isAsciiIdentTail b then identCharsEnd (i + 1) else i
                else case iterArray arr i of
                  Iter c w
                    | isIdentTail c -> identCharsEnd (i + w)
                    | otherwise -> i
    hashesEnd !i
      | byteAt i == 35 = hashesEnd (i + 1)
      | otherwise = i

    -- The end of a quasi-quoter: segments without MagicHash, with dots.
    quoterEnd i =
      let j = identCharsEnd (i + charWidth (byteAt i))
       in if byteAt j == 46 && isIdentStart (charAt (j + 1))
            then quoterEnd (j + 1)
            else j

    symbolEnd !i
      | i >= end = i
      | otherwise =
          let b = A.unsafeIndex arr i
           in if b < 0x80
                then if isAsciiSymbolic b then symbolEnd (i + 1) else i
                else case iterArray arr i of
                  Iter c w
                    | isSymbolicOpChar c -> symbolEnd (i + w)
                    | otherwise -> i

    digitsEnd !i
      | i < end && isAsciiDigit (A.unsafeIndex arr i) = digitsEnd (i + 1)
      | otherwise = i

    digitsValue :: Int -> Int -> Int -> Int
    digitsValue !i !e !acc
      | i >= e = acc
      | otherwise = digitsValue (i + 1) e (acc * 10 + fromIntegral (A.unsafeIndex arr i - 48))

    startsWithSplice i
      | byteAt i == 36 =
          if byteAt (i + 1) == 36
            then canStartSpliceAtom (charAt (i + 2))
            else canStartSpliceAtom (charAt (i + 1))
      | otherwise = False

    textByteLength (Text _ _ n) = n

    mkSpan src line col line' col' s e =
      SourceSpan
        { sourceSpanSourceName = src,
          sourceSpanStartLine = line,
          sourceSpanStartCol = col,
          sourceSpanEndLine = line',
          sourceSpanEndCol = col',
          sourceSpanStartOffset = s - off0,
          sourceSpanEndOffset = e - off0
        }

-- | The result of a step: a token with its end index, kind and text,
-- trivia with its end index, or a request to give the step to the old
-- lexer.
data Step
  = Step !Int !LexTokenKind !Text
  | Trivia !Int
  | NeedOldLexer

escapeEmpty :: Int
escapeEmpty = -1

escapeInvalid :: Int
escapeInvalid = -2

-- | The value of a digit in a base, for the bases 8, 10 and 16.
digitValue :: Int -> Word8 -> Maybe Int
digitValue base b
  | b >= 48 && b <= 57 && fromIntegral b - 48 < base = Just (fromIntegral b - 48)
  | base == 16 && b >= 97 && b <= 102 = Just (fromIntegral b - 87)
  | base == 16 && b >= 65 && b <= 70 = Just (fromIntegral b - 55)
  | otherwise = Nothing
{-# INLINE digitValue #-}

-- | The named escapes of the Haskell report, in the order of the old
-- lexer: @SOH@ comes before @SO@, thus the longer name wins.
namedEscapes :: [(Text, Char)]
namedEscapes =
  [ ("NUL", '\NUL'),
    ("SOH", '\SOH'),
    ("STX", '\STX'),
    ("ETX", '\ETX'),
    ("EOT", '\EOT'),
    ("ENQ", '\ENQ'),
    ("ACK", '\ACK'),
    ("BEL", '\BEL'),
    ("BS", '\BS'),
    ("HT", '\HT'),
    ("LF", '\LF'),
    ("VT", '\VT'),
    ("FF", '\FF'),
    ("CR", '\CR'),
    ("SO", '\SO'),
    ("SI", '\SI'),
    ("DLE", '\DLE'),
    ("DC1", '\DC1'),
    ("DC2", '\DC2'),
    ("DC3", '\DC3'),
    ("DC4", '\DC4'),
    ("NAK", '\NAK'),
    ("SYN", '\SYN'),
    ("ETB", '\ETB'),
    ("CAN", '\CAN'),
    ("EM", '\EM'),
    ("SUB", '\SUB'),
    ("ESC", '\ESC'),
    ("FS", '\FS'),
    ("GS", '\GS'),
    ("RS", '\RS'),
    ("US", '\US'),
    ("SP", '\SP'),
    ("DEL", '\DEL')
  ]

-- | The characters after a promotion tick, after horizontal white space.
isPromotionStart :: Char -> Bool
isPromotionStart c =
  c == '[' || c == '(' || c == ':' || isConIdStart c || isSymbolicOpChar c

isPrefixPosition :: LexTokenKind -> Bool -> Bool
isPrefixPosition prev hadTriv =
  isNoPrevious prev || hadTriv || prevTokenAllowsTightPrefix prev

-- | The kind of the previous token before the first token. 'TkEOF' cannot
-- be the previous token of a token, thus it marks the start of the input.
-- This saves a 'Just' for each token.
noPrevious :: LexTokenKind
noPrevious = TkEOF

isNoPrevious :: LexTokenKind -> Bool
isNoPrevious kind =
  case kind of
    TkEOF -> True
    _ -> False

-- | The line, the column and the line start flag after the bytes from
-- @i@ to @e@. This is the same computation as 'advanceChars' of the old
-- lexer.
advance :: A.Array -> Int -> Int -> Int -> Int -> Bool -> (# Int, Int, Bool #)
advance arr = loop
  where
    loop !i !e !line !col !atLS
      | i >= e = (# line, col, atLS #)
      | otherwise =
          let b = A.unsafeIndex arr i
           in if b < 0x80
                then case b of
                  10 -> loop (i + 1) e (line + 1) 1 True
                  9 -> loop (i + 1) e line (nextTabStop col) atLS
                  _
                    | b > 32 -> loop (i + 1) e line (col + 1) False
                    | isAsciiSpace b -> loop (i + 1) e line (col + 1) atLS
                    | otherwise -> loop (i + 1) e line (col + 1) False
                else case iterArray arr i of
                  Iter c w
                    | isSpace c -> loop (i + w) e line (col + 1) atLS
                    | otherwise -> loop (i + w) e line (col + 1) False

nextTabStop :: Int -> Int
nextTabStop col = col + 8 - ((col - 1) `mod` 8)
{-# INLINE nextTabStop #-}

-- | Space, form feed, vertical tab and carriage return. Line feed and tab
-- have their own rules.
isAsciiSpace :: Word8 -> Bool
isAsciiSpace b = b == 32 || b == 11 || b == 12 || b == 13
{-# INLINE isAsciiSpace #-}

isAsciiDigit :: Word8 -> Bool
isAsciiDigit b = b >= 48 && b <= 57
{-# INLINE isAsciiDigit #-}

isAsciiIdentStart :: Word8 -> Bool
isAsciiIdentStart b = (b >= 97 && b <= 122) || (b >= 65 && b <= 90) || b == 95
{-# INLINE isAsciiIdentStart #-}

isAsciiIdentTail :: Word8 -> Bool
isAsciiIdentTail b = isAsciiIdentStart b || isAsciiDigit b || b == 39
{-# INLINE isAsciiIdentTail #-}

-- | The ASCII characters of 'isSymbolicOpChar'.
isAsciiSymbolic :: Word8 -> Bool
isAsciiSymbolic b =
  case b of
    58 -> True -- :
    33 -> True -- !
    35 -> True -- #
    36 -> True
    37 -> True -- %
    38 -> True -- &
    42 -> True
    43 -> True -- +
    46 -> True -- .
    47 -> True -- /
    60 -> True -- <
    61 -> True -- =
    62 -> True -- >
    63 -> True -- ?
    64 -> True -- @
    92 -> True -- \
    94 -> True
    124 -> True
    45 -> True -- -
    126 -> True -- ~
    _ -> False

-- | @x@, @o@ and @b@ in both cases.
isBaseMarker :: Word8 -> Bool
isBaseMarker b =
  b == 120 || b == 88 || b == 111 || b == 79 || b == 98 || b == 66

-- | The byte count of the UTF-8 character with this first byte.
charWidth :: Word8 -> Int
charWidth b
  | b < 0x80 = 1
  | b < 0xE0 = 2
  | b < 0xF0 = 3
  | otherwise = 4
{-# INLINE charWidth #-}

canStartPrefixPatternAtom :: Char -> Bool
canStartPrefixPatternAtom c =
  isIdentStart c
    || isDigitChar c
    || c == '\''
    || c == '"'
    || c == '('
    || c == '['
    || c == '_'
    || c == '!'
    || c == '~'
    || c == '$'

canStartTypeAtom :: Char -> Bool
canStartTypeAtom c =
  isIdentStart c
    || isDigitChar c
    || c == '('
    || c == '['
    || c == '_'
    || c == '\''
    || c == '"'

canStartSpliceAtom :: Char -> Bool
canStartSpliceAtom c = isIdentStart c || c == '('

isDigitChar :: Char -> Bool
isDigitChar = isDigit

-- | The result of a step of the old lexer: the end of the input, or the
-- state after the step.
data OldLexerResult s
  = OldLexerDone !(Buf s)
  | OldLexerNext !(Buf s) !LexerState

-- | A growable token buffer: the array and the count of tokens in it.
data Buf s = Buf !(STArray s Int LexToken) !Int

newBuf :: Int -> ST s (Buf s)
newBuf cap = do
  marr <- newSTArray (0, cap - 1) emptySlot
  pure (Buf marr 0)

emptySlot :: LexToken
emptySlot = error "Aihc.Parser.Internal.Flat.Lexer: empty slot"
{-# NOINLINE emptySlot #-}

push :: Buf s -> LexToken -> ST s (Buf s)
push (Buf marr n) !tok
  | n < cap = do
      unsafeWriteSTArray marr n tok
      pure (Buf marr (n + 1))
  | otherwise = do
      marr' <- newSTArray (0, 2 * cap - 1) emptySlot
      let copy i
            | i >= n = pure ()
            | otherwise = do
                x <- unsafeReadSTArray marr i
                unsafeWriteSTArray marr' i x
                copy (i + 1)
      copy 0
      unsafeWriteSTArray marr' n tok
      pure (Buf marr' (n + 1))
  where
    cap = numElementsSTArray marr
{-# INLINE push #-}
