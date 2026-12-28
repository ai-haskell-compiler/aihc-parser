{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE MagicHash #-}
{-# LANGUAGE MultiWayIf #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE UnboxedTuples #-}
{-# LANGUAGE ViewPatterns #-}
{-# OPTIONS_GHC -fmax-worker-args=32 #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Lexer
-- Description : The lexer of the flat parser
--
-- This lexer gives the same tokens as the lexer of "Aihc.Parser" before
-- its layout algorithm, without the comments. It writes the tokens directly
-- into the arrays of a 'Tokens' value (see
-- "Aihc.Parser.Internal.Flat.Tokens").
--
-- The lexer reads the UTF-8 bytes of the input 'Text'. The position, the
-- line, the column, the token arrays and the other lexer state are
-- arguments of the main loop. A step returns an unboxed tuple. Thus the
-- lexer makes no state record and no result record for each step. The
-- option @-fmax-worker-args@ lets GHC pass all the arguments of the main
-- loop unboxed.
--
-- The lexer reads the frequent forms itself: white space, comments,
-- identifiers, operators, special characters, decimal integers, and
-- character and string literals with escapes. For each other form, the
-- lexer gives one step to the old lexer ('scanOneToken'). The old lexer
-- then reads the trivia and the token at this position. Thus the two lexers
-- agree on the rare forms, such as pragmas, line directives, invalid
-- escapes, floating point literals and quasi-quotes.
module Aihc.Parser.Internal.Flat.Lexer
  ( lexFlatTokens,
    lexFlatImportTokens,
  )
where

import Aihc.Parser.Internal.Flat.Tokens (Tokens (..), bracketEnds, classCloser, flagsWord, layoutClassOf, wordsPerToken)
import Aihc.Parser.Internal.Testing
  ( LexToken (..),
    LexTokenKind (..),
    LexerEnv (..),
    LexerState (..),
    arrowOpTokenKind,
    commentPragmaType,
    isCommentPragma,
    isConIdStart,
    isIdentStart,
    isIdentTail,
    isSymbolicOpChar,
    isVarIdentifierStartChar,
    keywordTokenKind,
    mkLexerEnv,
    parsePragmaType,
    prevTokenAllowsRecordDot,
    prevTokenAllowsTightPrefix,
    reservedOpTokenKind,
    scanOneToken,
    tokenEndsWithHash,
    unicodeOpTokenKind,
  )
import Aihc.Parser.Internal.Types (SourceSpan (PackedSourceSpan))
import Aihc.Parser.Syntax
  ( Extension (..),
    FloatBase (FloatBase10),
    FloatType (TFractional),
    FloatValue (..),
    NumericType (TInteger),
    Pragma (..),
    memberExtension,
    sourceSpanEndOffset,
    sourceSpanStartOffset,
    pattern SourceSpan,
  )
import Control.Monad.ST (ST, runST)
import Data.Array.Base (STUArray, newArray, unsafeNewArray_, unsafeRead, unsafeWrite)
import Data.Array.Unsafe (unsafeFreeze)
import Data.Bits (unsafeShiftL, unsafeShiftR, (.&.), (.|.))
import Data.Char (chr, isDigit, isSpace)
import Data.List qualified as List
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Array qualified as A
import Data.Text.Internal (Text (..), safe)
import Data.Text.Internal.Encoding.Utf8 (utf8Length)
import Data.Text.Internal.Unsafe.Char qualified as C
import Data.Text.Unsafe (Iter (..), iterArray)
import Data.Word (Word8)
import GHC.Arr
  ( STArray (..),
    newSTArray,
    numElementsSTArray,
    unsafeFreezeSTArray,
    unsafeReadSTArray,
    unsafeWriteSTArray,
  )
import GHC.Exts (Int (I#), Int#, indexWord8ArrayAsWord64#)
import GHC.Word (Word64 (W64#))

-- | The tokens of the input, without comments. The last token is 'TkEOF'.
lexFlatTokens :: [Extension] -> Text -> Tokens
lexFlatTokens = lexFlatTokensWith False

-- | The tokens of the module header and the imports. The lexer stops at the
-- first item of the module body that is not an import, and writes
-- 'TkEOF' there (see 'nextStopState'). Thus it does not lex the
-- declarations.
lexFlatImportTokens :: [Extension] -> Text -> Tokens
lexFlatImportTokens = lexFlatTokensWith True

-- | The lexer. The first argument tells if the lexer uses the stop rule of
-- 'lexFlatImportTokens'. The state of the rule is in a mutable cell, not in
-- an argument of the main loop. Thus the stop rule does not make the main
-- loop of 'lexFlatTokens' slower.
lexFlatTokensWith :: Bool -> [Extension] -> Text -> Tokens
lexFlatTokensWith importsOnly exts input@(Text arr off0 len0) = runST $ do
  -- The import tokens are few, thus import mode starts with small arrays.
  let cap0 = if importsOnly then 256 else len0 `quot` 8 + 16
  kinds0 <- newSTArray (0, cap0 - 1) emptySlot
  ws0 <- unsafeNewArray_ (0, wordsPerToken * cap0 - 1)
  stopCell <- newArray (0, 0) stopStart
  Final kinds ws count <- go stopCell kinds0 ws0 0 off0 1 1 True noPrevious True False
  frozenKinds <- case kinds of
    STArray _ _ _ m -> unsafeFreezeSTArray (STArray 0 (count - 1) count m)
  frozenWords <- unsafeFreeze ws
  pure
    Tokens
      { tokensCount = count,
        tokensKinds = frozenKinds,
        tokensWords = frozenWords,
        tokensInput = input,
        tokensBracketEnds = bracketEnds count frozenKinds
      }
  where
    end = off0 + len0
    lenv = mkLexerEnv exts
    extSet = lexerExtensions lenv
    has ext = memberExtension ext extSet
    hasMagicHash = has MagicHash
    -- A @#@ after a number is a suffix with these extensions.
    hasNumberHash = hasMagicHash || has ExtendedLiterals
    hasBinaryLiterals = has BinaryLiterals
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

    -- The main loop. The arguments are the token arrays, the count of
    -- tokens, the byte index,
    -- the line, the column, whether only white space comes before the
    -- index on its line, the kind of the previous token ('noPrevious'
    -- before the first token), whether trivia
    -- comes directly before the index, whether the lexer is inside a pragma
    -- that 'TkPragmaOpen' opened.
    --
    -- Before a step, the loop makes sure that the arrays have space for
    -- one more token. A step adds at most one token.
    --
    -- The loop and the helpers that it calls have no local definitions
    -- that use the loop arguments. Thus a step allocates no closures.
    go ::
      STUArray s Int Int ->
      STArray s Int LexTokenKind ->
      STUArray s Int Word64 ->
      Int ->
      Int ->
      Int ->
      Int ->
      Bool ->
      LexTokenKind ->
      Bool ->
      Bool ->
      ST s (Final s)
    go stopCell !kinds !ws !n !p !line !col !atLS prev !hadTriv !inPrag
      | p < end && isAsciiSpaceOrBreak (A.unsafeIndex arr p) =
          case skipSpace arr end p line col atLS of
            (# p', line', col', atLS' #) -> goToken stopCell kinds ws n p' line' col' atLS' prev True inPrag
      | otherwise = goToken stopCell kinds ws n p line col atLS prev hadTriv inPrag

    -- The step of the main loop after the ASCII white space.
    goToken ::
      STUArray s Int Int ->
      STArray s Int LexTokenKind ->
      STUArray s Int Word64 ->
      Int ->
      Int ->
      Int ->
      Int ->
      Bool ->
      LexTokenKind ->
      Bool ->
      Bool ->
      ST s (Final s)
    goToken stopCell !kinds !ws !n !p !line !col !atLS prev !hadTriv !inPrag
      | n >= numElementsSTArray kinds = do
          Final kinds' ws' _ <- grow kinds ws n (nextCapacity n p)
          goToken stopCell kinds' ws' n p line col atLS prev hadTriv inPrag
      | p >= end = do
          writeToken kinds ws n TkEOF col (p - off0) (p - off0) atLS
          pure (Final kinds ws (n + 1))
      | otherwise =
          case stepAt p prev hadTriv of
            (# _, TkEOF #) -> do
              result <- oldLexerStep stopCell kinds ws n p line col atLS prev hadTriv inPrag
              case result of
                OldLexerDone n' -> pure (Final kinds ws n')
                OldLexerNext n' st' ->
                  go
                    stopCell
                    kinds
                    ws
                    n'
                    (end - textByteLength (lexerInput st'))
                    (lexerLine st')
                    (lexerCol st')
                    (lexerAtLineStart st')
                    (fromMaybe noPrevious (lexerPrevTokenKind st'))
                    (lexerHadTrivia st')
                    (lexerInPragma st')
            (# e#, TkBlockComment #)
              -- A line break comes after a line comment. It sets the
              -- column and the line start flag.
              | A.unsafeIndex arr p == 45 && I# e# < end ->
                  go stopCell kinds ws n (I# e#) line col atLS prev True inPrag
              | otherwise ->
                  let e = I# e#
                   in case advance arr p e line col atLS of
                        (# line', col', atLS' #)
                          -- A block comment without a line break keeps the line
                          -- start flag.
                          | A.unsafeIndex arr p == 123 && line' == line ->
                              go stopCell kinds ws n e line' col' atLS prev True inPrag
                          | otherwise -> go stopCell kinds ws n e line' col' atLS' prev True inPrag
            (# e#, kind #)
              | importsOnly ->
                  let e = I# e#
                   in case advance arr p e line col atLS of
                        (# line', col', atLS' #) ->
                          importToken stopCell kinds ws n p e col line' col' atLS atLS' kind inPrag
              -- Only a string gap and a pragma can have a tab or a line
              -- break.
              | isMultiline (A.unsafeIndex arr p) && I# e# > p + 1 ->
                  let e = I# e#
                   in case advance arr p e line col atLS of
                        (# line', col', atLS' #) -> do
                          writeToken kinds ws n kind col (p - off0) (e - off0) atLS
                          go stopCell kinds ws (n + 1) e line' col' atLS' kind False inPrag
              | otherwise -> do
                  let e = I# e#
                  writeToken kinds ws n kind col (p - off0) (e - off0) atLS
                  go stopCell kinds ws (n + 1) e line (col + tokenColumns arr end p e) False kind False inPrag

    -- The size of the new arrays when the arrays are full: @n@ tokens come
    -- before the byte index @p@. The lexer assumes that the remaining input
    -- has the same count of tokens for each byte, and adds one eighth. In
    -- import mode the lexer stops early, thus the size is only doubled.
    nextCapacity :: Int -> Int -> Int
    nextCapacity !n !p
      | importsOnly = 2 * n
      | otherwise =
          let total = n + (n * (end - p)) `quot` max 1 (p - off0)
           in total + total `quot` 8 + 16

    -- A token of 'lexFlatImportTokens': stop before the token, or write it
    -- and go on. This is not in the main loop, thus the main loop of
    -- 'lexFlatTokens' stays small.
    importToken ::
      STUArray s Int Int ->
      STArray s Int LexTokenKind ->
      STUArray s Int Word64 ->
      Int ->
      Int ->
      Int ->
      Int ->
      Int ->
      Int ->
      Bool ->
      Bool ->
      LexTokenKind ->
      Bool ->
      ST s (Final s)
    importToken !stopCell !kinds !ws !n !p !e !col !line' !col' !atLS !atLS' kind !inPrag = do
      stopHere <- stopBefore stopCell kind col atLS
      if stopHere
        then stopAt kinds ws n p col atLS
        else do
          writeToken kinds ws n kind col (p - off0) (e - off0) atLS
          go stopCell kinds ws (n + 1) e line' col' atLS' kind False inPrag
    {-# NOINLINE importToken #-}

    -- Write 'TkEOF' at the index instead of the next token, and stop.
    stopAt ::
      STArray s Int LexTokenKind ->
      STUArray s Int Word64 ->
      Int ->
      Int ->
      Int ->
      Bool ->
      ST s (Final s)
    stopAt !kinds !ws !n !p !col !atLS = do
      writeToken kinds ws n TkEOF col (p - off0) (p - off0) atLS
      pure (Final kinds ws (n + 1))
    {-# NOINLINE stopAt #-}

    -- Give one step to the old lexer. The result is the count of tokens,
    -- the state of the old lexer after the step, and the index of its
    -- source name. This function does not call the main loop, thus the
    -- main loop is a simple loop.
    oldLexerStep ::
      STUArray s Int Int ->
      STArray s Int LexTokenKind ->
      STUArray s Int Word64 ->
      Int ->
      Int ->
      Int ->
      Int ->
      Bool ->
      LexTokenKind ->
      Bool ->
      Bool ->
      ST s OldLexerResult
    oldLexerStep stopCell kinds ws n p line col atLS prev hadTriv inPrag =
      case scanToToken st of
        Nothing -> pure (OldLexerDone n)
        Just (tok, st') ->
          case lexTokenKind tok of
            kind -> do
              let sp = lexTokenSpan tok
              stopHere <-
                if importsOnly && kind /= TkEOF
                  then stopBefore stopCell kind (lexTokenStartCol tok) (lexTokenAtLineStart tok)
                  else pure False
              if stopHere
                then do
                  Final _ _ n' <- stopAt kinds ws n p col atLS
                  pure (OldLexerDone n')
                else do
                  writeToken
                    kinds
                    ws
                    n
                    kind
                    (lexTokenStartCol tok)
                    (sourceSpanStartOffset sp)
                    (sourceSpanEndOffset sp)
                    (lexTokenAtLineStart tok)
                  pure $ case kind of
                    TkEOF -> OldLexerDone (n + 1)
                    _ -> OldLexerNext (n + 1) st'
      where
        -- Go over the comments here. The main loop does not have the field
        -- 'lexerLayoutStart', thus the old lexer must also read the token
        -- after a @COLUMN@ pragma.
        scanToToken st0 =
          case scanOneToken lenv st0 of
            Just (tok, st')
              | isComment (lexTokenKind tok) -> scanToToken st'
            result -> result
        isComment kind =
          case kind of
            TkLineComment -> True
            TkBlockComment -> True
            _ -> False
        st =
          LexerState
            { lexerInput = slice p end,
              -- The tokens have no source name.
              lexerLogicalSourceName = T.empty,
              lexerLine = line,
              lexerCol = col,
              lexerByteOffset = p - off0,
              lexerAtLineStart = atLS,
              lexerPrevTokenKind = if isNoPrevious prev then Nothing else Just prev,
              lexerHadTrivia = hadTriv,
              lexerInPragma = inPrag,
              lexerLayoutStart = Nothing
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
                  | isSpace c -> trivia (spaceEnd p)
                  | otherwise -> scanToken p prev hadTriv
          | isAsciiSpace b || b == 10 || b == 9 -> trivia (spaceEnd p)
        45
          | byteAt (p + 1) == 45 && isLineCommentAt (p + 2) -> trivia (findNewline (p + 2))
        123
          | byteAt (p + 1) == 45 ->
              if byteAt (p + 2) == 35
                then pragmaAt p
                else case blockCommentEnd (p + 2) 1 of
                  -1 -> needOldLexer p
                  e -> trivia e
        35 -> needOldLexer p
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
                  | otherwise -> needOldLexer p
          | isAsciiIdentStart b, !c <- chr (fromIntegral b) -> identifierAt p c 1
          | isAsciiDigit b -> numberAt p
        45
          -- With these extensions, the old lexer can make a negative
          -- literal or a prefix minus from a @-@ that is not the start of
          -- a longer operator. A longer operator, such as @->@, is an
          -- ordinary operator.
          | minusNeedsOldLexer && not (isSymbolicAt (p + 1) && byteAt (p + 1) /= 45) -> needOldLexer p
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
          | hasImplicitParams && isVarIdentifierStartChar (charAt (p + 1)) -> needOldLexer p
          | otherwise -> operatorAt p '?' prev hadTriv
        124
          | hasThQuotes && byteAt (p + 1) == 124 && byteAt (p + 2) == 93 ->
              simple p 3 TkTHTypedQuoteClose
          | hasThQuotes && byteAt (p + 1) == 93 -> simple p 2 TkTHExpQuoteClose
          | otherwise -> operatorAt p '|' prev hadTriv
        b
          | isAsciiSymbolic b -> operatorAt p (chr (fromIntegral b)) prev hadTriv
          | otherwise -> needOldLexer p

    simple :: Int -> Int -> LexTokenKind -> Step
    simple p n = step (p + n)
    {-# INLINE simple #-}

    identifierAt :: Int -> Char -> Int -> Step
    identifierAt p c w = gatherName p (identTailEnd (p + w)) False (isConIdStart c) p

    -- Read the segments of a qualified name. The arguments are the start
    -- of the name, the end of the name so far, whether the name has a
    -- qualifier, whether the last segment is a conid, and the start of the
    -- last segment.
    gatherName :: Int -> Int -> Bool -> Bool -> Int -> Step
    gatherName !p !q !qualified !lastCon !segStart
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
           in step opEnd kind
      | qualified =
          let modName = slice p (segStart - 1)
              name = slice segStart q
              kind
                | isConIdStart (charAt segStart) = TkQConId modName name
                | name == "do" && has QualifiedDo = TkQualifiedDo modName
                | name == "mdo" && has QualifiedDo && has RecursiveDo = TkQualifiedMdo modName
                | otherwise = TkQVarId modName name
           in step q kind
      | otherwise =
          let txt = slice p q
              kind
                -- No keyword starts with a capital letter, and no keyword has
                -- more than eight bytes.
                | lastCon = TkConId txt
                | q - p > 8 = TkVarId txt
                | otherwise = fromMaybe (TkVarId txt) (keywordTokenKind extSet txt)
           in step q kind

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
                step e (TkError "unexpected record-dot access after hash-ending token")
            | hasRecordDot && prevTokenAllowsRecordDot prev -> step e TkRecordDot
            | otherwise -> plainOperator p e c
      | otherwise = plainOperator p e c
      where
        e = symbolEnd p
        opLen = e - p

    plainOperator :: Int -> Int -> Char -> Step
    plainOperator p e c =
      let txt = slice p e
          kind =
            case if e - p <= 2 then reservedOpTokenKind txt else Nothing of
              Just reserved -> reserved
              Nothing
                | hasArrows, Just arrowKind <- arrowOpTokenKind txt -> arrowKind
                | hasUnicode -> unicodeOpTokenKind hasArrows txt c
                | c == ':' -> TkConSym txt
                | otherwise -> TkVarSym txt
       in step e kind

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
      | otherwise = step (p + 1) (TkVarSym "@")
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
      | isIdentStart (charAt (p + 1)) && byteAt (quoterEnd (p + 1)) == 124 = needOldLexer p
      | otherwise = simple p 1 TkSpecialLBracket

    -- A number. The forms with an underscore or a MagicHash suffix, and
    -- the hexadecimal floats, go to the old lexer.
    numberAt :: Int -> Step
    numberAt p
      | A.unsafeIndex arr p == 48 && isBaseMarker (byteAt (p + 1)) = baseNumberAt p
      | b1 == 46 && isAsciiDigit (byteAt (e + 1)) =
          let f = digitsEnd (e + 1)
           in if byteAt f == 101 || byteAt f == 69
                then case exponentEnd f of
                  -1 -> floatAt p e f f f
                  x -> floatAt p e f f x
                else floatAt p e f f f
      | b1 == 101 || b1 == 69 =
          case exponentEnd e of
            -1 -> intToken
            x -> floatAt p e e e x
      | b1 == 95 = needOldLexer p
      | b1 == 35 && hasNumberHash = needOldLexer p
      | otherwise = intToken
      where
        e = digitsEnd p
        b1 = byteAt e
        intToken
          | e - p > 18 = step e (TkInteger (integerValue 10 p e) TInteger)
          | !value <- toInteger (digitsValue p e 0) = step e (TkInteger value TInteger)

    -- A decimal float. The arguments are the start, the end of the whole
    -- part, the start and the end of the fraction digits after the @.@
    -- (the same index if there is no fraction), and the end of the float.
    -- An exponent, if there is one, comes from the end of the fraction to
    -- the end of the float.
    floatAt :: Int -> Int -> Int -> Int -> Int -> Step
    floatAt !p !wholeEnd !fracEnd0 !fracEnd !x
      | byteAt x == 95 = needOldLexer p
      | byteAt x == 35 && hasNumberHash = needOldLexer p
      | otherwise =
          let fracStart = if fracEnd0 > wholeEnd then wholeEnd + 1 else wholeEnd
              fracLen = fracEnd - fracStart
              mantissa = integerValue 10 p wholeEnd * 10 ^ fracLen + integerValue 10 fracStart fracEnd
              !value = FloatValue mantissa (expo - toInteger fracLen) FloatBase10
           in step x (TkFloat value TFractional)
      where
        expo
          | x == fracEnd = 0
          | byteAt (fracEnd + 1) == 45 = negate (integerValue 10 (fracEnd + 2) x)
          | byteAt (fracEnd + 1) == 43 = integerValue 10 (fracEnd + 2) x
          | otherwise = integerValue 10 (fracEnd + 1) x

    -- The end of the exponent at an @e@ or an @E@, or -1 if no valid
    -- exponent comes there.
    exponentEnd :: Int -> Int
    exponentEnd !i =
      let j = if byteAt (i + 1) == 43 || byteAt (i + 1) == 45 then i + 2 else i + 1
          k = digitsEnd j
       in if k == j then -1 else k

    -- A hexadecimal, octal or binary integer. Without BinaryLiterals, the
    -- old lexer reads @0b1@ as the integer @0@.
    baseNumberAt :: Int -> Step
    baseNumberAt p
      | d == s = needOldLexer p
      | base == 2 && not hasBinaryLiterals = needOldLexer p
      | base == 16 && (b == 46 || b == 112 || b == 80) = needOldLexer p
      | b == 95 = needOldLexer p
      | b == 35 && hasNumberHash = needOldLexer p
      | otherwise = step d (TkInteger (integerValue base s d) TInteger)
      where
        marker = byteAt (p + 1)
        base
          | marker == 120 || marker == 88 = 16
          | marker == 111 || marker == 79 = 8
          | otherwise = 2
        s = p + 2
        d = baseDigitsEnd base s
        b = byteAt d

    baseDigitsEnd :: Int -> Int -> Int
    baseDigitsEnd !base !i
      | Just _ <- digitValue base (byteAt i) = baseDigitsEnd base (i + 1)
      | otherwise = i

    -- The value of the digits from the start to the end, in a base.
    integerValue :: Int -> Int -> Int -> Integer
    integerValue !base !i0 !e0 = loop i0 0
      where
        loop !i !acc
          | i >= e0 = acc
          | otherwise =
              case digitValue base (A.unsafeIndex arr i) of
                Just v -> loop (i + 1) (acc * toInteger base + toInteger v)
                Nothing -> acc

    -- A pragma. A pragma that GHC does not know ends where a block comment
    -- ends. The pragmas that change the position (@LINE@ and
    -- @COLUMN@), the pragmas that have Haskell code in the body (@RULES@)
    -- and a pragma without its @#-}@ go to the old lexer.
    pragmaAt :: Int -> Step
    pragmaAt p
      | isCommentPragma (slice (p + 3) end) =
          case blockCommentEnd (p + 2) 1 of
            -1 -> needOldLexer p
            e ->
              let raw = slice p e
                  !pragma = Pragma {pragmaType = commentPragmaType raw, pragmaRawText = raw}
               in step e (TkPragma pragma)
      | otherwise = knownPragmaAt p

    knownPragmaAt :: Int -> Step
    knownPragmaAt p =
      case pragmaCloseAt (p + 3) of
        -1 -> needOldLexer p
        c ->
          let body = slice (p + 3) c
              keyword = T.toUpper (T.takeWhile (not . isSpace) (T.dropWhile isSpace body))
           in if keyword == "LINE" || keyword == "COLUMN" || keyword == "RULES"
                then needOldLexer p
                else
                  let !pragma = Pragma {pragmaType = parsePragmaType body, pragmaRawText = slice p (c + 3)}
                   in step (c + 3) (TkPragma pragma)

    -- The index of the first @#-}@ from an index, or -1.
    pragmaCloseAt :: Int -> Int
    pragmaCloseAt !i
      | i + 2 >= end = -1
      | A.unsafeIndex arr i == 35 && A.unsafeIndex arr (i + 1) == 45 && A.unsafeIndex arr (i + 2) == 125 = i
      | otherwise = pragmaCloseAt (i + 1)

    -- A character literal, a Template Haskell name quote or a promotion
    -- tick. The forms that this function does not know go to the old
    -- lexer.
    charLiteralAt :: Int -> Step
    charLiteralAt p
      | p + 1 >= end = needOldLexer p
      | b1 == 92 =
          -- An escape. A valid character literal has one escape and then
          -- the closing quote.
          case escapeAt (p + 2) of
            Escape q code
              -- This is one guard with '&&', not two guards with a comma.
              -- AIHC 1.0.2 makes incorrect code for two guards after a
              -- pattern synonym if the result is an unboxed tuple.
              | code >= 0 && byteAt q == 39 -> charToken (q + 1) (chr code)
              | otherwise -> needOldLexer p
      | b1 == 39 =
          -- @''@: a type name quote, or a form for the old lexer.
          if hasThQuotes && (isIdentStart c2 || c2 == '(' || c2 == '[')
            then simple p 2 TkTHTypeQuoteTick
            else needOldLexer p
      | c1 < ' ' || c1 == '\DEL' = needOldLexer p
      | byteAt (p + 1 + w1) == 39 = charToken (p + 2 + w1) c1
      -- Not a valid character literal: the body has more than one
      -- character.
      | hasThQuotes = simple p 1 TkTHQuoteTick
      | isPromotionStart (charAt (horizontalSpaceEnd (p + 1))) =
          step (p + 1) (TkVarSym "'")
      | otherwise = needOldLexer p
      where
        b1 = A.unsafeIndex arr (p + 1)
        c1 = charAt (p + 1)
        w1 = charWidth b1
        c2 = charAt (p + 2)
        charToken e c
          | hasMagicHash && byteAt e == 35 = step (e + 1) (TkCharHash c (slice p (e + 1)))
          | otherwise = step e (TkChar c)

    horizontalSpaceEnd !i
      | byteAt i == 32 || byteAt i == 9 = horizontalSpaceEnd (i + 1)
      | otherwise = i

    stringLiteralAt :: Int -> Step
    stringLiteralAt p
      | hasMultilineStrings && byteAt (p + 1) == 34 && byteAt (p + 2) == 34 = needOldLexer p
      | otherwise = stringBody p (p + 1) 0

    -- Read the body of a string literal. The arguments are the start of
    -- the literal, the index, and the count of bytes that the escapes before
    -- the index remove. The UTF-8 form of a character is always shorter than
    -- its escape, thus the count is 0 only if there are no escapes. The body
    -- is then a slice of the input.
    stringBody :: Int -> Int -> Int -> Step
    stringBody !p !i !removed
      | i >= end = needOldLexer p
      | otherwise =
          case A.unsafeIndex arr i of
            34 ->
              let !body
                    | removed == 0 = slice (p + 1) i
                    | otherwise = unescape (p + 1) (i - p - 1 - removed)
               in if hasMagicHash && byteAt (i + 1) == 35
                    then
                      -- A primitive string has only Latin-1 characters. The
                      -- old lexer gives the error for other characters.
                      if T.any (>= '\256') body
                        then needOldLexer p
                        else step (i + 2) (TkStringHash body (slice p (i + 2)))
                    else step (i + 1) (TkString body)
            92 ->
              case escapeAt (i + 1) of
                Escape q code
                  | code >= 0 -> stringBody p q (removed + q - i - utf8Length (safe (chr code)))
                  | code == escapeEmpty -> stringBody p q (removed + q - i)
                  | otherwise -> needOldLexer p
            _ -> stringBody p (i + 1) removed

    -- The decoded form of the string body at an index. 'stringBody' found
    -- that the escapes are valid, and it gives the length of the result in
    -- bytes. Thus this function writes the result directly into one array.
    unescape :: Int -> Int -> Text
    unescape !start !len
      | len == 0 = T.empty
      | otherwise =
          let !bytes = runST $ do
                buffer <- A.new len
                let copy !i !o
                      | o >= len = pure ()
                      | otherwise =
                          case A.unsafeIndex arr i of
                            92 ->
                              case escapeAt (i + 1) of
                                Escape q code
                                  | code >= 0 -> do
                                      width <- C.unsafeWrite buffer o (safe (chr code))
                                      copy q (o + width)
                                  | otherwise -> copy q o
                            b -> do
                              A.unsafeWrite buffer o b
                              copy (i + 1) (o + 1)
                copy start 0
                A.unsafeFreeze buffer
           in Text bytes 0 len

    -- The escape after a backslash at index @i@: the index after the
    -- escape and the code of the character. The code is 'escapeEmpty' for
    -- @\\&@ and for a gap, and 'escapeInvalid' for an invalid escape. The
    -- rules are the rules of 'parseEscapeWithLength' of the old lexer.
    escapeAt :: Int -> EscapeResult
    escapeAt !i
      | i >= end = Escape i escapeInvalid
      | otherwise =
          case A.unsafeIndex arr i of
            97 -> Escape (i + 1) 7 -- a
            98 -> Escape (i + 1) 8 -- b
            102 -> Escape (i + 1) 12 -- f
            110 -> Escape (i + 1) 10 -- n
            114 -> Escape (i + 1) 13 -- r
            116 -> Escape (i + 1) 9 -- t
            118 -> Escape (i + 1) 11 -- v
            92 -> Escape (i + 1) 92
            34 -> Escape (i + 1) 34
            39 -> Escape (i + 1) 39
            38 -> Escape (i + 1) escapeEmpty -- &
            94
              | b <- byteAt (i + 1), b >= 64, b <= 95 -> Escape (i + 2) (fromIntegral b - 64)
              | otherwise -> Escape i escapeInvalid
            120 -> numericEscape 16 (i + 1) (i + 1) 0 -- x
            111 -> numericEscape 8 (i + 1) (i + 1) 0 -- o
            b
              | isAsciiDigit b -> numericEscape 10 i i 0
              | isSpace (charAt i) ->
                  let j = gapSpaceEnd i
                   in if byteAt j == 92 then Escape (j + 1) escapeEmpty else Escape i escapeInvalid
              | otherwise -> namedEscape i namedEscapes

    numericEscape :: Int -> Int -> Int -> Int -> EscapeResult
    numericEscape !base !start !i !acc
      | Just d <- digitValue base (byteAt i) =
          -- Stop the value above the limit, so that it cannot overflow.
          numericEscape base start (i + 1) (min 0x110000 (acc * base + d))
      | i == start || acc > 0x10FFFF = Escape i escapeInvalid
      | otherwise = Escape i acc

    gapSpaceEnd !i
      | i < end, isSpace (charAt i) = gapSpaceEnd (i + charWidth (A.unsafeIndex arr i))
      | otherwise = i

    -- The first name in the table that comes at the index.
    namedEscape :: Int -> [NamedEscape] -> EscapeResult
    namedEscape !i = findName
      where
        !bytes = packBytes (byteAt i) (byteAt (i + 1)) (byteAt (i + 2))
        findName table =
          case table of
            [] -> Escape i escapeInvalid
            NamedEscape len name code : rest
              | bytes `unsafeShiftR` (24 - 8 * len) == name -> Escape (i + len) code
              | otherwise -> findName rest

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

-- | The result of a step: the end index and the kind of a token, or a
-- marker kind. 'TkBlockComment' marks trivia that ends at the index, and
-- 'TkEOF' marks a step for the old lexer. The lexer gives no token of these
-- kinds in a step. A step returns an unboxed tuple, thus it allocates no
-- result.
type Step = (# Int#, LexTokenKind #)

step :: Int -> LexTokenKind -> Step
step (I# e) !kind = (# e, kind #)
{-# INLINE step #-}

trivia :: Int -> Step
trivia (I# e) = (# e, TkBlockComment #)
{-# INLINE trivia #-}

-- | A step for the old lexer. The argument is not used.
needOldLexer :: Int -> Step
needOldLexer _ = (# 0#, TkEOF #)
{-# INLINE needOldLexer #-}

-- | The index after an escape, and the code of its character. The numbers
-- have no boxes, thus the lexer allocates nothing for an escape.
type EscapeResult = (# Int#, Int# #)

pattern Escape :: Int -> Int -> EscapeResult
pattern Escape q code <- (# boxInt -> q, boxInt -> code #)
  where
    Escape (I# q) (I# code) = (# q, code #)

{-# COMPLETE Escape #-}

{-# INLINE Escape #-}

boxInt :: Int# -> Int
boxInt = I#
{-# INLINE boxInt #-}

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

-- | A name of an ASCII control character in an escape: the length of the
-- name, the bytes of the name in the low bits of a word, and the code of the
-- character.
data NamedEscape = NamedEscape !Int !Word !Int

-- | Pack three bytes into the low 24 bits of a word.
packBytes :: Word8 -> Word8 -> Word8 -> Word
packBytes a b c =
  (fromIntegral a `unsafeShiftL` 16) .|. (fromIntegral b `unsafeShiftL` 8) .|. fromIntegral c
{-# INLINE packBytes #-}

-- | The named escapes of the Haskell report, in the order of the old
-- lexer: @SOH@ comes before @SO@, thus the longer name wins.
namedEscapes :: [NamedEscape]
namedEscapes =
  [ named "NUL" '\NUL',
    named "SOH" '\SOH',
    named "STX" '\STX',
    named "ETX" '\ETX',
    named "EOT" '\EOT',
    named "ENQ" '\ENQ',
    named "ACK" '\ACK',
    named "BEL" '\BEL',
    named "BS" '\BS',
    named "HT" '\HT',
    named "LF" '\LF',
    named "VT" '\VT',
    named "FF" '\FF',
    named "CR" '\CR',
    named "SO" '\SO',
    named "SI" '\SI',
    named "DLE" '\DLE',
    named "DC1" '\DC1',
    named "DC2" '\DC2',
    named "DC3" '\DC3',
    named "DC4" '\DC4',
    named "NAK" '\NAK',
    named "SYN" '\SYN',
    named "ETB" '\ETB',
    named "CAN" '\CAN',
    named "EM" '\EM',
    named "SUB" '\SUB',
    named "ESC" '\ESC',
    named "FS" '\FS',
    named "GS" '\GS',
    named "RS" '\RS',
    named "US" '\US',
    named "SP" '\SP',
    named "DEL" '\DEL'
  ]
  where
    named name c =
      NamedEscape (length name) (List.foldl' (\acc b -> acc * 256 + fromIntegral (fromEnum b)) 0 (name :: String)) (fromEnum c)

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

-- | Skip the ASCII white space from an index: the index after it, the line,
-- the column and the line start flag. This is 'advance' together with the
-- search for the end.
skipSpace :: A.Array -> Int -> Int -> Int -> Int -> Bool -> (# Int, Int, Int, Bool #)
skipSpace arr !end = loop
  where
    loop !i !line !col !atLS
      | i >= end = (# i, line, col, atLS #)
      | otherwise =
          case A.unsafeIndex arr i of
            32 -> loop (i + 1) line (col + 1) atLS
            10 -> loop (i + 1) (line + 1) 1 True
            9 -> loop (i + 1) line (nextTabStop col) atLS
            b
              | isAsciiSpace b -> loop (i + 1) line (col + 1) atLS
              | otherwise -> (# i, line, col, atLS #)

isAsciiSpaceOrBreak :: Word8 -> Bool
isAsciiSpaceOrBreak b = b == 32 || (b >= 9 && b <= 13)
{-# INLINE isAsciiSpaceOrBreak #-}

-- | The first byte of a string literal or of a pragma.
isMultiline :: Word8 -> Bool
isMultiline b = b == 34 || b == 123
{-# INLINE isMultiline #-}

-- | The count of characters of a token from @p@ to @e@. The input ends at
-- @end@. Almost all tokens are ASCII, thus the test of eight bytes at a time
-- usually gives the result.
tokenColumns :: A.Array -> Int -> Int -> Int -> Int
tokenColumns arr !end !p !e
  | e - p == 1 = 1
  | otherwise = ascii p
  where
    ascii !i
      | i >= e = e - p
      | i + 8 <= end && word64At arr i .&. 0x8080808080808080 == 0 = ascii (i + 8)
      | otherwise = count i (i - p)
    -- A byte that continues a UTF-8 character is not a character.
    count !i !n
      | i >= e = n
      | A.unsafeIndex arr i .&. 0xC0 == 0x80 = count (i + 1) n
      | otherwise = count (i + 1) (n + 1)

-- | The eight bytes at an index, in the byte order of the machine.
word64At :: A.Array -> Int -> Word64
word64At (A.ByteArray bytes) (I# i) = W64# (indexWord8ArrayAsWord64# bytes i)
{-# INLINE word64At #-}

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
data OldLexerResult
  = OldLexerDone !Int
  | OldLexerNext !Int !LexerState

-- | The states of the rule that stops 'lexFlatImportTokens' after the
-- imports. A positive state is the column of the module body: the lexer
-- stops at the first token at the start of a line, at this column or to
-- its left, that is not @import@, a comma, or a closing bracket. This is the
-- layout rule of the module body: such a token starts a new item, or it closes
-- the body.
stopNever, stopStart, stopInHeader, stopAfterWhere, stopNow :: Int

-- | Never stop. This is the state for a module body with explicit braces:
-- the layout rule does not apply to it.
stopNever = 0

-- | Before the first token that is not a pragma.
stopStart = -1

-- | After @module@, before @where@.
stopInHeader = -2

-- | After the @where@ of the module header, before the first token of the
-- body.
stopAfterWhere = -3

-- | Stop before this token.
stopNow = -4

-- | The next state of the stop rule after a token. Pragmas do not change the
-- state, because the parser steps over them. A @;@ token only separates
-- items, thus it never stops the lexer. But the first token of the body
-- gives the column of the body, also if it is a @;@.
nextStopState :: Int -> LexTokenKind -> Int -> Bool -> Int
nextStopState stop kind col atLineStart =
  case kind of
    TkPragma _ -> stop
    TkSpecialSemicolon
      | stop == stopStart || stop == stopAfterWhere -> col
      | otherwise -> stop
    _
      | stop > 0 ->
          if atLineStart && col <= stop && kind /= TkKeywordImport && not (isListTail kind)
            then stopNow
            else stop
      | stop == stopNever -> stopNever
      | stop == stopInHeader ->
          if kind == TkKeywordWhere then stopAfterWhere else stop
      | stop == stopStart && kind == TkKeywordModule -> stopInHeader
      -- The first token of the module body.
      | kind == TkSpecialLBrace -> stopNever
      | kind == TkKeywordImport -> col
      | otherwise -> stopNow
  where
    -- A comma or a closing bracket cannot start an item. It is an error in
    -- the import before it, and the parser continues at the next item.
    isListTail k = k == TkSpecialComma || k /= TkEOF && layoutClassOf k == classCloser

-- | Update the stop rule for the next token. The result is 'True' if the
-- lexer must stop before the token.
stopBefore :: STUArray s Int Int -> LexTokenKind -> Int -> Bool -> ST s Bool
stopBefore !cell kind !col !atLineStart = do
  stop <- unsafeRead cell 0
  let stop' = nextStopState stop kind col atLineStart
  unsafeWrite cell 0 stop'
  pure (stop' == stopNow)
{-# NOINLINE stopBefore #-}

-- | The token arrays and the count of tokens in them.
data Final s
  = Final
      !(STArray s Int LexTokenKind)
      !(STUArray s Int Word64)
      !Int

emptySlot :: LexTokenKind
emptySlot = error "Aihc.Parser.Internal.Flat.Lexer: empty slot"
{-# NOINLINE emptySlot #-}

-- | Write a token at an index: its kind, start column, start and end byte
-- offsets, and line start flag. The arrays must have space for the token.
writeToken ::
  STArray s Int LexTokenKind ->
  STUArray s Int Word64 ->
  Int ->
  LexTokenKind ->
  Int ->
  Int ->
  Int ->
  Bool ->
  ST s ()
writeToken kinds ws n !kind startCol startOff endOff atLS = do
  unsafeWriteSTArray kinds n kind
  let base = wordsPerToken * n
      !(PackedSourceSpan offsets) = SourceSpan startOff endOff
  unsafeWrite ws base offsets
  unsafeWrite ws (base + 1) (flagsWord atLS kind startCol)
{-# INLINE writeToken #-}

-- | Copy the first @n@ tokens into arrays with space for @cap@ tokens.
grow :: STArray s Int LexTokenKind -> STUArray s Int Word64 -> Int -> Int -> ST s (Final s)
grow kinds ws n cap = do
  kinds' <- newSTArray (0, cap - 1) emptySlot
  ws' <- unsafeNewArray_ (0, wordsPerToken * cap - 1)
  let copyKinds i
        | i >= n = pure ()
        | otherwise = do
            unsafeReadSTArray kinds i >>= unsafeWriteSTArray kinds' i
            copyKinds (i + 1)
      copyWords i
        | i >= wordsPerToken * n = pure ()
        | otherwise = do
            unsafeRead ws i >>= unsafeWrite ws' i
            copyWords (i + 1)
  copyKinds 0
  copyWords 0
  pure (Final kinds' ws' n)
{-# NOINLINE grow #-}
