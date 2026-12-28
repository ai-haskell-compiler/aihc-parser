{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}

module Aihc.Parser.Lex.Types
  ( LexTokenKind (..),
    pattern TkVarRole,
    pattern TkVarFamily,
    pattern TkVarAs,
    pattern TkVarHiding,
    pattern TkVarQualified,
    pattern TkVarSafe,
    TokenOrigin (..),
    LexToken (..),
    LexerEnv (..),
    hasExt,
    LexerState (..),
    LayoutContext (..),
    LayoutFrame (..),
    LayoutSemicolons (..),
    LayoutIndentPolicy (..),
    ImplicitLayoutSpec (..),
    PendingLayout (..),
    ModuleLayoutMode (..),
    LayoutState (..),
    DirectiveUpdate (..),
    HashLineTrivia (..),
    mkLexerEnv,
    mkInitialLexerState,
    mkInitialLayoutState,
    layoutStart,
    mkToken,
    mkErrorToken,
    mkSpan,
    advanceChars,
    advanceN,
    consumeWhile,
    skipWhitespace,
    utf8CharWidth,
    tokenStartCol,
    virtualSymbolToken,
    isSymbolicOpChar,
    isUnicodeSymbol,
    isUnicodeSymbolCategory,
  )
where

import Aihc.Parser.Syntax.Core
import Aihc.Parser.Syntax.Core qualified as Syntax
import Data.Char (GeneralCategory (..), generalCategory, isAscii, isSpace, ord)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.Unsafe qualified as TU

data LexTokenKind
  = -- Keywords (reserved identifiers per Haskell Report Section 2.4)
    TkKeywordCase
  | TkKeywordClass
  | TkKeywordData
  | TkKeywordDefault
  | TkKeywordDeriving
  | TkKeywordDo
  | TkKeywordElse
  | TkKeywordForall
  | TkKeywordForeign
  | TkKeywordIf
  | TkKeywordImport
  | TkKeywordIn
  | TkKeywordInfix
  | TkKeywordInfixl
  | TkKeywordInfixr
  | TkKeywordInstance
  | TkKeywordLet
  | TkKeywordModule
  | TkKeywordNewtype
  | TkKeywordOf
  | TkKeywordThen
  | TkKeywordType
  | TkKeywordWhere
  | TkKeywordUnderscore
  | -- Extension-conditional keywords
    TkKeywordProc
  | TkKeywordStatic
  | TkKeywordRec
  | TkKeywordMdo
  | TkKeywordPattern
  | TkKeywordBy
  | TkKeywordUsing
  | -- QualifiedDo tokens (extension-conditional)

    -- | @M.do@ — carries the module qualifier
    TkQualifiedDo Text
  | -- | @M.mdo@ — carries the module qualifier
    TkQualifiedMdo Text
  | -- Reserved operators (per Haskell Report Section 2.4)
    TkReservedDotDot
  | TkReservedColon
  | TkReservedDoubleColon
  | TkReservedEquals
  | TkReservedBackslash
  | TkReservedPipe
  | TkReservedLeftArrow
  | TkReservedRightArrow
  | TkReservedAt
  | TkReservedDoubleArrow
  | -- LinearTypes multiplicity prefix (e.g. @%1@, @%m@, @%'Many@)
    TkPrefixPercent
  | -- LinearTypes arrow operator
    TkLinearArrow
  | -- Arrow notation reserved operators (Arrows extension)
    TkArrowTail
  | TkArrowTailReverse
  | TkDoubleArrowTail
  | TkDoubleArrowTailReverse
  | TkBananaOpen
  | TkBananaClose
  | -- Identifiers (per Haskell Report Section 2.4)
    TkVarId Text
  | TkConId Text
  | TkQVarId Text Text
  | TkQConId Text Text
  | TkImplicitParam Text
  | -- Operators (per Haskell Report Section 2.4)
    TkVarSym Text
  | TkConSym Text
  | TkQVarSym Text Text
  | TkQConSym Text Text
  | -- Literals
    TkInteger Integer NumericType
  | TkFloat FloatValue FloatType
  | TkChar Char
  | TkCharHash Char Text
  | TkString Text
  | TkStringHash Text Text
  | TkOverloadedLabel Text Text
  | -- Special characters (per Haskell Report Section 2.2)
    TkSpecialLParen
  | TkSpecialRParen
  | TkSpecialUnboxedLParen
  | TkSpecialUnboxedRParen
  | TkSpecialComma
  | TkSpecialSemicolon
  | TkSpecialLBracket
  | TkSpecialRBracket
  | TkSpecialBacktick
  | TkSpecialLBrace
  | TkSpecialRBrace
  | -- LexicalNegation support
    TkMinusOperator
  | TkPrefixMinus
  | -- Whitespace-sensitive operator support (GHC proposal 0229)
    TkPrefixBang
  | TkPrefixTilde
  | -- OverloadedRecordDot: '.' immediately after an expression, before a lowercase ident
    TkRecordDot
  | -- TypeApplications support
    TkTypeApp
  | -- Pragmas
    TkPragma Pragma
  | -- | The opening of a pragma whose body is lexed as ordinary tokens,
    -- such as @{-# RULES@. The text is the pragma keyword in upper case.
    TkPragmaOpen Text
  | -- | The @#-}@ that closes a pragma opened by 'TkPragmaOpen'.
    TkPragmaClose
  | -- TemplateHaskellQuotes bracket tokens
    TkTHExpQuoteOpen
  | TkTHExpQuoteClose
  | TkTHTypedQuoteOpen
  | TkTHTypedQuoteClose
  | TkTHDeclQuoteOpen
  | TkTHTypeQuoteOpen
  | TkTHPatQuoteOpen
  | TkTHQuoteTick
  | TkTHTypeQuoteTick
  | -- TemplateHaskell splice tokens (prefix $ and $$)
    TkTHSplice
  | TkTHTypedSplice
  | -- Other
    TkQuasiQuote Text Text
  | TkLineComment
  | TkBlockComment
  | TkError Text
  | TkEOF
  deriving (Eq, Ord, Show, Read)

pattern TkVarRole :: LexTokenKind
pattern TkVarRole = TkVarId "role"

pattern TkVarFamily :: LexTokenKind
pattern TkVarFamily = TkVarId "family"

pattern TkVarAs :: LexTokenKind
pattern TkVarAs = TkVarId "as"

pattern TkVarHiding :: LexTokenKind
pattern TkVarHiding = TkVarId "hiding"

pattern TkVarQualified :: LexTokenKind
pattern TkVarQualified = TkVarId "qualified"

pattern TkVarSafe :: LexTokenKind
pattern TkVarSafe = TkVarId "safe"

data TokenOrigin
  = FromSource
  | InsertedLayout
  deriving (Eq, Ord, Show, Read)

data LexToken = LexToken
  { lexTokenKind :: !LexTokenKind,
    lexTokenText :: !Text,
    lexTokenSpan :: !SourceSpan,
    -- | The start column, for the layout rule. The first column is 1. For a
    -- token after a @COLUMN@ pragma on the same line, this is the column of
    -- the pragma, because GHC applies the layout rule there. A virtual token
    -- has the column 0.
    lexTokenStartCol :: !Int,
    lexTokenOrigin :: !TokenOrigin,
    lexTokenAtLineStart :: !Bool
  }
  deriving (Eq, Ord, Show)

newtype LexerEnv = LexerEnv
  { lexerExtensions :: ExtensionSet
  }
  deriving (Eq, Show)

hasExt :: Extension -> LexerEnv -> Bool
hasExt ext env = memberExtension ext (lexerExtensions env)
{-# INLINE hasExt #-}

data LexerState = LexerState
  { lexerInput :: !Text,
    lexerLogicalSourceName :: !Text,
    lexerLine :: !Int,
    lexerCol :: !Int,
    lexerByteOffset :: !Int,
    lexerAtLineStart :: !Bool,
    lexerPrevTokenKind :: !(Maybe LexTokenKind),
    lexerHadTrivia :: !Bool,
    -- | Whether the lexer is inside a pragma opened by 'TkPragmaOpen', so
    -- that the next @#-}@ closes it.
    lexerInPragma :: !Bool,
    -- | The layout position of the first @COLUMN@ pragma since the last
    -- token: its column, and whether it is at the start of a line. See
    -- 'layoutStart'.
    lexerLayoutStart :: !(Maybe (Int, Bool))
  }
  deriving (Eq, Show)

data LayoutContext
  = -- | Explicit braces. The layout algorithm inserts no virtual token
    -- directly in them.
    LayoutExplicit
  | -- | An implicit layout block.
    LayoutImplicit !LayoutFrame
  | -- | Parentheses, brackets, or a TH quote. A bracket does not stop the
    -- layout rule: a new line in it is compared with the block around the
    -- bracket. The field is that block, or 'Nothing' if there is no block or
    -- if explicit braces come first. The field is a copy, thus the layout
    -- algorithm does not search the stack at each line. The copy does not get
    -- the later changes to 'layoutFrameThenElseDepth'.
    LayoutDelimiter !(Maybe LayoutFrame)
  deriving (Eq, Show)

data LayoutFrame = LayoutFrame
  { layoutFrameIndent :: !Int,
    layoutFrameSemicolons :: !LayoutSemicolons,
    -- do-block opened directly by a preceding 'then'/'else'; tracks nested
    -- classic ifs inside the block while the lexer still approximates this
    -- parse-error close.
    layoutFrameThenElseDepth :: !(Maybe Int)
  }
  deriving (Eq, Show)

data LayoutSemicolons
  = LayoutEmitSemicolons
  | LayoutSuppressSemicolons
  deriving (Eq, Show)

data LayoutIndentPolicy
  = LayoutStrictIndent
  | LayoutAllowNondecreasingIndent
  deriving (Eq, Show)

data ImplicitLayoutSpec = ImplicitLayoutSpec
  { implicitLayoutSemicolons :: !LayoutSemicolons,
    implicitLayoutIndentPolicy :: !LayoutIndentPolicy,
    implicitLayoutThenElseDepth :: !(Maybe Int),
    implicitLayoutFlushEmptyAtEOF :: !Bool
  }
  deriving (Eq, Show)

data PendingLayout
  = PendingImplicitLayout !ImplicitLayoutSpec
  | PendingMaybeMultiWayIf
  | PendingMaybeLambdaCases
  deriving (Eq, Show)

data ModuleLayoutMode
  = ModuleLayoutOff
  | ModuleLayoutSeekStart
  | ModuleLayoutAwaitWhere
  | ModuleLayoutAwaitBody
  | ModuleLayoutDone
  deriving (Eq, Show)

data LayoutState = LayoutState
  { layoutContexts :: [LayoutContext],
    layoutPendingLayout :: !(Maybe PendingLayout),
    layoutPrevTokenKind :: !(Maybe LexTokenKind),
    layoutModuleMode :: !ModuleLayoutMode,
    layoutPrevTokenEndSpan :: !(Maybe SourceSpan),
    layoutBuffer :: [LexToken],
    layoutNondecreasingIndent :: !Bool,
    layoutLambdaCase :: !Bool
  }
  deriving (Eq, Show)

data DirectiveUpdate = DirectiveUpdate
  { directiveLine :: !(Maybe Int),
    directiveCol :: !(Maybe Int),
    directiveSourceName :: !(Maybe Text)
  }
  deriving (Eq, Show)

data HashLineTrivia
  = HashLineDirective !DirectiveUpdate
  | HashLineShebang
  | HashLineMalformed
  deriving (Eq, Show)

mkLexerEnv :: [Extension] -> LexerEnv
mkLexerEnv exts = LexerEnv {lexerExtensions = mkExtensionSet exts}

mkInitialLexerState :: FilePath -> [Extension] -> Text -> (LexerEnv, LexerState)
mkInitialLexerState sourceName exts input =
  ( mkLexerEnv exts,
    LexerState
      { lexerInput = input,
        lexerLogicalSourceName = T.pack sourceName,
        lexerLine = 1,
        lexerCol = 1,
        lexerByteOffset = 0,
        lexerAtLineStart = True,
        lexerPrevTokenKind = Nothing,
        lexerHadTrivia = True,
        lexerInPragma = False,
        lexerLayoutStart = Nothing
      }
  )

mkInitialLayoutState :: Bool -> [Extension] -> LayoutState
mkInitialLayoutState enableModuleLayout exts =
  LayoutState
    { layoutContexts = [],
      layoutPendingLayout = Nothing,
      layoutPrevTokenKind = Nothing,
      layoutModuleMode =
        if enableModuleLayout
          then ModuleLayoutSeekStart
          else ModuleLayoutOff,
      layoutPrevTokenEndSpan = Nothing,
      layoutBuffer = [],
      layoutNondecreasingIndent = Syntax.NondecreasingIndentation `elem` exts,
      layoutLambdaCase = Syntax.LambdaCase `elem` exts
    }

-- | The column that the layout rule uses for a token at the position, and
-- whether the token is at the start of a line.
--
-- GHC applies the layout rule at a @COLUMN@ pragma, and not again at a token
-- after it on the same line. If the token is on a later line, GHC applies the
-- rule at the token too. If the pragma is also at the start of a line, this
-- has the same effect as to apply the rule one time at the smaller column.
layoutStart :: LexerState -> (Int, Bool)
layoutStart st =
  case lexerLayoutStart st of
    Nothing -> (lexerCol st, lexerAtLineStart st)
    Just (col, atLineStart)
      | not (lexerAtLineStart st) -> (col, atLineStart)
      | atLineStart -> (min col (lexerCol st), True)
      | otherwise -> (lexerCol st, True)
{-# INLINE layoutStart #-}

mkToken :: LexerState -> LexerState -> Text -> LexTokenKind -> LexToken
mkToken start end tokTxt kind =
  case layoutStart start of
    (startCol, atLineStart) ->
      LexToken
        { lexTokenKind = kind,
          lexTokenText = tokTxt,
          lexTokenSpan = mkSpan start end,
          lexTokenStartCol = startCol,
          lexTokenOrigin = FromSource,
          lexTokenAtLineStart = atLineStart
        }

mkErrorToken :: LexerState -> LexerState -> Text -> Text -> LexToken
mkErrorToken start end rawTxt msg = mkToken start end rawTxt (TkError msg)

mkSpan :: LexerState -> LexerState -> SourceSpan
mkSpan start end = SourceSpan (lexerByteOffset start) (lexerByteOffset end)

-- | Consume a prefix of the input, updating the source position.
--
-- Every character advances the byte offset by its own UTF-8 width, so the new
-- offset is just the old one plus the byte length of @consumed@; only the
-- line/column/line-start fields need a scan.  That scan walks byte indices
-- with 'TU.iter' so the UTF-8 width of each character comes from the iterator
-- instead of being recomputed from the character.
advanceChars :: Text -> LexerState -> LexerState
advanceChars consumed st =
  let !nbytes = TU.lengthWord8 consumed
      go !i !line !col !atLineStart
        | i >= nbytes = (line, col, atLineStart)
        | otherwise =
            let TU.Iter ch d = TU.iter consumed i
             in case ch of
                  '\n' -> go (i + d) (line + 1) 1 True
                  '\t' ->
                    let nextTabStop = 8 - ((col - 1) `mod` 8)
                     in go (i + d) line (col + nextTabStop) atLineStart
                  _
                    -- Printable ASCII is the overwhelmingly common case and
                    -- is never a space character, so it is settled before the
                    -- 'isSpace' test.  Space itself (and any other space
                    -- character) falls through to the guard below, which
                    -- leaves 'atLineStart' alone exactly as before.
                    | ch > ' ' && isAscii ch -> go (i + d) line (col + 1) False
                    | isSpace ch -> go (i + d) line (col + 1) atLineStart
                    | otherwise -> go (i + d) line (col + 1) False
      (!finalLine, !finalCol, !finalAtLineStart) =
        go 0 (lexerLine st) (lexerCol st) (lexerAtLineStart st)
   in st
        { -- The consumed text is a prefix of the input, so dropping its UTF-8
          -- byte length avoids a second scan of the characters.
          lexerInput = TU.dropWord8 nbytes (lexerInput st),
          lexerLine = finalLine,
          lexerCol = finalCol,
          lexerByteOffset = lexerByteOffset st + nbytes,
          lexerAtLineStart = finalAtLineStart
        }

advanceN :: Int -> LexerState -> LexerState
advanceN n st = advanceChars (T.take n (lexerInput st)) st

consumeWhile :: (Char -> Bool) -> LexerState -> LexerState
consumeWhile f st =
  let consumed = T.takeWhile f (lexerInput st)
   in advanceChars consumed st

-- | Skip leading Haskell whitespace in one pass and record that trivia was
-- seen. Equivalent to @markHadTrivia (consumeWhile isHaskellWhitespace)@ but
-- without the intermediate slice and the second lexer-state copy.
skipWhitespace :: LexerState -> LexerState
skipWhitespace st =
  let input = lexerInput st
      !len = TU.lengthWord8 input
      go !i !line !col !byteOff !atLineStart
        | i >= len = finish i line col byteOff atLineStart
        | otherwise =
            let TU.Iter ch d = TU.iter input i
             in case ch of
                  '\n' -> go (i + d) (line + 1) 1 (byteOff + 1) True
                  '\t' ->
                    let nextTabStop = 8 - ((col - 1) `mod` 8)
                     in go (i + d) line (col + nextTabStop) (byteOff + 1) atLineStart
                  ' ' -> go (i + d) line (col + 1) (byteOff + 1) atLineStart
                  _
                    | isSpace ch -> go (i + d) line (col + 1) (byteOff + d) atLineStart
                    | otherwise -> finish i line col byteOff atLineStart
      finish i line col byteOff atLineStart =
        st
          { lexerInput = TU.dropWord8 i input,
            lexerLine = line,
            lexerCol = col,
            lexerByteOffset = byteOff,
            lexerAtLineStart = atLineStart,
            lexerHadTrivia = True
          }
   in go 0 (lexerLine st) (lexerCol st) (lexerByteOffset st) (lexerAtLineStart st)

tokenStartCol :: LexToken -> Int
tokenStartCol = lexTokenStartCol

virtualSymbolToken :: Text -> SourceSpan -> LexToken
virtualSymbolToken sym span' =
  LexToken
    { lexTokenKind = case sym of
        "{" -> TkSpecialLBrace
        "}" -> TkSpecialRBrace
        ";" -> TkSpecialSemicolon
        _ -> error ("virtualSymbolToken: unknown symbol: " ++ show sym),
      lexTokenText = sym,
      lexTokenSpan = span',
      lexTokenStartCol = 0,
      lexTokenOrigin = InsertedLayout,
      lexTokenAtLineStart = False
    }

utf8CharWidth :: Char -> Int
utf8CharWidth ch =
  case ord ch of
    code
      | code <= 0x7F -> 1
      | code <= 0x7FF -> 2
      | code <= 0xFFFF -> 3
      | otherwise -> 4

-- | Characters that may appear in a symbolic operator.
--
-- The ASCII branch lists exactly @:!#$%&*+./\<=>?\@\\^|-~@; every ASCII
-- character that 'isUnicodeSymbol' would accept (@+ \< = > | ~ $@) is already
-- in that list, so the split loses nothing.  It is written as a @case@ rather
-- than @elem@ over a string because this predicate runs on nearly every lexed
-- character and @elem@ would walk a 21-element list each time.
isSymbolicOpChar :: Char -> Bool
isSymbolicOpChar c
  | isAscii c =
      case c of
        ':' -> True
        '!' -> True
        '#' -> True
        '$' -> True
        '%' -> True
        '&' -> True
        '*' -> True
        '+' -> True
        '.' -> True
        '/' -> True
        '<' -> True
        '=' -> True
        '>' -> True
        '?' -> True
        '@' -> True
        '\\' -> True
        '^' -> True
        '|' -> True
        '-' -> True
        '~' -> True
        _ -> False
  | otherwise = isUnicodeSymbol c

isUnicodeSymbol :: Char -> Bool
isUnicodeSymbol c =
  isUnicodeSymbolCategory c
    || c == '∷'
    || c == '⇒'
    || c == '→'
    || c == '←'
    || c == '∀'
    || c == '⤙'
    || c == '⤚'
    || c == '⤛'
    || c == '⤜'
    || c == '⦇'
    || c == '⦈'
    || c == '⟦'
    || c == '⟧'
    || c == '⊸'

isUnicodeSymbolCategory :: Char -> Bool
isUnicodeSymbolCategory c =
  case generalCategory c of
    MathSymbol -> True
    CurrencySymbol -> True
    ModifierSymbol -> not (isAscii c)
    OtherSymbol -> True
    ConnectorPunctuation -> not (isAscii c)
    DashPunctuation -> not (isAscii c)
    OtherPunctuation -> not (isAscii c)
    _ -> False
