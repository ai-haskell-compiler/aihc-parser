{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE OverloadedStrings #-}

module Aihc.Parser.Lex.Layout
  ( applyLayoutTokens,
    layoutTransition,
    closeImplicitLayoutContext,
  )
where

import Aihc.Parser.Lex.Pragmas (opensModuleBlock)
import Aihc.Parser.Lex.Types
import Aihc.Parser.Syntax.Core (Extension, SourceSpan)
import Control.Applicative ((<|>))
import Data.Maybe (fromMaybe)
import Data.Text (Text)

ordinaryLayout :: ImplicitLayoutSpec
ordinaryLayout =
  ImplicitLayoutSpec
    { implicitLayoutSemicolons = LayoutEmitSemicolons,
      implicitLayoutIndentPolicy = LayoutAllowNondecreasingIndent,
      implicitLayoutThenElseDepth = Nothing,
      implicitLayoutFlushEmptyAtEOF = False
    }

strictLayout :: ImplicitLayoutSpec
strictLayout = ordinaryLayout {implicitLayoutIndentPolicy = LayoutStrictIndent}

caseAlternativeLayout :: ImplicitLayoutSpec
caseAlternativeLayout =
  strictLayout
    { implicitLayoutFlushEmptyAtEOF = True
    }

multiWayIfLayout :: ImplicitLayoutSpec
multiWayIfLayout =
  strictLayout
    { implicitLayoutSemicolons = LayoutSuppressSemicolons
    }

thenElseDoLayout :: ImplicitLayoutSpec
thenElseDoLayout =
  ordinaryLayout
    { implicitLayoutThenElseDepth = Just 0
    }

applyLayoutTokens :: Bool -> [Extension] -> [LexToken] -> [LexToken]
applyLayoutTokens enableModuleLayout exts =
  go (mkInitialLayoutState enableModuleLayout exts)
  where
    go st toks =
      case toks of
        [] ->
          -- The lexer ends every token list with 'TkEOF', and that transition
          -- closes every open context, so normally nothing is left here. A
          -- list that ends without 'TkEOF' anchors any remaining virtual
          -- tokens to the last source token; without one there is nothing to
          -- anchor them to.
          case layoutPrevTokenEndSpan st of
            Nothing -> []
            Just eofAnchor ->
              case finalizeModuleLayoutAtEOF st eofAnchor of
                (moduleInserted, stAfterModule) ->
                  case flushPendingCaseLayoutAtEOF stAfterModule eofAnchor of
                    (pendingInserted, stAfterPending) ->
                      moduleInserted <> pendingInserted <> closeAllImplicit (layoutContexts stAfterPending) eofAnchor
        tok : rest ->
          case layoutTransition st tok of
            (emitted, stNext) -> emitted <> go stNext rest

finalizeModuleLayoutAtEOF :: LayoutState -> SourceSpan -> ([LexToken], LayoutState)
finalizeModuleLayoutAtEOF st anchor =
  case layoutModuleMode st of
    mode
      | mode == ModuleLayoutSeekStart || mode == ModuleLayoutAwaitBody ->
          ( [virtualSymbolToken "{" anchor, virtualSymbolToken "}" anchor],
            st {layoutModuleMode = ModuleLayoutDone, layoutPendingLayout = Nothing}
          )
    _ -> ([], st)

{-# INLINE noteModuleLayoutBeforeToken #-}
noteModuleLayoutBeforeToken :: LayoutState -> LexToken -> LayoutState
noteModuleLayoutBeforeToken st tok =
  case layoutModuleMode st of
    ModuleLayoutAwaitBody -> st {layoutModuleMode = ModuleLayoutDone}
    ModuleLayoutSeekStart ->
      case lexTokenKind tok of
        -- A pragma that is a token for GHC opens the block, as other tokens do.
        TkPragma pragma | not (opensModuleBlock pragma) -> st
        TkLineComment -> st
        TkBlockComment -> st
        TkKeywordModule -> st {layoutModuleMode = ModuleLayoutAwaitWhere}
        -- The module has no header, thus it starts at this token. Forget the
        -- pragmas before it: the virtual @{@ then has the span of the token,
        -- and the span of the module does not contain the pragmas. See
        -- 'closeAnchor'.
        _ ->
          st
            { layoutModuleMode = ModuleLayoutDone,
              layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout),
              layoutPrevTokenEndSpan = Nothing
            }
    _ -> st

{-# INLINE noteModuleLayoutAfterToken #-}
noteModuleLayoutAfterToken :: LayoutState -> LexToken -> LayoutState
noteModuleLayoutAfterToken st tok =
  case layoutModuleMode st of
    ModuleLayoutAwaitWhere
      | lexTokenKind tok == TkKeywordWhere ->
          st {layoutModuleMode = ModuleLayoutAwaitBody, layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    _ -> st

-- | Open the block of the layout keyword before the token. The last result is
-- 'True' if the layout rule must not look at the token again. GHC does not
-- apply the layout rule to the token directly after a layout keyword or after
-- @if@, also if the token is on a new line. But a @{@ must not be to the left
-- of the enclosing block.
{-# INLINE openPendingLayout #-}
openPendingLayout :: LayoutState -> LexToken -> ([LexToken], LayoutState, Bool)
openPendingLayout st tok =
  case layoutPendingLayout st of
    Nothing -> ([], st, False)
    Just pending ->
      case pending of
        PendingMaybeMultiWayIf ->
          case lexTokenKind tok of
            TkReservedPipe -> openImplicitLayout multiWayIfLayout st tok
            tkKind ->
              ( [],
                noteClassicIfInAfterThenElse (st {layoutPendingLayout = Nothing}),
                tkKind /= TkSpecialLBrace || bracePassesBOL
              )
        PendingMaybeLambdaCases ->
          case lexTokenKind tok of
            TkSpecialLBrace -> ([], st {layoutPendingLayout = Nothing}, bracePassesBOL)
            tkKind
              | closesDelimiter tkKind ->
                  let anchor = closeAnchor st tok
                      openTok = virtualSymbolToken "{" anchor
                      closeTok = virtualSymbolToken "}" anchor
                   in ([openTok, closeTok], st {layoutPendingLayout = Nothing}, False)
            _ -> openImplicitLayout caseAlternativeLayout st tok
        PendingImplicitLayout spec ->
          case lexTokenKind tok of
            TkSpecialLBrace -> ([], st {layoutPendingLayout = Nothing}, bracePassesBOL)
            tkKind
              | closesDelimiter tkKind ->
                  -- Closing delimiter immediately after layout-opener (e.g. [d| |])
                  -- produces empty implicit layout {}, then the closer proceeds normally.
                  let anchor = closeAnchor st tok
                      openTok = virtualSymbolToken "{" anchor
                      closeTok = virtualSymbolToken "}" anchor
                   in ([openTok, closeTok], st {layoutPendingLayout = Nothing}, False)
            _ -> openImplicitLayout spec st tok
  where
    bracePassesBOL = tokenStartCol tok >= currentLayoutIndent (layoutContexts st)

openImplicitLayout :: ImplicitLayoutSpec -> LayoutState -> LexToken -> ([LexToken], LayoutState, Bool)
openImplicitLayout spec st tok =
  let col = tokenStartCol tok
      parentIndent = currentLayoutIndent (layoutContexts st)
      openTok = virtualSymbolToken "{" emptyAnchor
      emptyAnchor = closeAnchor st tok
      newContext =
        LayoutImplicit
          LayoutFrame
            { layoutFrameIndent = col,
              layoutFrameSemicolons = implicitLayoutSemicolons spec,
              layoutFrameThenElseDepth = implicitLayoutThenElseDepth spec
            }
      opensEmpty =
        case implicitLayoutIndentPolicy spec of
          LayoutAllowNondecreasingIndent
            | layoutNondecreasingIndent st -> col < parentIndent
          _ -> col <= parentIndent
   in if opensEmpty
        then
          ( [virtualSymbolToken "{" emptyAnchor, virtualSymbolToken "}" emptyAnchor],
            st {layoutPendingLayout = Nothing},
            False
          )
        else
          ( [openTok],
            st
              { layoutPendingLayout = Nothing,
                layoutContexts = newContext : layoutContexts st
              },
            True
          )

-- | Close the implicit blocks that end before a closing bracket or a layout
-- keyword. The position of a closing bracket is not important. The last result
-- is 'True' if the layout rule must not look at the token again: see
-- 'startsItemOfBlock'.
{-# INLINE closeBeforeToken #-}
closeBeforeToken :: LayoutState -> LexToken -> ([LexToken], LayoutState, Bool)
closeBeforeToken st tok =
  case lexTokenKind tok of
    kind
      | closesImplicitBeforeDelimiter kind ->
          case flushPendingImplicitLayout st anchor of
            (pendingInserted, st0) ->
              case closeImplicitLayouts anchor (\_ _ -> True) (layoutContexts st0) of
                (inserted, ctxs') ->
                  ( pendingInserted <> inserted,
                    st0 {layoutContexts = ctxs'},
                    isBOL st tok && startsItemOfBlock (tokenStartCol tok) (layoutContexts st0)
                  )
      | closesImplicitBeforeLayoutKeyword kind ->
          closeBeforeLayoutKeyword
    _ -> ([], st, False)
  where
    anchor = closeAnchor st tok

    closeBeforeLayoutKeyword =
      let !col = tokenStartCol tok
       in case flushPendingImplicitLayout st anchor of
            (pendingInserted, st0) ->
              case closeImplicitLayouts anchor (shouldClose col) (layoutContexts st0) of
                (inserted, ctxs') -> (pendingInserted <> inserted, st0 {layoutContexts = ctxs'}, False)

    -- In the middle of a line, only a @COLUMN@ pragma can make the column
    -- small. The layout rule does not look at the token there.
    shouldClose col indent kind =
      isBOL st tok && (col < indent || (col == indent && closesSameColumnLayout kind))

    closesSameColumnLayout kind =
      case (lexTokenKind tok, kind) of
        (TkKeywordThen, LayoutFrame {layoutFrameThenElseDepth = Just nestedIfs}) -> nestedIfs == 0
        (TkKeywordElse, LayoutFrame {layoutFrameThenElseDepth = Just nestedIfs}) -> nestedIfs == 0
        (TkKeywordThen, _) -> False
        (TkKeywordElse, _) -> False
        _ -> True

-- | 'True' if a closing bracket is at the indentation of a block that it
-- closes. The layout rule then gives a virtual @;@ in that block, and the
-- parse-error rule closes the block. The layout rule applies one time to each
-- line, thus it does not compare the bracket with the outer blocks. This is
-- important only if an outer block has the same indentation, which
-- @NondecreasingIndentation@ permits.
startsItemOfBlock :: Int -> [LayoutContext] -> Bool
startsItemOfBlock col contexts =
  case contexts of
    LayoutImplicit frame : rest -> col == layoutFrameIndent frame || startsItemOfBlock col rest
    _ -> False

flushPendingImplicitLayout :: LayoutState -> SourceSpan -> ([LexToken], LayoutState)
flushPendingImplicitLayout st anchor =
  case layoutPendingLayout st of
    Just (PendingImplicitLayout _) ->
      ( [virtualSymbolToken "{" anchor, virtualSymbolToken "}" anchor],
        st {layoutPendingLayout = Nothing}
      )
    _ -> ([], st)

flushPendingCaseLayoutAtEOF :: LayoutState -> SourceSpan -> ([LexToken], LayoutState)
flushPendingCaseLayoutAtEOF st anchor =
  case layoutPendingLayout st of
    Just (PendingImplicitLayout spec)
      | implicitLayoutFlushEmptyAtEOF spec ->
          ( [virtualSymbolToken "{" anchor, virtualSymbolToken "}" anchor],
            st {layoutPendingLayout = Nothing}
          )
    Just PendingMaybeLambdaCases ->
      ( [virtualSymbolToken "{" anchor, virtualSymbolToken "}" anchor],
        st {layoutPendingLayout = Nothing}
      )
    _ -> ([], st)

{-# INLINE bolLayout #-}
bolLayout :: LayoutState -> LexToken -> ([LexToken], LayoutState)
bolLayout st tok
  | not (isBOL st tok) = ([], st)
  | otherwise =
      case closeOffsideLayouts semiAnchor tok (layoutContexts st) of
        (inserted, contexts') ->
          let eqSemi =
                case currentLayoutIndentMaybe contexts' of
                  Just indent
                    | col == indent,
                      currentLayoutAllowsSemicolon contexts',
                      lexTokenKind tok /= TkKeywordWhere ->
                        [offsideToken ";" semiAnchor tok contexts']
                  _ -> []
           in (inserted <> eqSemi, st {layoutContexts = contexts'})
  where
    !col = tokenStartCol tok
    semiAnchor = closeAnchor st tok

-- | The span of a virtual @}@, @;@ or empty @{@ that the layout algorithm
-- inserts before a token: the span of the previous source token. Thus the
-- span of a block ends at its last token, and not at the token after the
-- block. Before the first source token, the span is that of the token.
closeAnchor :: LayoutState -> LexToken -> SourceSpan
closeAnchor st tok = fromMaybe (lexTokenSpan tok) (layoutPrevTokenEndSpan st)
{-# INLINE closeAnchor #-}

currentLayoutAllowsSemicolon :: [LayoutContext] -> Bool
currentLayoutAllowsSemicolon contexts =
  case currentLayoutFrame contexts of
    Just LayoutFrame {layoutFrameSemicolons = LayoutSuppressSemicolons} -> False
    Just _ -> True
    Nothing -> False

-- | A virtual token that the layout rule inserts before a token at the start
-- of a line.
--
-- In a bracket, the virtual token is usually an error, and the error is at the
-- token after it, as in GHC. Thus the virtual token then has the span and the
-- text of that token. Outside a bracket, it has the given span: see
-- 'closeAnchor'.
offsideToken :: Text -> SourceSpan -> LexToken -> [LayoutContext] -> LexToken
offsideToken sym anchor tok contexts =
  case contexts of
    LayoutDelimiter _ : _ -> (virtualSymbolToken sym (lexTokenSpan tok)) {lexTokenText = lexTokenText tok}
    _ -> virtualSymbolToken sym anchor

-- | Close each block whose indentation is more than the column of a token at
-- the start of a line.
--
-- If the block is around an open bracket, the virtual @}@ comes in the
-- bracket. No parser accepts it there, thus it gives a parse error, as in GHC.
-- The brackets in the block then have no close, and they go from the stack.
closeOffsideLayouts :: SourceSpan -> LexToken -> [LayoutContext] -> ([LexToken], [LayoutContext])
closeOffsideLayouts anchor tok = go []
  where
    go acc contexts =
      case currentLayoutFrame contexts of
        Just frame
          | tokenStartCol tok < layoutFrameIndent frame ->
              go (offsideToken "}" anchor tok contexts : acc) (popToImplicit contexts)
        _ -> (reverse acc, contexts)

    popToImplicit contexts =
      case contexts of
        LayoutDelimiter _ : rest -> popToImplicit rest
        _ : rest -> rest
        [] -> []

closeImplicitLayouts :: SourceSpan -> (Int -> LayoutFrame -> Bool) -> [LayoutContext] -> ([LexToken], [LayoutContext])
closeImplicitLayouts anchor shouldClose = go []
  where
    closeTok = virtualSymbolToken "}" anchor

    go acc contexts =
      case contexts of
        LayoutImplicit frame : rest
          | shouldClose (layoutFrameIndent frame) frame -> go (closeTok : acc) rest
        _ -> (reverse acc, contexts)

closeAllImplicit :: [LayoutContext] -> SourceSpan -> [LexToken]
closeAllImplicit contexts anchor =
  [virtualSymbolToken "}" anchor | ctx <- contexts, isImplicitLayoutContext ctx]

{-# INLINE stepTokenContext #-}
stepTokenContext :: LayoutState -> LexToken -> LayoutState
stepTokenContext st tok =
  case lexTokenKind tok of
    TkKeywordDo
      | layoutPrevTokenKind st == Just TkKeywordThen
          || layoutPrevTokenKind st == Just TkKeywordElse ->
          st {layoutPendingLayout = Just (PendingImplicitLayout thenElseDoLayout)}
      | otherwise -> st {layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    TkKeywordMdo -> st {layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    TkQualifiedDo {}
      | layoutPrevTokenKind st == Just TkKeywordThen
          || layoutPrevTokenKind st == Just TkKeywordElse ->
          st {layoutPendingLayout = Just (PendingImplicitLayout thenElseDoLayout)}
      | otherwise -> st {layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    TkQualifiedMdo {} -> st {layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    TkKeywordOf -> st {layoutPendingLayout = Just (PendingImplicitLayout caseAlternativeLayout)}
    TkKeywordCase
      | layoutPrevTokenKind st == Just TkReservedBackslash ->
          st {layoutPendingLayout = Just (PendingImplicitLayout caseAlternativeLayout)}
      | otherwise -> st
    TkVarId "cases"
      | layoutLambdaCase st && layoutPrevTokenKind st == Just TkReservedBackslash ->
          st {layoutPendingLayout = Just PendingMaybeLambdaCases}
      | otherwise -> st
    TkKeywordLet -> st {layoutPendingLayout = Just (PendingImplicitLayout strictLayout)}
    TkKeywordRec -> st {layoutPendingLayout = Just (PendingImplicitLayout ordinaryLayout)}
    TkKeywordWhere -> st {layoutPendingLayout = Just (PendingImplicitLayout strictLayout)}
    TkKeywordElse -> decrementAfterThenElseClassicIfDepth st
    TkKeywordIf -> st {layoutPendingLayout = Just PendingMaybeMultiWayIf}
    TkTHDeclQuoteOpen ->
      st
        { layoutContexts = pushDelimiter (layoutContexts st),
          layoutPendingLayout = Just (PendingImplicitLayout strictLayout)
        }
    kind
      | opensDelimiter kind ->
          st {layoutContexts = pushDelimiter (layoutContexts st)}
    kind
      | closesDelimiter kind ->
          st {layoutContexts = popToDelimiter (layoutContexts st)}
    TkSpecialLBrace -> st {layoutContexts = LayoutExplicit : layoutContexts st}
    TkSpecialRBrace -> st {layoutContexts = popOneContext (layoutContexts st)}
    _ -> st

mapAfterThenElse :: (Int -> Int) -> [LayoutContext] -> [LayoutContext]
mapAfterThenElse f = go
  where
    go contexts =
      case contexts of
        LayoutImplicit frame@LayoutFrame {layoutFrameThenElseDepth = Just nestedIfs} : rest ->
          LayoutImplicit frame {layoutFrameThenElseDepth = Just (f nestedIfs)} : rest
        ctx : rest -> ctx : go rest
        [] -> []

noteClassicIfInAfterThenElse :: LayoutState -> LayoutState
noteClassicIfInAfterThenElse st = st {layoutContexts = mapAfterThenElse (+ 1) (layoutContexts st)}

decrementAfterThenElseClassicIfDepth :: LayoutState -> LayoutState
decrementAfterThenElseClassicIfDepth st = st {layoutContexts = mapAfterThenElse (max 0 . subtract 1) (layoutContexts st)}

pushDelimiter :: [LayoutContext] -> [LayoutContext]
pushDelimiter contexts = LayoutDelimiter (currentLayoutFrame contexts) : contexts

popToDelimiter :: [LayoutContext] -> [LayoutContext]
popToDelimiter contexts =
  case contexts of
    LayoutDelimiter _ : rest -> rest
    _ : rest -> popToDelimiter rest
    [] -> []

popOneContext :: [LayoutContext] -> [LayoutContext]
popOneContext contexts =
  case contexts of
    _ : rest -> rest
    [] -> []

currentLayoutIndent :: [LayoutContext] -> Int
currentLayoutIndent contexts = fromMaybe 0 (currentLayoutIndentMaybe contexts)

currentLayoutIndentMaybe :: [LayoutContext] -> Maybe Int
currentLayoutIndentMaybe contexts = layoutFrameIndent <$> currentLayoutFrame contexts

-- | The block that the layout rule compares a new line with. The block can be
-- around an open bracket.
currentLayoutFrame :: [LayoutContext] -> Maybe LayoutFrame
currentLayoutFrame contexts =
  case contexts of
    LayoutImplicit frame : _ -> Just frame
    LayoutDelimiter frame : _ -> frame
    _ -> Nothing

isImplicitLayoutContext :: LayoutContext -> Bool
isImplicitLayoutContext ctx =
  case ctx of
    LayoutImplicit _ -> True
    LayoutExplicit -> False
    LayoutDelimiter _ -> False

-- | Tokens that open a delimiter context (parens, brackets, TH quotes,
-- unboxed parens).  These push 'LayoutDelimiter'. The closing token then closes
-- only the implicit blocks in the bracket.
--
-- Note: 'TkTHDeclQuoteOpen' is intentionally absent here because it is handled
-- explicitly in 'stepTokenContext', where it both pushes 'LayoutDelimiter' and
-- sets up a pending implicit layout for the declaration splice body.
opensDelimiter :: LexTokenKind -> Bool
opensDelimiter kind =
  case kind of
    TkSpecialLParen -> True
    TkSpecialLBracket -> True
    TkTHExpQuoteOpen -> True
    TkTHTypedQuoteOpen -> True
    TkTHTypeQuoteOpen -> True
    TkTHPatQuoteOpen -> True
    TkSpecialUnboxedLParen -> True
    _ -> False

-- | Tokens that close a delimiter context (parens, brackets, TH quotes,
-- unboxed parens).  These pop the context stack back to the matching
-- 'LayoutDelimiter' via 'popToDelimiter' in 'stepTokenContext'.
--
-- Related: 'closesImplicitBeforeDelimiter' determines which closing tokens
-- also force all intervening implicit layouts to emit virtual @}@ tokens
-- before the delimiter is popped.  'TkSpecialRBrace' is present there (but
-- absent here) because it closes 'LayoutExplicit', not 'LayoutDelimiter'.
closesDelimiter :: LexTokenKind -> Bool
closesDelimiter kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    TkTHExpQuoteClose -> True
    TkTHTypedQuoteClose -> True
    _ -> False

-- | Tokens before which all intervening implicit layouts must be closed
-- (emitting virtual @}@ tokens).  See 'closesDelimiter' for the relationship
-- between these two predicates.
closesImplicitBeforeDelimiter :: LexTokenKind -> Bool
closesImplicitBeforeDelimiter kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    TkTHExpQuoteClose -> True
    TkTHTypedQuoteClose -> True
    TkSpecialRBrace -> True
    _ -> False

-- | Reserved words that cannot start an item in the currently open layout list.
-- At the same column as that layout they trigger the report's parse-error rule:
-- inserting @}@ makes the keyword legal where inserting @;@ would not.
closesImplicitBeforeLayoutKeyword :: LexTokenKind -> Bool
closesImplicitBeforeLayoutKeyword kind =
  case kind of
    TkKeywordWhere -> True
    TkKeywordIn -> True
    TkKeywordThen -> True
    TkKeywordElse -> True
    _ -> False

isBOL :: LayoutState -> LexToken -> Bool
isBOL _ = lexTokenAtLineStart

layoutTransition :: LayoutState -> LexToken -> ([LexToken], LayoutState)
layoutTransition st tok =
  case lexTokenKind tok of
    TkLineComment -> ([tok], st)
    TkBlockComment -> ([tok], st)
    TkEOF ->
      let !eofAnchor = fromMaybe (lexTokenSpan tok) (layoutPrevTokenEndSpan st)
       in case finalizeModuleLayoutAtEOF st eofAnchor of
            (moduleInserted, stAfterModule) ->
              case flushPendingCaseLayoutAtEOF stAfterModule eofAnchor of
                (pendingInserted, stAfterPending) ->
                  ( moduleInserted <> pendingInserted <> closeAllImplicit (layoutContexts stAfterPending) eofAnchor <> [tok],
                    stAfterPending {layoutContexts = [], layoutBuffer = []}
                  )
    _ ->
      -- Every intermediate result is matched with 'case' rather than a lazy
      -- tuple pattern.  A lazy pattern binding here would allocate the pair
      -- plus a selector thunk per component, on every token of every file;
      -- matching strictly lets GHC unbox the pairs away entirely.
      case closeBeforeToken (noteModuleLayoutBeforeToken st tok) tok of
        (preInserted, stBeforePending, passedBOL) ->
          case openPendingLayout stBeforePending tok of
            (pendingInserted, stAfterPending, skipBOL) ->
              case (if skipBOL || passedBOL then ([], stAfterPending) else bolLayout stAfterPending tok) of
                (bolInserted, stAfterBOL) ->
                  let !stAfterToken = noteModuleLayoutAfterToken (stepTokenContext stAfterBOL tok) tok
                      newEndSpan =
                        if lexTokenOrigin tok == FromSource
                          then Just (lexTokenSpan tok)
                          else layoutPrevTokenEndSpan stAfterToken
                      !stNext =
                        stAfterToken
                          { layoutPrevTokenKind = Just (lexTokenKind tok),
                            layoutPrevTokenEndSpan = newEndSpan,
                            layoutBuffer = []
                          }
                   in (prependInserted preInserted pendingInserted bolInserted tok, stNext)
{-# INLINE layoutTransition #-}

-- | The emitted token list for one ordinary token: the virtual tokens the
-- transition inserted, in order, followed by the token itself.
--
-- The overwhelmingly common case is that no virtual token was inserted at all,
-- and spelling that case out avoids building three @(++)@ thunks per token.
prependInserted :: [LexToken] -> [LexToken] -> [LexToken] -> LexToken -> [LexToken]
prependInserted preInserted pendingInserted bolInserted tok =
  case (preInserted, pendingInserted, bolInserted) of
    ([], [], []) -> [tok]
    _ -> preInserted <> (pendingInserted <> (bolInserted <> [tok]))
{-# INLINE prependInserted #-}

-- | Close the innermost implicit layout context for the parse-error rule.
-- The first argument is the span of the last token that the parser took.
-- The virtual @}@ gets this span. Thus the span of the block ends at its last
-- token. The layout state can know a later token: the token stream looks at
-- the next token before the parser asks for it.
closeImplicitLayoutContext :: Maybe SourceSpan -> LayoutState -> Maybe LayoutState
closeImplicitLayoutContext prevSpan st =
  case (layoutContexts st, prevSpan <|> layoutPrevTokenEndSpan st) of
    -- Only a source token opens an implicit context, so an open context always
    -- has a preceding source token to anchor the virtual brace to.
    (LayoutImplicit _ : rest, Just anchor) ->
      Just
        st
          { layoutContexts = rest,
            layoutBuffer = virtualSymbolToken "}" anchor : layoutBuffer st
          }
    _ -> Nothing
