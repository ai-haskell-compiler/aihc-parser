{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Type
-- Description : Types for the flatparse parser
--
-- This module is a port of "Aihc.Parser.Internal.Type" and of the context
-- parsers of "Aihc.Parser.Internal.Common". Each parser has the name of
-- the megaparsec parser that it copies, and it makes the same AST with the
-- same spans.
--
-- The megaparsec parser has two parser families: one for types and one for
-- type signatures. The two families differ only in the context parser, thus
-- this module has one infix parser and one application parser.
module Aihc.Parser.Internal.Flat.Type
  ( typeParser,
    typeSignatureParser,
    typeAtomParser,
    typeAppParser,
    typeInfixParser,
    arrowKindParser,
    forallTelescopeParser,
    contextItemsParserWith,
    typeInfixOperatorParser,
    tyVarNameParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import {-# SOURCE #-} Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Tokens (lexTokenKind, lexTokenSpan, lexTokenText)
import Aihc.Parser.Internal.Testing (LexTokenKind (..))
import Aihc.Parser.Syntax
import Data.Char (isLower)
import Data.Text (Text)
import Data.Text qualified as T

-- | 'Aihc.Parser.Internal.Type.typeParser'.
typeParser :: P Type
typeParser = forallTypeParser <|> contextOrKindSigTypeParser

-- | 'Aihc.Parser.Internal.Type.typeSignatureParser'.
typeSignatureParser :: P Type
typeSignatureParser = forallSignatureTypeParser <|> contextOrFunSignatureTypeParser

-- | 'Aihc.Parser.Internal.Type.kindSigTypeParser'.
kindSigTypeParser :: P Type
kindSigTypeParser = do
  base <- typeFunParser
  mKind <- optionalTokThen TkReservedDoubleColon typeSignatureParser
  pure (maybe base (TKindSig base) mKind)

-- | 'Aihc.Parser.Internal.Type.forallSignatureTypeParser'.
forallSignatureTypeParser :: P Type
forallSignatureTypeParser = withSpanAnn TSourceSpan $ do
  telescope <- forallTelescopeParser
  attachForallBody telescope <$> typeSignatureParser

-- | 'Aihc.Parser.Internal.Type.contextOrFunSignatureTypeParser'.
contextOrFunSignatureTypeParser :: P Type
contextOrFunSignatureTypeParser = do
  isContextType <- startsWithContextType
  if isContextType then contextSignatureTypeParser else typeFunParser

-- | 'Aihc.Parser.Internal.Type.contextSignatureTypeParser'.
contextSignatureTypeParser :: P Type
contextSignatureTypeParser = do
  constraints <- contextItemsParserWith typeSignatureParser (typeAtomParser >>= rejectBareTypeImplicitParam)
  expectedTok TkReservedDoubleArrow
  TContext constraints <$> typeSignatureParser

-- | 'Aihc.Parser.Internal.Type.contextOrKindSigTypeParser'.
contextOrKindSigTypeParser :: P Type
contextOrKindSigTypeParser = do
  isContextType <- startsWithContextType
  if isContextType then contextTypeParser else kindSigTypeParser

-- | 'Aihc.Parser.Internal.Type.forallTypeParser'.
forallTypeParser :: P Type
forallTypeParser = withSpanAnn TSourceSpan $ do
  telescope <- forallTelescopeParser
  attachForallBody telescope <$> typeParser

attachForallBody :: ForallTelescope -> Type -> Type
attachForallBody telescope body =
  case body of
    TSourceSpan ann (TKindSig ty kind) -> TSourceSpan ann (TKindSig (TForall telescope ty) kind)
    TKindSig ty kind -> TKindSig (TForall telescope ty) kind
    _ -> TForall telescope body

-- | 'Aihc.Parser.Internal.Type.forallTelescopeParser'.
forallTelescopeParser :: P ForallTelescope
forallTelescopeParser = do
  expectedTok TkKeywordForall
  binders <- some forallBinderParser
  visibility <-
    (ForallInvisible <$ expectedTok (TkVarSym "."))
      <|> (ForallVisible <$ expectedTok TkReservedRightArrow)
  pure (ForallTelescope visibility binders)

-- | 'Aihc.Parser.Internal.Type.forallBinderParser'.
forallBinderParser :: P TyVarBinder
forallBinderParser =
  withSpan $
    inferredBinder <|> specifiedKindedBinder <|> plainBinder
  where
    inferredBinder = do
      expectedTok TkSpecialLBrace
      delimited $ do
        ident <- tyVarNameParser
        mKind <- optionalTokThen TkReservedDoubleColon typeParser
        expectedTok TkSpecialRBrace
        pure (\span' -> TyVarBinder span' ident mKind TyVarBInferred TyVarBVisible)
    specifiedKindedBinder = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- tyVarNameParser
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) TyVarBSpecified TyVarBVisible)
    plainBinder = do
      ident <- tyVarNameParser
      pure (\span' -> TyVarBinder span' ident Nothing TyVarBSpecified TyVarBVisible)

-- | 'Aihc.Parser.Internal.Common.tyVarNameParser'.
tyVarNameParser :: P Text
tyVarNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just ident
      TkQVarId modName ident -> Just (modName <> "." <> ident)
      TkKeywordUnderscore -> Just "_"
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Type.contextTypeParser'.
contextTypeParser :: P Type
contextTypeParser = do
  constraints <- contextItemsParserWith typeParser typeAtomParser
  expectedTok TkReservedDoubleArrow
  rhs <- typeParser
  pure $
    case rhs of
      TSourceSpan ann (TKindSig ty kind) -> TSourceSpan ann (TKindSig (TContext constraints ty) kind)
      TKindSig ty kind -> TKindSig (TContext constraints ty) kind
      _ -> TContext constraints rhs

-- | 'Aihc.Parser.Internal.Type.typeFunParser'. It is also
-- 'Aihc.Parser.Internal.Type.typeFunSignatureParser': the two parsers are
-- the same.
typeFunParser :: P Type
typeFunParser = do
  lhs <- typeInfixParser
  mArrow <- optional arrowKindParser
  case mArrow of
    Nothing -> pure lhs
    Just arrowKind -> TFun arrowKind lhs <$> typeSignatureParser

-- | 'Aihc.Parser.Internal.Type.arrowKindParser'.
arrowKindParser :: P ArrowKind
arrowKindParser = do
  linearEnabled <- isExtensionEnabled LinearTypes
  (ArrowUnrestricted <$ expectedTok TkReservedRightArrow)
    <|> (if linearEnabled then linearArrowKindParser else failHere)

linearArrowKindParser :: P ArrowKind
linearArrowKindParser =
  (ArrowLinear <$ expectedTok TkLinearArrow)
    <|> try multiplicityAnnotatedArrowParser

-- | 'Aihc.Parser.Internal.Type.multiplicityAnnotatedArrowParser'.
multiplicityAnnotatedArrowParser :: P ArrowKind
multiplicityAnnotatedArrowParser = do
  expectedTok TkPrefixPercent
  mult <- typeAtomParser
  expectedTok TkReservedRightArrow
  pure $
    case peelTypeSourceSpan mult of
      TTypeLit (TypeLitInteger 1 _) -> ArrowLinear
      _ -> ArrowExplicit mult

-- | 'Aihc.Parser.Internal.Type.typeInfixParser'. It is also
-- 'Aihc.Parser.Internal.Type.typeSignatureInfixParser'.
typeInfixParser :: P Type
typeInfixParser = do
  lhs <- typeAppParser
  rest <- many ((,) <$> typeInfixOperatorParser <*> (typeAppParser >>= rejectBareTypeImplicitParam))
  pure (foldInfixR buildInfixType lhs rest)

buildInfixType :: Type -> ((Name, TypePromotion), Type) -> Type
buildInfixType lhs ((op, promoted), rhs) = TInfix lhs op promoted rhs

-- | 'Aihc.Parser.Internal.Type.typeInfixOperatorParser'.
typeInfixOperatorParser :: P (Name, TypePromotion)
typeInfixOperatorParser =
  try promotedInfixOperatorParser
    <|> try backtickTypeOperatorParser
    <|> unpromotedInfixOperatorParser
  where
    unpromotedInfixOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":", Unpromoted)
          TkVarSym op
            | op /= "." && op /= "!" && op /= "'" ->
                Just (mkNameAt tok Nothing NameVarSym op, Unpromoted)
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op, Unpromoted)
          TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op, Unpromoted)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op, Unpromoted)
          _ -> Nothing

    backtickTypeOperatorParser = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy identifierName
      expectedTok TkSpecialBacktick
      pure (op, Unpromoted)

    promotedInfixOperatorParser = do
      expectedTok (TkVarSym "'") <|> expectedTok TkTHQuoteTick
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":", Promoted)
          TkVarSym sym
            | sym /= "." && sym /= "!" ->
                Just (mkNameAt tok Nothing NameVarSym sym, Promoted)
          TkConSym sym -> Just (mkNameAt tok Nothing NameConSym sym, Promoted)
          TkQVarSym modQual sym -> Just (mkNameAt tok (Just modQual) NameVarSym sym, Promoted)
          TkQConSym modQual sym -> Just (mkNameAt tok (Just modQual) NameConSym sym, Promoted)
          _ -> Nothing

-- | 'Aihc.Parser.Internal.Type.typeAppParser'. It is also
-- 'Aihc.Parser.Internal.Type.typeSignatureAppParser'.
typeAppParser :: P Type
typeAppParser = do
  first <- typeAtomParser
  rest <- many typeAppArgParser
  pure (foldl applyTypeAppArg first rest)

typeAppArgParser :: P (Either Type Type)
typeAppArgParser =
  (Left <$> try invisibleTypeAppParser)
    <|> (Right <$> (typeAtomParser >>= rejectBareTypeImplicitParam))

invisibleTypeAppParser :: P Type
invisibleTypeAppParser = do
  expectedTok TkTypeApp
  typeAtomParser >>= rejectBareTypeImplicitParam

applyTypeAppArg :: Type -> Either Type Type -> Type
applyTypeAppArg fn (Left ty) = TTypeApp fn ty
applyTypeAppArg fn (Right ty) = TApp fn ty

-- | 'Aihc.Parser.Internal.Type.rejectBareTypeImplicitParam'.
rejectBareTypeImplicitParam :: Type -> P Type
rejectBareTypeImplicitParam ty =
  case peelTypeSourceSpan ty of
    TImplicitParam {} -> failHere
    _ -> pure ty

-- | 'Aihc.Parser.Internal.Type.typeAtomParserByToken'.
--
-- 'Aihc.Parser.Internal.Type.typeAtomParserAlternatives' can accept no
-- implicit parameter token. Thus this parser fails for such a token if the
-- extension is off.
typeAtomParser :: P Type
typeAtomParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkInteger {} -> typeLiteralTypeParser
    TkString {} -> typeLiteralTypeParser
    TkChar {} -> typeLiteralTypeParser
    TkQuasiQuote {} -> typeQuasiQuoteParser
    TkTHSplice -> do
      thAny <- thAnyEnabled
      if thAny then thSpliceTypeParser else failHere
    TkImplicitParam {} -> do
      ipEnabled <- isExtensionEnabled ImplicitParams
      if ipEnabled then typeImplicitParamParser else failHere
    TkSpecialLBracket -> typeListParser
    TkSpecialLParen -> try typeParenOperatorParser <|> typeParenOrTupleParser
    TkSpecialUnboxedLParen -> typeParenOrTupleParser
    TkKeywordUnderscore -> typeWildcardParser
    TkVarId {} -> typeIdentifierParser
    TkConId {} -> typeIdentifierParser
    TkQVarId {} -> typeIdentifierParser
    TkQConId {} -> typeIdentifierParser
    _ -> try promotedTypeParser <|> typeStarParser <|> typeIdentifierParser

-- | 'Aihc.Parser.Internal.Type.thSpliceTypeParser'.
thSpliceTypeParser :: P Type
thSpliceTypeParser = withSpanAnn TSourceSpan $ do
  expectedTok TkTHSplice
  TSplice <$> (parenSpliceBody <|> bareSpliceBody)
  where
    parenSpliceBody = withSpanAnn ESourceSpan (EParen <$> parens exprParser)
    bareSpliceBody =
      tokenSatisfy $ \tok ->
        case identifierName tok of
          Just name -> Just (ESourceSpan (lexTokenSpan tok) (EVar name))
          Nothing -> Nothing

-- | 'Aihc.Parser.Internal.Type.typeImplicitParamParser'.
typeImplicitParamParser :: P Type
typeImplicitParamParser = withSpanAnn TSourceSpan $ do
  name <- implicitParamNameParser
  expectedTok TkReservedDoubleColon
  TImplicitParam name <$> typeSignatureParser

implicitParamNameParser :: P Text
implicitParamNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkImplicitParam name -> Just name
      _ -> Nothing

typeWildcardParser :: P Type
typeWildcardParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkKeywordUnderscore -> Just (TSourceSpan (lexTokenSpan tok) TWildcard)
      _ -> Nothing

typeLiteralTypeParser :: P Type
typeLiteralTypeParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkInteger n _ -> Just (TSourceSpan (lexTokenSpan tok) (TTypeLit (TypeLitInteger n (lexTokenText tok))))
      TkString s -> Just (TSourceSpan (lexTokenSpan tok) (TTypeLit (TypeLitSymbol s (lexTokenText tok))))
      TkChar c -> Just (TSourceSpan (lexTokenSpan tok) (TTypeLit (TypeLitChar c (lexTokenText tok))))
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Type.promotedTypeParser'.
promotedTypeParser :: P Type
promotedTypeParser = withSpanAnn TSourceSpan $ do
  expectedTok (TkVarSym "'") <|> expectedTok TkTHQuoteTick
  ty <- typeAtomParser
  maybe failHere pure (markTypePromoted ty)

-- | 'Aihc.Parser.Internal.Type.typeParenOperatorParser'.
typeParenOperatorParser :: P Type
typeParenOperatorParser = withSpanAnn TSourceSpan $ do
  expectedTok TkSpecialLParen
  starIsType <- isExtensionEnabled StarIsType
  unicodeSyntax <- isExtensionEnabled UnicodeSyntax
  op <- delimited $ do
    op <- tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarSym sym | not (isStarTypeSymbol starIsType unicodeSyntax sym) -> Just (mkNameAt tok Nothing NameVarSym sym)
        TkConSym sym | not (isStarTypeSymbol starIsType unicodeSyntax sym) -> Just (mkNameAt tok Nothing NameConSym sym)
        TkQVarSym modQual sym -> Just (mkNameAt tok (Just modQual) NameVarSym sym)
        TkQConSym modQual sym -> Just (mkNameAt tok (Just modQual) NameConSym sym)
        TkReservedRightArrow -> Just (mkNameAt tok Nothing NameVarSym "->")
        TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":")
        _ -> Nothing
    expectedTok TkSpecialRParen
    pure op
  pure $
    case (nameQualifier op, nameType op, nameText op) of
      (Nothing, NameVarSym, "->") -> TBuiltinCon BuiltinArrow Unpromoted
      (Nothing, NameConSym, ":") -> TBuiltinCon BuiltinCons Unpromoted
      _ -> TCon op Unpromoted

typeQuasiQuoteParser :: P Type
typeQuasiQuoteParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkQuasiQuote quoter body -> Just (TSourceSpan (lexTokenSpan tok) (TQuasiQuote quoter body))
      _ -> Nothing

typeIdentifierParser :: P Type
typeIdentifierParser =
  tokenSatisfy $ \tok ->
    case identifierName tok of
      Nothing -> Nothing
      Just name ->
        Just . TSourceSpan (lexTokenSpan tok) $
          case (nameQualifier name, nameType name, T.uncons (nameText name)) of
            (Nothing, NameVarId, Just (c, _))
              | isLower c || c == '_' ->
                  TVar (nameToUnqualified name)
            _ -> TCon name Unpromoted

typeStarParser :: P Type
typeStarParser = do
  starIsType <- isExtensionEnabled StarIsType
  unicodeSyntax <- isExtensionEnabled UnicodeSyntax
  if starIsType
    then tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarSym sym | isStarTypeSymbol starIsType unicodeSyntax sym -> Just (TSourceSpan (lexTokenSpan tok) (TStar (lexTokenText tok)))
        TkConSym sym | isStarTypeSymbol starIsType unicodeSyntax sym -> Just (TSourceSpan (lexTokenSpan tok) (TStar (lexTokenText tok)))
        _ -> Nothing
    else failHere

isStarTypeSymbol :: Bool -> Bool -> Text -> Bool
isStarTypeSymbol starIsType unicodeSyntax sym =
  starIsType && (sym == "*" || (unicodeSyntax && sym == "★"))

-- | 'Aihc.Parser.Internal.Type.typeListParser'.
typeListParser :: P Type
typeListParser = withSpanAnn TSourceSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRBracket
    if closedImmediately
      then pure (TBuiltinCon BuiltinList Unpromoted)
      else do
        elems <- typeParser `sepBy1` expectedTok TkSpecialComma
        expectedTok TkSpecialRBracket
        pure (TList Unpromoted elems)

-- | 'Aihc.Parser.Internal.Type.typeParenOrTupleParser'.
typeParenOrTupleParser :: P Type
typeParenOrTupleParser = withSpanAnn TSourceSpan $ do
  (tupleFlavor, closeTok) <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkSpecialLParen -> Just (Boxed, TkSpecialRParen)
      TkSpecialUnboxedLParen -> Just (Unboxed, TkSpecialUnboxedRParen)
      _ -> Nothing
  delimited $ do
    closedImmediately <- optionalTok closeTok
    if closedImmediately
      then pure (TTuple tupleFlavor Unpromoted [])
      else try (tupleConstructorParser tupleFlavor closeTok) <|> parenthesizedTypeOrTupleParser tupleFlavor closeTok
  where
    tupleConstructorParser tupleFlavor closeTok = do
      expectedTok TkSpecialComma
      moreCommas <- many (expectedTok TkSpecialComma)
      expectedTok closeTok
      let arity = 2 + length moreCommas
      pure (TBuiltinCon (BuiltinTuple tupleFlavor arity) Unpromoted)

    parenthesizedTypeOrTupleParser tupleFlavor closeTok = do
      first <- typeParser
      mKind <- if tupleFlavor == Boxed then optionalTokThen TkReservedDoubleColon typeParser else pure Nothing
      case mKind of
        Just kind -> do
          expectedTok closeTok
          pure (TParen (TKindSig first kind))
        Nothing -> do
          hasComma <- optionalTok TkSpecialComma
          if hasComma
            then do
              second <- typeParser
              more <- many (expectedTok TkSpecialComma *> typeParser)
              expectedTok closeTok
              pure (TTuple tupleFlavor Unpromoted (first : second : more))
            else do
              hasPipe <- if tupleFlavor == Unboxed then optionalTok TkReservedPipe else pure False
              if hasPipe
                then do
                  rest <- typeParser `sepBy1` expectedTok TkReservedPipe
                  expectedTok closeTok
                  pure (TUnboxedSum (first : rest))
                else do
                  expectedTok closeTok
                  case tupleFlavor of
                    Boxed -> pure (TParen first)
                    Unboxed -> pure (TTuple Unboxed Unpromoted [first])

markTypePromoted :: Type -> Maybe Type
markTypePromoted ty =
  case ty of
    TSourceSpan ann sub
      | Just inner <- markTypePromoted sub ->
          Just (TSourceSpan ann inner)
    TCon name _ -> Just (TCon name Promoted)
    TBuiltinCon BuiltinArrow _ -> Nothing
    TBuiltinCon con _ -> Just (TBuiltinCon con Promoted)
    TList _ elems -> Just (TList Promoted elems)
    TTuple tupleFlavor _ elems -> Just (TTuple tupleFlavor Promoted elems)
    TTypeApp fn arg -> TTypeApp <$> markTypePromoted fn <*> pure arg
    _ -> Nothing

-------------------------------------------------------------------------------
-- Contexts

-- | 'Aihc.Parser.Internal.Common.startsWithContextType': a scan for @=>@ at
-- the bracket depth zero.
startsWithContextType :: P Bool
startsWithContextType = go [] <$> scanTokens
  where
    go :: [LexTokenKind] -> [(LexTokenKind, Bool)] -> Bool
    go _ [] = False
    go [] ((kind, hidden) : rest)
      | hidden = False
      | otherwise =
          case kind of
            TkEOF -> False
            TkReservedDoubleArrow -> True
            TkReservedDoubleColon -> False
            TkReservedRightArrow -> False
            TkReservedEquals -> False
            TkSpecialComma -> False
            TkSpecialSemicolon -> False
            TkReservedPipe -> False
            TkSpecialRParen -> False
            TkSpecialUnboxedRParen -> False
            TkSpecialRBracket -> False
            TkSpecialRBrace -> False
            TkTHExpQuoteClose -> False
            TkTHTypedQuoteClose -> False
            TkKeywordThen -> False
            TkKeywordElse -> False
            TkKeywordOf -> False
            TkKeywordIn -> False
            TkKeywordInstance -> False
            TkKeywordWhere -> False
            TkKeywordDeriving -> False
            TkKeywordClass -> False
            TkKeywordData -> False
            TkKeywordNewtype -> False
            _ -> maybe (go [] rest) (\close -> go [close] rest) (bracketCloser kind)
    go stack@(expectedClose : outer) ((kind, _) : rest)
      | kind == TkEOF = False
      | kind == expectedClose = go outer rest
      | otherwise = maybe (go stack rest) (\close -> go (close : stack) rest) (bracketCloser kind)

    bracketCloser kind =
      case kind of
        TkSpecialLParen -> Just TkSpecialRParen
        TkSpecialUnboxedLParen -> Just TkSpecialUnboxedRParen
        TkSpecialLBracket -> Just TkSpecialRBracket
        TkTHExpQuoteOpen -> Just TkTHExpQuoteClose
        TkTHTypedQuoteOpen -> Just TkTHTypedQuoteClose
        TkTHDeclQuoteOpen -> Just TkTHExpQuoteClose
        TkTHTypeQuoteOpen -> Just TkTHExpQuoteClose
        TkTHPatQuoteOpen -> Just TkTHExpQuoteClose
        TkSpecialLBrace -> Just TkSpecialRBrace
        _ -> Nothing

-- | The bracket depth change of a token in the scans of the context
-- parsers. They count only parentheses and brackets.
depthChange :: LexTokenKind -> Int
depthChange kind =
  case kind of
    TkSpecialLParen -> 1
    TkSpecialUnboxedLParen -> 1
    TkSpecialLBracket -> 1
    _ -> 0

isDepthCloser :: LexTokenKind -> Bool
isDepthCloser kind =
  case kind of
    TkSpecialRParen -> True
    TkSpecialUnboxedRParen -> True
    TkSpecialRBracket -> True
    _ -> False

-- | 'Aihc.Parser.Internal.Common.contextItemsParserWith'.
contextItemsParserWith :: P Type -> P Type -> P [Type]
contextItemsParserWith itemTypeParser atomParser =
  try parenthesizedContextItemsParser <|> fmap pure (contextItemParserWith itemTypeParser atomParser)
  where
    parenthesizedContextItemsParser = withSpanAnn annotateSingleItem $ do
      items <- parens (listContextItemParser `sepEndBy` expectedTok TkSpecialComma)
      guardNotFollowedBy constraintInfixOpStart
      case items of
        [] -> failHere
        [item] -> pure [TParen item]
        _ -> pure items

    annotateSingleItem sp items =
      case items of
        [item] -> [TSourceSpan sp item]
        _ -> items

    listContextItemParser =
      try quantifiedContextItemParser <|> contextItemParserWith itemTypeParser atomParser

    quantifiedContextItemParser = do
      starts <- startsQuantifiedConstraint
      guardP starts
      itemTypeParser

    constraintInfixOpStart kind =
      case kind of
        TkVarSym op -> op /= "." && op /= "!"
        TkConSym _ -> True
        TkQVarSym _ _ -> True
        TkQConSym _ _ -> True
        TkSpecialBacktick -> True
        _ -> False

-- | The scan of 'contextItemsParserWith' for a @forall@ or a @=>@ of the
-- list item.
startsQuantifiedConstraint :: P Bool
startsQuantifiedConstraint = go (0 :: Int) <$> scanTokens
  where
    go _ [] = False
    go depth ((kind, hidden) : rest)
      | depth == 0 && hidden = False
      | otherwise =
          case kind of
            TkEOF -> False
            TkKeywordForall | depth == 0 -> True
            TkReservedDoubleArrow | depth == 0 -> True
            TkSpecialComma | depth == 0 -> False
            TkSpecialSemicolon -> False
            TkReservedEquals -> False
            TkReservedPipe -> False
            TkKeywordWhere -> False
            _
              | isDepthCloser kind -> depth > 0 && go (depth - 1) rest
              | otherwise -> go (depth + depthChange kind) rest

-- | Fail if the next token satisfies the test. The layout rule can hide the
-- next token.
guardNotFollowedBy :: (LexTokenKind -> Bool) -> P ()
guardNotFollowedBy test = do
  next <- peekTokenKind
  guardP (not (maybe False test next))

-- | 'Aihc.Parser.Internal.Common.contextItemParserWith'.
contextItemParserWith :: P Type -> P Type -> P Type
contextItemParserWith itemTypeParser atomParser =
  withSpanAnn TSourceSpan $
    try parenthesizedContextItemParser <|> try kindSigContextItemParser <|> bareContextItemParser
  where
    bareContextItemParser =
      implicitParamItem
        <|> (TWildcard <$ expectedTok TkKeywordUnderscore)
        <|> constraintTypeParser

    implicitParamItem = do
      name <- implicitParamNameParser
      expectedTok TkReservedDoubleColon
      TImplicitParam name <$> itemTypeParser

    parenthesizedContextItemParser = do
      item <- parens (contextItemParserWith itemTypeParser atomParser)
      followed <- optional (try (lookAhead constraintTypeInfixOperatorParser))
      guardP (null followed)
      pure (TParen item)

    kindSigContextItemParser = do
      found <- hasKindSignatureAtTopLevel
      guardP found
      ty <- constraintTypeAppParser
      expectedTok TkReservedDoubleColon
      TKindSig ty <$> kindTypeParser

    constraintTypeParser = do
      first <- constraintTypeAppParser
      rest <- many ((,) <$> constraintTypeInfixOperatorParser <*> constraintTypeAppParser)
      pure (foldInfixR buildInfixType first rest)

    constraintTypeAppParser = do
      first <- atomParser
      rest <- many constraintTypeAppArgParser
      pure (foldl applyTypeAppArg first rest)

    constraintTypeAppArgParser =
      (Left <$> try (expectedTok TkTypeApp *> (atomParser >>= rejectBareTypeImplicitParam)))
        <|> (Right <$> (atomParser >>= rejectBareTypeImplicitParam))

    kindTypeParser = do
      first <- constraintTypeAppParser
      rest <- many ((,) <$> constraintTypeInfixOperatorParser <*> constraintTypeAppParser)
      let baseType = foldInfixR buildInfixType first rest
      mRhs <- optionalTokThen TkReservedRightArrow kindTypeParser
      pure (maybe baseType (TFun ArrowUnrestricted baseType) mRhs)

    constraintTypeInfixOperatorParser =
      try promotedConsParser <|> try backtickConstraintOperatorParser <|> unpromotedInfixOperatorParser

    backtickConstraintOperatorParser = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId name -> Just (mkNameAt tok Nothing NameVarId name)
          TkConId name -> Just (mkNameAt tok Nothing NameConId name)
          _ -> Nothing
      expectedTok TkSpecialBacktick
      pure (op, Unpromoted)

    unpromotedInfixOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op
            | op /= "." && op /= "!" ->
                Just (mkNameAt tok Nothing NameVarSym op, Unpromoted)
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op, Unpromoted)
          TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op, Unpromoted)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op, Unpromoted)
          _ -> Nothing

    promotedConsParser =
      withSpanAnn (\span' () -> (Name Nothing NameConSym ":" span', Promoted)) $
        expectedTok (TkVarSym "'") *> expectedTok TkReservedColon

-- | The scan of 'contextItemParserWith' for a @::@ at the bracket depth
-- zero.
hasKindSignatureAtTopLevel :: P Bool
hasKindSignatureAtTopLevel = go (0 :: Int) <$> scanTokens
  where
    go _ [] = False
    go depth ((kind, hidden) : rest)
      | depth == 0 && hidden = False
      | otherwise =
          case kind of
            TkEOF -> False
            TkReservedDoubleColon | depth == 0 -> True
            TkReservedRightArrow | depth == 0 -> False
            TkReservedDoubleArrow | depth == 0 -> False
            TkSpecialComma | depth == 0 -> False
            TkSpecialSemicolon -> False
            TkReservedEquals -> False
            TkReservedPipe -> False
            TkReservedLeftArrow -> False
            TkKeywordWhere -> False
            TkKeywordDeriving -> False
            TkKeywordInstance -> False
            TkKeywordClass -> False
            TkKeywordData -> False
            TkKeywordNewtype -> False
            TkKeywordType -> False
            TkKeywordImport -> False
            TkKeywordModule -> False
            TkKeywordLet -> False
            TkKeywordIn -> False
            TkKeywordDo -> False
            TkKeywordOf -> False
            TkKeywordThen -> False
            TkKeywordElse -> False
            _
              | isDepthCloser kind -> depth > 0 && go (depth - 1) rest
              | otherwise -> go (depth + depthChange kind) rest
