{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Pattern
-- Description : Patterns for the flat parser
--
-- This module is a port of "Aihc.Parser.Internal.Pattern". Each parser has
-- the name of the megaparsec parser that it copies, and it makes the same
-- AST with the same spans.
module Aihc.Parser.Internal.Flat.Pattern
  ( patternParser,
    caseAltPatternParser,
    nPlusKOrPatParser,
    patParser,
    apatParser,
    checkPattern,
    binderNameParser,
    identifierUnqualifiedNameParser,
    operatorUnqualifiedNameParser,
    isConLikeName,
    lpatParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import {-# SOURCE #-} Aihc.Parser.Internal.Flat.Expr (atomExprParser, exprParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenSpan, lexTokenText)
import Aihc.Parser.Internal.Flat.Type (tyVarNameParser, typeAtomParser, typeParser)
import Aihc.Parser.Internal.Testing (LexTokenKind (..), checkPatternWith, commaCanFollow)
import Aihc.Parser.Syntax

-- | 'Aihc.Parser.Internal.CheckPattern.checkPattern': convert an expression
-- to a pattern, or fail without consuming a token.
checkPattern :: Expr -> P Pattern
checkPattern expr = do
  nPlusK <- isExtensionEnabled NPlusKPatterns
  either (const failHere) pure (checkPatternWith nPlusK expr)

-- | 'Aihc.Parser.Internal.Pattern.patternParser'.
patternParser :: P Pattern
patternParser = do
  pat <- nPlusKOrPatParser
  mType <- optionalTokThen TkReservedDoubleColon typeParser
  pure (maybe pat (PTypeSig pat) mType)

-- | 'Aihc.Parser.Internal.Pattern.caseAltPatternParser'.
caseAltPatternParser :: P Pattern
caseAltPatternParser = do
  orPatterns <- isExtensionEnabled OrPatterns
  if orPatterns
    then withSpanAnn orPattern $ (,) <$> patternParser <*> many (orPatternSemicolon *> patternParser)
    else patternParser
  where
    orPattern _ (pat, []) = pat
    orPattern sp (first, alts) = PSourceSpan sp (POr (first : alts))

-- | The @;@ between two alternatives of an or-pattern. It can be a virtual
-- token: see 'CtxBracket'.
orPatternSemicolon :: P ()
orPatternSemicolon = layoutSemicolon >>= guardP

-- | 'Aihc.Parser.Internal.Pattern.nPlusKOrPatParser'.
nPlusKOrPatParser :: P Pattern
nPlusKOrPatParser = do
  enabled <- isExtensionEnabled NPlusKPatterns
  isNPlusK <- if enabled then startsNPlusKPattern else pure False
  if isNPlusK
    then do
      lhs <- nPlusKPatternParser
      rest <- many ((,) <$> conOperatorParser <*> lpatParser)
      pure (foldl buildInfixPattern lhs rest)
    else patParser

startsNPlusKPattern :: P Bool
startsNPlusKPattern = do
  tokens <- optional . try . lookAhead $ (,,) <$> anySingle <*> anySingle <*> anySingle
  pure $
    case tokens of
      Just (varTok, plusTok, intTok) ->
        case (lexTokenKind varTok, lexTokenKind plusTok, lexTokenKind intTok) of
          (TkVarId {}, TkVarSym "+", TkInteger _ TInteger) -> True
          _ -> False
      Nothing -> False

nPlusKPatternParser :: P Pattern
nPlusKPatternParser = withSpanAnn PSourceSpan $ do
  name <-
    tokenSatisfy $ \tok ->
      case lexTokenKind tok of
        TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
        _ -> Nothing
  expectedTok (TkVarSym "+")
  PNPlusK name <$> intLiteralParser

-- | 'Aihc.Parser.Internal.Pattern.patParser'.
patParser :: P Pattern
patParser = do
  lhs <- lpatParser
  rest <- many ((,) <$> conOperatorParser <*> lpatParser)
  pure (foldl buildInfixPattern lhs rest)

buildInfixPattern :: Pattern -> (Name, Pattern) -> Pattern
buildInfixPattern lhs (op, rhs) = PInfix lhs op rhs

-- | 'Aihc.Parser.Internal.Pattern.conOperatorParser'.
conOperatorParser :: P Name
conOperatorParser =
  label "constructor operator" $
    symbolicConOp <||> backtickConOp
  where
    symbolicConOp =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          _ -> Nothing
    backtickConOp =
      try $
        expectedTok TkSpecialBacktick *> constructorNameParser <* expectedTok TkSpecialBacktick

constructorNameParser :: P Name
constructorNameParser =
  label "constructor name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
      TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Pattern.lpatParser'.
lpatParser :: P Pattern
lpatParser =
  negativeLiteralPatternParser <||> withSpanAnn applySpan applicationParser
  where
    applicationParser = do
      first <- apatParser
      args <- if isPatternAppHead first then many argParser else pure []
      pure (first, args)

    argParser = (Left <$> typeArgParser) <|> (Right <$> apatParser)

    typeArgParser = try (expectedTok TkTypeApp *> typeAtomParser)

    applySpan _ (first, []) = first
    applySpan sp (first, args) = PSourceSpan sp (foldl buildPatternApp first args)

buildPatternApp :: Pattern -> Either Type Pattern -> Pattern
buildPatternApp lhs arg =
  case peelPatternSourceSpan lhs of
    PCon name typeArgs args -> applyTo (PCon name) typeArgs args
    PBuiltinCon con typeArgs args -> applyTo (PBuiltinCon con) typeArgs args
    _ -> lhs
  where
    applyTo con typeArgs args =
      case arg of
        Left ty -> con (typeArgs <> [ty]) args
        Right pat -> con typeArgs (args <> [pat])

-- | 'Aihc.Parser.Internal.Pattern.apatParser'.
--
-- The parser peeks at the token one time. Only an identifier or an open
-- parenthesis can start an as-pattern, thus the parser tries the
-- as-pattern parser only for these tokens.
apatParser :: P Pattern
apatParser =
  do
    tok <- peekTokenOf "pattern"
    case lexTokenKind tok of
      TkVarId {} -> asApatOr 1 tok
      TkConId {} -> asApatOr 1 tok
      -- An operator in parentheses can be the name.
      TkSpecialLParen -> asApatOr 3 tok
      _ -> nonAsApatParserWithToken tok
  where
    asApatOr atOffset tok = do
      hasAt <- hasReservedAt atOffset
      if hasAt
        then asApatParser <|> nonAsApatParserWithToken tok
        else nonAsApatParserWithToken tok

-- | 'True' if the token at the offset from the next token is @\@@. This
-- ignores the layout rule, thus the caller must also use a parser that does
-- not ignore it.
hasReservedAt :: Int -> P Bool
hasReservedAt offset = do
  kind <- peekRawTokenKindAt offset
  pure $! case kind of
    Just TkReservedAt -> True
    _ -> False

-- | 'Aihc.Parser.Internal.Pattern.asApatParser'.
asApatParser :: P Pattern
asApatParser = withSpanAnn PSourceSpan $ do
  name <- try (binderNameParser <* expectedTok TkReservedAt)
  PAs name <$> apatParser

-- | 'Aihc.Parser.Internal.Pattern.nonAsApatParser'.
--
-- The caller peeked at the token.
nonAsApatParserWithToken :: Token -> P Pattern
nonAsApatParserWithToken tok =
  case lexTokenKind tok of
    TkPrefixBang -> strictPatternParser
    TkPrefixTilde -> irrefutablePatternParser
    TkKeywordUnderscore -> let !r = PSourceSpan (lexTokenSpan tok) PWildcard in r <$ takePeeked tok
    TkInteger {} -> literalPattern
    TkFloat {} -> literalPattern
    TkChar {} -> literalPattern
    TkCharHash {} -> literalPattern
    TkString {} -> literalPattern
    TkStringHash {} -> literalPattern
    TkSpecialLBracket -> listPatternParser
    TkSpecialLParen -> parenOrTuplePatternParser
    TkSpecialUnboxedLParen -> unboxedParenPatternParser
    TkKeywordType -> do
      explicitNamespacesEnabled <- isExtensionEnabled ExplicitNamespaces
      requiredTypeArgumentsEnabled <- isExtensionEnabled RequiredTypeArguments
      if explicitNamespacesEnabled || requiredTypeArgumentsEnabled
        then explicitTypePatternParser
        else varOrConPattern
    TkTypeApp -> do
      typeAbstractionsEnabled <- isExtensionEnabled TypeAbstractions
      if typeAbstractionsEnabled then typeBinderPatternParser else varOrConPattern
    TkQuasiQuote quoter body -> let !r = PSourceSpan (lexTokenSpan tok) (PQuasiQuote quoter body) in r <$ takePeeked tok
    TkTHSplice -> do
      thAny <- thAnyEnabled
      if thAny then thSplicePatternParser else varOrConPattern
    _ -> varOrConPattern
  where
    varOrConPattern = varOrConPatternWithToken tok
    literalPattern =
      case literalFromToken tok of
        Just lit ->
          let ann = lexTokenSpan tok
           in let !r = PSourceSpan ann (PLit (LitSourceSpan ann lit)) in r <$ takePeeked tok
        Nothing -> failHere

-- | 'Aihc.Parser.Internal.Pattern.explicitTypePatternParser'.
explicitTypePatternParser :: P Pattern
explicitTypePatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkKeywordType
  PTypeSyntax TypeSyntaxExplicitNamespace <$> typeParser

-- | 'Aihc.Parser.Internal.Pattern.thSplicePatternParser'.
thSplicePatternParser :: P Pattern
thSplicePatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkTHSplice
  tok <- peekToken
  case lexTokenKind tok of
    TkKeywordType -> failHere
    _ -> PSplice <$> atomExprParser

-- | 'Aihc.Parser.Internal.Pattern.typeBinderPatternParser'.
typeBinderPatternParser :: P Pattern
typeBinderPatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkTypeApp
  PTypeBinder <$> visibleTypeBinderCoreParser

-- | 'Aihc.Parser.Internal.Pattern.visibleTypeBinderCoreParser'.
visibleTypeBinderCoreParser :: P TyVarBinder
visibleTypeBinderCoreParser =
  withSpan $
    ( do
        ident <- tyVarNameParser
        pure (\span' -> TyVarBinder span' ident Nothing TyVarBSpecified TyVarBInvisible)
    )
      <|> ( do
              expectedTok TkSpecialLParen
              delimited $ do
                ident <- tyVarNameParser
                expectedTok TkReservedDoubleColon
                kind <- typeParser
                expectedTok TkSpecialRParen
                pure (\span' -> TyVarBinder span' ident (Just kind) TyVarBSpecified TyVarBInvisible)
          )

strictPatternParser :: P Pattern
strictPatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkPrefixBang
  PStrict <$> apatParser

irrefutablePatternParser :: P Pattern
irrefutablePatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkPrefixTilde
  PIrrefutable <$> apatParser

negativeLiteralPatternParser :: P Pattern
negativeLiteralPatternParser = try $ withSpanAnn PSourceSpan $ do
  expectedTok (TkVarSym "-")
  PNegLit <$> numericLiteralParser

numericLiteralParser :: P Literal
numericLiteralParser = intLiteralParser <|> floatLiteralParser

tokenLiteralParser :: (Token -> Maybe Literal) -> P Literal
tokenLiteralParser matchToken =
  tokenSatisfy $ \tok ->
    LitSourceSpan (lexTokenSpan tok) <$> matchToken tok

literalFromToken :: Token -> Maybe Literal
literalFromToken tok =
  case lexTokenKind tok of
    TkInteger i nt -> Just (LitInt i nt (lexTokenText tok))
    TkFloat x ft -> Just (LitFloat x ft (lexTokenText tok))
    TkChar x -> Just (LitChar x (lexTokenText tok))
    TkCharHash x txt -> Just (LitCharHash x txt)
    TkString x -> Just (LitString x (lexTokenText tok))
    TkStringHash x txt -> Just (LitStringHash x txt)
    _ -> Nothing

intLiteralParser :: P Literal
intLiteralParser =
  tokenLiteralParser $ \tok ->
    case lexTokenKind tok of
      TkInteger i nt -> Just (LitInt i nt (lexTokenText tok))
      _ -> Nothing

floatLiteralParser :: P Literal
floatLiteralParser =
  tokenLiteralParser $ \tok ->
    case lexTokenKind tok of
      TkFloat x ft -> Just (LitFloat x ft (lexTokenText tok))
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Pattern.varOrConPatternParser'.
--
-- The caller peeked at the token.
varOrConPatternWithToken :: Token -> P Pattern
varOrConPatternWithToken tok = do
  start <- tokIndex
  name <- withIdentifierName tok (failExpecting "pattern") pure
  takePeeked tok
  next <- peekTokenKind
  let ann = nameSourceSpan name
  case next of
    Just TkSpecialLBrace
      | isConLikeName name -> do
          (fields, hasWildcard) <- recordPatternBracesParser
          recordSpan <- spanFrom start
          pure (PSourceSpan recordSpan (PRecord name fields hasWildcard))
    _ ->
      pure $
        PSourceSpan ann $
          if isConLikeName name
            then PCon name [] []
            else PVar (nameToUnqualified name)

-- | 'Aihc.Parser.Internal.Pattern.recordPatternFieldListParser' in
-- braces.
recordPatternBracesParser :: P ([RecordField Pattern], Bool)
recordPatternBracesParser = do
  expectedTok TkSpecialLBrace
  braced $ do
    out <- recordFieldsWithWildcardsParser (sepEndBy recordFieldPatternParser (expectedTok TkSpecialComma))
    expectedTok TkSpecialRBrace
    pure out

-- | 'Aihc.Parser.Internal.Pattern.recordFieldPatternParser'.
recordFieldPatternParser :: P (RecordField Pattern)
recordFieldPatternParser = do
  field <- recordFieldNameParser
  hasEquals <- optionalTok TkReservedEquals
  if hasEquals
    then do
      pat <- subpatternWithBareViewParser
      pure (RecordField field pat False)
    else pure (RecordField field (PVar (nameToUnqualified field)) True)

-- | 'Aihc.Parser.Internal.Pattern.listPatternParser'.
listPatternParser :: P Pattern
listPatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    elems <- sepBy subpatternWithBareViewParser (expectedTok TkSpecialComma)
    expectedTok TkSpecialRBracket
    pure (PList elems)

sepBy :: P a -> P sep -> P [a]
sepBy p sep = ((:) <$> p <*> many (sep *> p)) <|> pure []
{-# INLINE sepBy #-}

-- | 'Aihc.Parser.Internal.Pattern.subpatternWithBareViewParser'.
subpatternWithBareViewParser :: P Pattern
subpatternWithBareViewParser = do
  hasArrow <- startsWithViewArrow
  if hasArrow then exprOrViewPatternParser else patternParser
  where
    exprOrViewPatternParser = do
      mResult <- optional . try $ do
        expr <- exprParser
        next <- peekTokenKind
        case next of
          Just TkReservedRightArrow -> pure (Left expr)
          Just TkSpecialComma -> Right <$> checkPattern expr
          Just TkSpecialRBracket -> Right <$> checkPattern expr
          Just TkSpecialRBrace -> Right <$> checkPattern expr
          Just TkSpecialRParen -> Right <$> checkPattern expr
          Just TkSpecialUnboxedRParen -> Right <$> checkPattern expr
          Just TkReservedPipe -> Right <$> checkPattern expr
          Just TkSpecialSemicolon -> Right <$> checkPattern expr
          Just _ -> failHere
          Nothing -> do
            -- A virtual @;@ can also end an alternative of an or-pattern.
            orPatterns <- isExtensionEnabled OrPatterns
            guardP orPatterns
            lookAhead orPatternSemicolon
            Right <$> checkPattern expr
      case mResult of
        Just (Left expr) -> do
          expectedTok TkReservedRightArrow
          PView expr <$> subpatternWithBareViewParser
        Just (Right pat) -> pure pat
        Nothing -> patternParser

-- | 'Aihc.Parser.Internal.Common.startsWithViewArrow'. The scan must give the
-- same result as the scan in "Aihc.Parser.Types", because the two pattern
-- parsers can give different spans.
startsWithViewArrow :: P Bool
startsWithViewArrow = tokenAheadWith step False
  where
    step hasCommas kind =
      case kind of
        TkReservedRightArrow -> Left True
        TkSpecialComma | not hasCommas -> Left False
        _ -> Right (hasCommas || commaCanFollow kind)

-- | 'Aihc.Parser.Internal.Pattern.parenOrTuplePatternParser', for boxed
-- parentheses. 'unboxedParenPatternParser' is for unboxed parentheses.
parenOrTuplePatternParser :: P Pattern
parenOrTuplePatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkSpecialLParen
  content <- delimited $ do
    next <- peekTokenKind
    case next of
      Just TkSpecialRParen -> do
        expectedTok TkSpecialRParen
        pure (Right (PTuple Boxed []))
      Just TkSpecialComma -> do
        commas <- some (expectedTok TkSpecialComma)
        expectedTok TkSpecialRParen
        pure (Right (PBuiltinCon (BuiltinTuple Boxed (length commas + 1)) [] []))
      _ -> tupleOrParenPatternParser
  -- A constructor operator in parentheses can have record braces after the
  -- closing parenthesis. The braces are outside the parentheses, thus the
  -- check is here.
  case content of
    Right pat -> pure pat
    Left (con, inner) -> do
      next <- peekTokenKind
      case next of
        Just TkSpecialLBrace -> do
          (fields, hasWildcard) <- recordPatternBracesParser
          pure (PRecord con fields hasWildcard)
        _ -> pure inner
  where
    parenOrSymConParser isBareOperator inner =
      case peelPatternSourceSpan inner of
        PVar name
          | isBareOperator,
            unqualifiedNameType name == NameVarSym ->
              Right inner
        PCon con [] []
          | isBareOperator,
            nameType con == NameConSym ->
              Left (con, inner)
        _ -> Right (PParen inner)

    tupleOrParenPatternParser = do
      (isBareOp, first) <- parenPatElementParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then do
          (_, second) <- parenPatElementParser
          more <- many (expectedTok TkSpecialComma *> (snd <$> parenPatElementParser))
          expectedTok TkSpecialRParen
          pure (Right (PTuple Boxed (first : second : more)))
        else do
          orAlts <- orPatternAltsParser
          expectedTok TkSpecialRParen
          case orAlts of
            _ : _ -> pure (Right (PParen (POr (first : orAlts))))
            [] -> pure (parenOrSymConParser isBareOp first)

    orPatternAltsParser = do
      orPatterns <- isExtensionEnabled OrPatterns
      if orPatterns
        then many (orPatternSemicolon *> (snd <$> parenPatElementParser))
        else pure []

-- | 'Aihc.Parser.Internal.Pattern.parenOrTuplePatternParser' for @(#@: an
-- unboxed tuple or an unboxed sum.
unboxedParenPatternParser :: P Pattern
unboxedParenPatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    next <- peekTokenKind
    case next of
      Just TkSpecialUnboxedRParen -> do
        expectedTok TkSpecialUnboxedRParen
        pure (PTuple Unboxed [])
      Just TkSpecialComma -> do
        commas <- some (expectedTok TkSpecialComma)
        expectedTok TkSpecialUnboxedRParen
        pure (PBuiltinCon (BuiltinTuple Unboxed (length commas + 1)) [] [])
      Just TkReservedPipe -> do
        expectedTok TkReservedPipe
        leadingBars <- many (expectedTok TkReservedPipe)
        let altIdx = 1 + length leadingBars
        (_, inner) <- parenPatElementParser
        trailingBars <- many (expectedTok TkReservedPipe)
        expectedTok TkSpecialUnboxedRParen
        pure (PUnboxedSum altIdx (altIdx + 1 + length trailingBars) inner)
      _ -> do
        (_, first) <- parenPatElementParser
        hasComma <- optionalTok TkSpecialComma
        if hasComma
          then do
            (_, second) <- parenPatElementParser
            more <- many (expectedTok TkSpecialComma *> (snd <$> parenPatElementParser))
            expectedTok TkSpecialUnboxedRParen
            pure (PTuple Unboxed (first : second : more))
          else do
            hasPipe <- optionalTok TkReservedPipe
            if hasPipe
              then do
                trailingBars <- many (expectedTok TkReservedPipe)
                expectedTok TkSpecialUnboxedRParen
                pure (PUnboxedSum 0 (2 + length trailingBars) first)
              else do
                expectedTok TkSpecialUnboxedRParen
                pure (PTuple Unboxed [first])

-- | The element parser of
-- 'Aihc.Parser.Internal.Pattern.parenOrTuplePatternParser'. The 'Bool' is
-- 'True' if the element is a bare operator, as in @(+)@.
parenPatElementParser :: P (Bool, Pattern)
parenPatElementParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkPrefixBang -> (False,) <$> patternParser
    TkPrefixTilde -> (False,) <$> patternParser
    TkVarSym {} -> operatorOrExprPatternParser
    TkConSym {} -> operatorOrExprPatternParser
    TkQConSym {} -> operatorOrExprPatternParser
    TkReservedColon -> operatorOrExprPatternParser
    TkReservedAt -> operatorOrExprPatternParser
    _ -> do
      isAs <- startsWithAsPattern
      if isAs
        then (False,) <$> patternParser
        else (False,) <$> subpatternWithBareViewParser
  where
    operatorOrExprPatternParser = do
      mNext <- optional . lookAhead . try $ anySingle *> peekToken
      case lexTokenKind <$> mNext of
        Just TkSpecialRParen -> (True,) <$> operatorPatternParser
        Just TkSpecialUnboxedRParen -> (True,) <$> operatorPatternParser
        Just TkSpecialComma -> (True,) <$> operatorPatternParser
        Just TkReservedPipe -> (True,) <$> operatorPatternParser
        Just TkSpecialSemicolon -> (True,) <$> operatorPatternParser
        _ -> (False,) <$> subpatternWithBareViewParser

    operatorPatternParser =
      tokenSatisfy $ \tok ->
        let ann = lexTokenSpan tok
         in case lexTokenKind tok of
              TkVarSym op -> Just (PSourceSpan ann (PVar (mkUnqualifiedNameAt tok NameVarSym op)))
              TkConSym op -> Just (PSourceSpan ann (PCon (mkNameAt tok Nothing NameConSym op) [] []))
              TkQConSym modName op -> Just (PSourceSpan ann (PCon (mkNameAt tok (Just modName) NameConSym op) [] []))
              TkReservedColon -> Just (PSourceSpan ann (PCon (mkNameAt tok Nothing NameConSym ":") [] []))
              TkReservedAt -> Just (PSourceSpan ann (PVar (mkUnqualifiedNameAt tok NameVarSym "@")))
              _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.startsWithAsPattern'.
startsWithAsPattern :: P Bool
startsWithAsPattern = do
  next <- peekTokenKind
  hasAt <- hasReservedAt (if next == Just TkSpecialLParen then 3 else 1)
  if hasAt
    then do
      found <- optional . try . lookAhead $ binderNameParser *> expectedTok TkReservedAt
      pure (found == Just ())
    else pure False

isPatternAppHead :: Pattern -> Bool
isPatternAppHead pat =
  case peelPatternSourceSpan pat of
    PCon {} -> True
    PBuiltinCon {} -> True
    PVar name -> isConLikeNameType (unqualifiedNameType name)
    _ -> False

-------------------------------------------------------------------------------
-- Copies of pure helpers and small parsers from
-- "Aihc.Parser.Internal.Common".

-- | 'Aihc.Parser.Internal.Common.binderNameParser'.
binderNameParser :: P UnqualifiedName
binderNameParser =
  label "name" $
    identifierUnqualifiedNameParser
      <||> (expectedTok TkSpecialLParen *> delimited (operatorUnqualifiedNameParser <* expectedTok TkSpecialRParen))

identifierUnqualifiedNameParser :: P UnqualifiedName
identifierUnqualifiedNameParser =
  label "name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

operatorUnqualifiedNameParser :: P UnqualifiedName
operatorUnqualifiedNameParser =
  label "operator" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
      TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
      TkReservedRightArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "->"
      TkReservedLeftArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "<-"
      TkReservedDoubleArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "=>"
      TkReservedEquals -> Just $! mkUnqualifiedNameAt tok NameVarSym "="
      TkReservedPipe -> Just $! mkUnqualifiedNameAt tok NameVarSym "|"
      TkReservedDotDot -> Just $! mkUnqualifiedNameAt tok NameVarSym ".."
      TkReservedDoubleColon -> Just $! mkUnqualifiedNameAt tok NameVarSym "::"
      TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
      TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
      _ -> Nothing

isConLikeName :: Name -> Bool
isConLikeName = isConLikeNameType . nameType

isConLikeNameType :: NameType -> Bool
isConLikeNameType ty =
  case ty of
    NameConId -> True
    NameConSym -> True
    _ -> False
