{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Decl
-- Description : Declarations for the flat parser
--
-- This module is a port of "Aihc.Parser.Internal.Decl". Each parser has the
-- name of the megaparsec parser that it copies, and it makes the same AST
-- with the same spans.
module Aihc.Parser.Internal.Flat.Decl
  ( declParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import Aihc.Parser.Internal.Flat.Expr (equationRhsParser, exprParser, functionBindDecl, functionBindValue, functionHeadParser, startsWithTypeSig, typedBindingOrSignatureParser, typedSignaturePrefixParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Pattern (apatParser, binderNameParser, lpatParser, operatorUnqualifiedNameParser, patternParser)
import Aihc.Parser.Internal.Flat.Tokens (lexTokenKind)
import Aihc.Parser.Internal.Flat.Type (ContextMode (..), arrowKindParser, contextItemsParserWith, forallTelescopeParser, typeAppParser, typeAtomParser, typeInfixOperatorParser, typeInfixParser, typeParser, typeSignatureParser)
import Aihc.Parser.Internal.Testing (LexTokenKind (..))
import Aihc.Parser.Syntax
import Control.Applicative qualified as A
import Control.Monad (when)
import Data.Char (isLower)
import Data.Maybe (fromMaybe, isNothing, maybeToList)
import Data.Text (Text)
import Data.Text qualified as T

-- | 'Aihc.Parser.Internal.Decl.declParser'.
declParser :: P Decl
declParser = do
  pending <- pendingPragmas
  case pending of
    [] -> ordinaryDeclParser
    _ -> pragmaDeclParser

-- | 'Aihc.Parser.Internal.Decl.ordinaryDeclParser'.
ordinaryDeclParser :: P Decl
ordinaryDeclParser = do
  (tokKind, nextTokKind) <- lookAhead peekTwoTokenKinds
  let valueDecl = do
        exprFallback <- exprDeclEnabled
        if exprFallback
          then try valueDeclParser <|> exprDeclParser
          else valueDeclParser
      sigOrValueDecl = do
        typeSigPrefix <- startsWithTypeSig
        if typeSigPrefix
          then typeSigOrPatternTypeSigDeclParser
          else valueDecl
      fallbackDecl = do
        typeSigPrefix <- startsWithTypeSig
        exprFallback <- exprDeclEnabled
        (if typeSigPrefix then typeSigOrPatternTypeSigDeclParser else failHere)
          <|> try valueDeclParser
          <|> patternBindDeclParser
          <|> (if exprFallback then exprDeclParser else failHere)
  case tokKind of
    TkKeywordData
      | nextTokKind == TkVarId "family" -> region "while parsing data family declaration" dataFamilyDeclParser
      | nextTokKind == TkKeywordInstance -> region "while parsing data family instance" dataFamilyInstParser
      | otherwise -> region "while parsing data declaration" dataDeclParser
    TkKeywordClass -> region "while parsing class declaration" classDeclParser
    TkKeywordDefault -> defaultDeclParser
    TkKeywordDeriving -> region "while parsing deriving declaration" standaloneDerivingDeclParser
    TkKeywordForeign -> region "while parsing foreign declaration" foreignDeclParser
    TkKeywordInfix -> region "while parsing fixity declaration" fixityDeclParser
    TkKeywordInfixl -> region "while parsing fixity declaration" fixityDeclParser
    TkKeywordInfixr -> region "while parsing fixity declaration" fixityDeclParser
    TkKeywordInstance -> region "while parsing instance declaration" instanceDeclParser
    TkKeywordNewtype
      | nextTokKind == TkKeywordInstance -> region "while parsing newtype family instance" newtypeFamilyInstParser
      | otherwise -> region "while parsing newtype declaration" newtypeDeclParser
    TkKeywordType ->
      case nextTokKind of
        TkVarId "role" -> roleAnnotationDeclParser
        TkVarId "family" -> region "while parsing type family declaration" typeFamilyDeclParser
        TkKeywordData -> region "while parsing type data declaration" typeDataDeclParser
        TkKeywordInstance -> region "while parsing type family instance" typeFamilyInstParser
        _ -> region "while parsing type declaration" typeDeclarationParser
    TkKeywordPattern -> region "while parsing pattern synonym declaration" patternSynonymParser
    TkPragmaOpen "RULES" -> rulesDeclParser
    TkVarId {} ->
      case nextTokKind of
        TkReservedDoubleColon -> sigOrValueDecl
        TkSpecialComma -> sigOrValueDecl
        TkReservedEquals -> valueDecl
        TkVarSym "+" -> do
          nPlusK <- isExtensionEnabled NPlusKPatterns
          if nPlusK
            then nonBareVarPatternBindDeclParser <|> valueDecl
            else valueDecl
        _
          | patternBindMayFollowVarId nextTokKind ->
              nonBareVarPatternBindDeclParser <|> valueDecl
          | otherwise -> valueDecl
    _ -> fallbackDecl

patternBindMayFollowVarId :: LexTokenKind -> Bool
patternBindMayFollowVarId kind =
  case kind of
    TkReservedAt -> True
    TkConSym {} -> True
    TkQConSym {} -> True
    TkReservedColon -> True
    TkSpecialBacktick -> True
    _ -> False

-- | 'Aihc.Parser.Internal.Decl.nonBareVarPatternBindDeclParser'.
nonBareVarPatternBindDeclParser :: P Decl
nonBareVarPatternBindDeclParser = try $ withSpanAnn DeclSourceSpan $ do
  pat <- patternParser
  case pat of
    PVar {} -> failHere
    _
      | startsWithNPlusK pat -> failHere
    _ -> DeclValue . PatternBind NoMultiplicityTag pat <$> equationRhsParser

startsWithNPlusK :: Pattern -> Bool
startsWithNPlusK pat =
  case pat of
    PSourceSpan _ sub -> startsWithNPlusK sub
    PNPlusK {} -> True
    PInfix lhs _ _ -> startsWithNPlusK lhs
    _ -> False

-- | 'Aihc.Parser.Internal.Decl.exprDeclEnabled'.
exprDeclEnabled :: P Bool
exprDeclEnabled = do
  th <- isExtensionEnabled TemplateHaskell
  thq <- isExtensionEnabled TemplateHaskellQuotes
  qq <- isExtensionEnabled QuasiQuotes
  pure (th || thq || qq)

-- | 'Aihc.Parser.Internal.Decl.exprDeclParser'.
--
-- Before @=@ or @|@, the expression is the start of a binding that has an
-- error. This parser then fails, thus the error stays in the binding.
exprDeclParser :: P Decl
exprDeclParser = withSpanAnn DeclSourceSpan $ do
  expr <- exprParser
  next <- peekTokenKind
  case next of
    Just TkReservedEquals -> failHere
    Just TkReservedPipe -> failHere
    _ -> pure (DeclSplice expr)

-- | 'Aihc.Parser.Internal.Decl.patternBindDeclParser'.
patternBindDeclParser :: P Decl
patternBindDeclParser = try $ withSpanAnn DeclSourceSpan $ do
  pat <- patternParser
  DeclValue . PatternBind NoMultiplicityTag pat <$> equationRhsParser

-- | 'Aihc.Parser.Internal.Decl.typeSigOrPatternTypeSigDeclParser'.
typeSigOrPatternTypeSigDeclParser :: P Decl
typeSigOrPatternTypeSigDeclParser =
  withSpanAnn DeclSourceSpan $
    typedBindingOrSignatureParser typeSignatureParser

-- | 'Aihc.Parser.Internal.Decl.valueDeclParser'.
valueDeclParser :: P Decl
valueDeclParser = withSpan $ do
  (headForm, name, pats) <- functionHeadParser
  (\rhs span' -> DeclSourceSpan span' (functionBindDecl span' headForm name pats rhs)) <$> equationRhsParser

-------------------------------------------------------------------------------
-- Data and newtype declarations

-- | 'Aihc.Parser.Internal.Decl.dataDeclParser'.
dataDeclParser :: P Decl
dataDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordData
  ctypePragma <- takePragma Just
  (context, typeHead, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (constructors, derivingClauses) <- gadtDataDeclParser <|> traditionalDataDeclParser
  pure $
    DeclData
      DataDecl
        { dataDeclCTypePragma = ctypePragma,
          dataDeclHead = typeHead,
          dataDeclContext = fromMaybe [] context,
          dataDeclKind = inlineKind,
          dataDeclConstructors = constructors,
          dataDeclDeriving = derivingClauses
        }

traditionalDataDeclParser :: P ([DataConDecl], [DerivingClause])
traditionalDataDeclParser = do
  constructors <- optionalTokThen TkReservedEquals (dataConDeclParser `sepBy1` expectedTok TkReservedPipe)
  derivingClauses <- many derivingClauseParser
  pure (fromMaybe [] constructors, derivingClauses)

gadtDataDeclParser :: P ([DataConDecl], [DerivingClause])
gadtDataDeclParser = do
  constructors <- gadtWhereClauseParser
  derivingClauses <- many derivingClauseParser
  pure (constructors, derivingClauses)

-- | 'Aihc.Parser.Internal.Decl.newtypeDeclParser'.
newtypeDeclParser :: P Decl
newtypeDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordNewtype
  ctypePragma <- takePragma Just
  (context, typeHead, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (constructor, derivingClauses) <- gadtStyleNewtypeDecl <|> traditionalStyleNewtypeDecl
  pure $
    DeclNewtype
      NewtypeDecl
        { newtypeDeclCTypePragma = ctypePragma,
          newtypeDeclHead = typeHead,
          newtypeDeclContext = fromMaybe [] context,
          newtypeDeclKind = inlineKind,
          newtypeDeclConstructor = constructor,
          newtypeDeclDeriving = derivingClauses
        }
  where
    traditionalStyleNewtypeDecl = do
      constructor <- optionalTokThen TkReservedEquals dataConDeclParser
      derivingClauses <- many derivingClauseParser
      pure (constructor, derivingClauses)

    gadtStyleNewtypeDecl = do
      constructors <- gadtWhereClauseParser
      case constructors of
        [ctor] -> do
          derivingClauses <- many derivingClauseParser
          pure (Just ctor, derivingClauses)
        _ -> failHere

-- | 'Aihc.Parser.Internal.Decl.declHeadPreferringInlineKind'.
{-# INLINE declHeadPreferringInlineKind #-}
declHeadPreferringInlineKind :: P head -> P (Maybe [Type], head, Maybe Type)
declHeadPreferringInlineKind headParser =
  try
    ( do
        head' <- headParser
        inlineKind <- expectedTok TkReservedDoubleColon *> typeParser
        pure (Nothing, head', Just inlineKind)
    )
    <|> do
      (context, head') <- declHeadWithOptionalContext headParser
      inlineKind <- optionalTokThen TkReservedDoubleColon typeParser
      pure (context, head', inlineKind)

-- | 'Aihc.Parser.Internal.Decl.declHeadWithOptionalContext'.
{-# INLINE declHeadWithOptionalContext #-}
declHeadWithOptionalContext :: P head -> P (Maybe [Type], head)
declHeadWithOptionalContext headParser =
  try (startsWithDeclContext *> ((,) . Just <$> (declContextParser <* expectedTok TkReservedDoubleArrow) <*> headParser))
    <|> ((Nothing,) <$> headParser)

-- | 'Aihc.Parser.Internal.Decl.declContextParser'.
declContextParser :: P [Type]
declContextParser = contextItemsParserWith ContextPlain

-- | 'Aihc.Parser.Internal.Decl.contextPrefixDispatchList'.
contextPrefixDispatchList :: P [Type]
contextPrefixDispatchList =
  try (startsWithDeclContext *> declContextParser <* expectedTok TkReservedDoubleArrow) <|> pure []

-- | Fail if no @=>@ comes before the end of the declaration head or of the
-- constructor. Most declarations have no context, and a context parser would
-- make types that the parser then discards.
startsWithDeclContext :: P ()
startsWithDeclContext = tokenAhead test >>= guardP
  where
    {-# INLINE test #-}
    test kind =
      case kind of
        TkReservedDoubleArrow -> Just True
        TkReservedDoubleColon -> Just False
        TkReservedEquals -> Just False
        TkReservedPipe -> Just False
        TkSpecialSemicolon -> Just False
        TkKeywordWhere -> Just False
        TkKeywordDeriving -> Just False
        _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.dataConDeclParser'.
dataConDeclParser :: P DataConDecl
dataConDeclParser = label "constructor" $ withSpanAnn DataConSourceSpan $ do
  (forallVars, context) <- dataConQualifiersParser
  tok <- peekToken
  case lexTokenKind tok of
    TkSpecialUnboxedLParen ->
      try (dataConInfixParser forallVars context)
        <|> unboxedConDeclParser forallVars context
    TkSpecialLBracket ->
      try (listConDeclParser forallVars context)
        <|> dataConInfixParser forallVars context
    _ ->
      try (dataConInfixParser forallVars context)
        <|> try (boxedTupleConDeclParser forallVars context)
        <|> dataConRecordOrPrefixParser forallVars context

-- | 'Aihc.Parser.Internal.Decl.dataConQualifiersParser'.
dataConQualifiersParser :: P ([TyVarBinder], [Type])
dataConQualifiersParser = do
  foralls <- forallBindersParser <|> pure []
  context <- contextPrefixDispatchList
  pure (foralls, context)

-- | 'Aihc.Parser.Internal.Decl.forallBindersParser'.
forallBindersParser :: P [TyVarBinder]
forallBindersParser = do
  expectedTok TkKeywordForall
  binders <- some explicitForallBinderParser
  expectedTok (TkVarSym ".")
  pure binders

listConDeclParser :: [TyVarBinder] -> [Type] -> P DataConDecl
listConDeclParser forallVars context = do
  expectedTok TkSpecialLBracket
  delimited (expectedTok TkSpecialRBracket)
  pure (ListCon forallVars context)

-- | 'Aihc.Parser.Internal.Decl.boxedTupleConDeclParser'.
boxedTupleConDeclParser :: [TyVarBinder] -> [Type] -> P DataConDecl
boxedTupleConDeclParser forallVars context = do
  expectedTok TkSpecialLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRParen
    if closedImmediately
      then pure (TupleCon forallVars context Boxed [])
      else do
        firstField <- constructorArgParser
        expectedTok TkSpecialComma
        rest <- constructorArgParser `sepBy1` expectedTok TkSpecialComma
        expectedTok TkSpecialRParen
        pure (TupleCon forallVars context Boxed (firstField : rest))

-- | 'Aihc.Parser.Internal.Decl.unboxedConDeclParser'.
unboxedConDeclParser :: [TyVarBinder] -> [Type] -> P DataConDecl
unboxedConDeclParser forallVars context = do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialUnboxedRParen
    if closedImmediately
      then pure (TupleCon forallVars context Unboxed [])
      else do
        leadingPipes <- many (try (expectedTok TkReservedPipe))
        if not (null leadingPipes)
          then do
            field <- constructorArgParser
            trailingPipes <- many (expectedTok TkReservedPipe)
            expectedTok TkSpecialUnboxedRParen
            let pos = length leadingPipes + 1
                arity = length leadingPipes + 1 + length trailingPipes
            pure (UnboxedSumCon forallVars context pos arity field)
          else do
            firstField <- constructorArgParser
            mSep <- optional (try ((Left () <$ expectedTok TkSpecialComma) <|> (Right () <$ expectedTok TkReservedPipe)))
            case mSep of
              Nothing -> do
                expectedTok TkSpecialUnboxedRParen
                pure (TupleCon forallVars context Unboxed [firstField])
              Just (Left ()) -> do
                rest <- constructorArgParser `sepBy1` expectedTok TkSpecialComma
                expectedTok TkSpecialUnboxedRParen
                pure (TupleCon forallVars context Unboxed (firstField : rest))
              Just (Right ()) -> do
                trailingPipes <- many (expectedTok TkReservedPipe)
                expectedTok TkSpecialUnboxedRParen
                let arity = 1 + 1 + length trailingPipes
                pure (UnboxedSumCon forallVars context 1 arity firstField)

-- | 'Aihc.Parser.Internal.Decl.dataConRecordOrPrefixParser'.
dataConRecordOrPrefixParser :: [TyVarBinder] -> [Type] -> P DataConDecl
dataConRecordOrPrefixParser forallVars context = do
  name <- constructorUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
  hasFields <- nextTokenIs TkSpecialLBrace
  mRecordFields <-
    if hasFields
      then Just <$> recordFieldsParser
      else optional (try recordFieldsParserAfterLayoutSemicolon)
  case mRecordFields of
    Just fields -> pure (RecordCon forallVars context name fields)
    Nothing -> do
      args <- many constructorArgParser
      followed <- optional (try (lookAhead constructorOperatorParser))
      guardP (isNothing followed)
      pure (PrefixCon forallVars context name args)
  where
    -- The layout algorithm can put a virtual @;@ before a record block
    -- that starts a line.
    recordFieldsParserAfterLayoutSemicolon =
      layoutSemicolon >>= guardP >> recordFieldsParser

-- | 'Aihc.Parser.Internal.Decl.dataConInfixParser'.
dataConInfixParser :: [TyVarBinder] -> [Type] -> P DataConDecl
dataConInfixParser forallVars context = do
  hasOperator <- tokenAhead startsOperator
  guardP hasOperator
  lhs <- infixConstructorArgParser
  op <- constructorOperatorUnqualifiedNameParser <|> backtickConstructorUnqualifiedParser
  InfixCon forallVars context lhs op <$> infixConstructorArgParser
  where
    -- Most constructors are not infix. Without this check, the parser would
    -- parse the constructor and its fields as a type first.
    startsOperator kind =
      case kind of
        TkConSym {} -> Just True
        TkReservedColon -> Just True
        TkSpecialBacktick -> Just True
        TkSpecialLBrace -> Just False
        TkReservedEquals -> Just False
        TkReservedPipe -> Just False
        TkSpecialSemicolon -> Just False
        TkKeywordDeriving -> Just False
        _ -> Nothing
    backtickConstructorUnqualifiedParser = do
      expectedTok TkSpecialBacktick
      name <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure name

-- | 'Aihc.Parser.Internal.Decl.recordFieldsParser'.
recordFieldsParser :: P [FieldDecl]
recordFieldsParser = do
  expectedTok TkSpecialLBrace
  braced (recordFieldDeclParser `sepEndBy` expectedTok TkSpecialComma <* expectedTok TkSpecialRBrace)

-- | 'Aihc.Parser.Internal.Decl.recordFieldDeclParser'.
recordFieldDeclParser :: P FieldDecl
recordFieldDeclParser = withSpan $ do
  names <- binderNameParser `sepBy1` expectedTok TkSpecialComma
  linearEnabled <- isExtensionEnabled LinearTypes
  mMult <- if linearEnabled then optional (expectedTok TkPrefixPercent *> typeAtomParser) else pure Nothing
  expectedTok TkReservedDoubleColon
  fieldTy <- bangTypeParserWith typeParser
  pure $ \span' ->
    FieldDecl
      { fieldSourceSpan = span',
        fieldNames = names,
        fieldMultiplicity = mMult,
        fieldType = fieldTy
      }

-- | 'Aihc.Parser.Internal.Decl.constructorArgParser'.
constructorArgParser :: P BangType
constructorArgParser = try (notDeriving *> bangTypeParserWith typeAtomParser)

-- | 'Aihc.Parser.Internal.Decl.infixConstructorArgParser'.
infixConstructorArgParser :: P BangType
infixConstructorArgParser = try (notDeriving *> bangTypeParserWith typeAppParser)

notDeriving :: P ()
notDeriving = do
  next <- peekTokenKind
  guardP (next /= Just TkKeywordDeriving)

-- | 'Aihc.Parser.Internal.Decl.bangTypeParserWith'.
{-# INLINE bangTypeParserWith #-}
bangTypeParserWith :: P Type -> P BangType
bangTypeParserWith typeP = withSpan $ withPragma unpackPragma $ \pragma -> do
  strict <- optionalTok TkPrefixBang
  isLazy <- optionalTok TkPrefixTilde
  ty <- typeP
  pure $ \span' ->
    BangType
      { bangSourceSpan = span',
        bangPragmas = maybeToList pragma,
        bangStrict = strict,
        bangLazy = isLazy,
        bangType = ty
      }

-- | 'Aihc.Parser.Internal.Decl.unpackPragmaParser'.
unpackPragma :: Pragma -> Maybe Pragma
unpackPragma p =
  case pragmaType p of
    PragmaUnpack _ -> Just p
    _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.constructorOperatorParser'.
constructorOperatorParser :: P Name
constructorOperatorParser =
  symbolic <|> backtickConstructorIdentifierParser
  where
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          _ -> Nothing
    backtickConstructorIdentifierParser = do
      expectedTok TkSpecialBacktick
      op <- constructorNameParser
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Decl.gadtWhereClauseParser'.
gadtWhereClauseParser :: P [DataConDecl]
gadtWhereClauseParser = whereClauseItemsParser gadtConDeclParser

-- | 'Aihc.Parser.Internal.Decl.gadtConDeclParser'.
gadtConDeclParser :: P DataConDecl
gadtConDeclParser = label "constructor" $ withSpanAnn DataConSourceSpan $ do
  names <- gadtConNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  forallBinders <- many forallTelescopeParser
  context <- contextPrefixDispatchList
  GadtCon forallBinders context names <$> (gadtRecordBodyParser <|> gadtPrefixBodyParser)
  where
    gadtRecordBodyParser = do
      fields <- recordFieldsParser
      expectedTok TkReservedRightArrow
      GadtRecordBody fields <$> typeParser

    gadtPrefixBodyParser = do
      firstBang <- gadtBangTypeParser
      rest <- many ((,) <$> arrowKindParser <*> gadtBangTypeParser)
      case rest of
        [] -> pure (GadtPrefixBody [] (bangType firstBang))
        _ ->
          let allBangs = firstBang : map snd rest
              arrowKinds = map fst rest
           in pure (GadtPrefixBody (zip (init allBangs) arrowKinds) (bangType (last allBangs)))

    gadtBangTypeParser = bangTypeParserWith typeInfixParser

-- | 'Aihc.Parser.Internal.Decl.derivingClauseParser'.
derivingClauseParser :: P DerivingClause
derivingClauseParser = do
  expectedTok TkKeywordDeriving
  strategy <- optional derivingStrategyWithoutViaParser
  classes <- (Right <$> parens (typeParser `sepEndBy` expectedTok TkSpecialComma)) <|> (Left <$> constructorNameParser)
  viaStrategy <- optional (DerivingVia <$> derivingViaTypeParser)
  case (strategy, viaStrategy) of
    (Just _, Just _) -> failHere
    _ -> pure (DerivingClause (viaStrategy A.<|> strategy) classes)

derivingViaTypeParser :: P Type
derivingViaTypeParser = varIdTok "via" *> typeParser

derivingStrategyParser :: P DerivingStrategy
derivingStrategyParser =
  derivingStrategyWithoutViaParser
    <|> (DerivingVia <$> try derivingViaTypeParser)

derivingStrategyWithoutViaParser :: P DerivingStrategy
derivingStrategyWithoutViaParser =
  (DerivingStock <$ varIdTok "stock")
    <|> (DerivingNewtype <$ expectedTok TkKeywordNewtype)
    <|> (DerivingAnyclass <$ varIdTok "anyclass")

-- | 'Aihc.Parser.Internal.Decl.standaloneDerivingDeclParser'.
standaloneDerivingDeclParser :: P Decl
standaloneDerivingDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordDeriving
  strategy <- optional derivingStrategyParser
  expectedTok TkKeywordInstance
  (overlapPragmas, warningText) <- overlapAndWarningPragmas
  forallBinders <- optional explicitForallParser
  (context, derivingHead) <- declHeadWithOptionalContext typeInfixParser
  pure $
    DeclStandaloneDeriving
      StandaloneDerivingDecl
        { standaloneDerivingStrategy = strategy,
          standaloneDerivingPragmas = overlapPragmas,
          standaloneDerivingWarning = warningText,
          standaloneDerivingForall = fromMaybe [] forallBinders,
          standaloneDerivingContext = fromMaybe [] context,
          standaloneDerivingHead = derivingHead
        }

-- | 'Aihc.Parser.Internal.Decl.defaultDeclParser'.
defaultDeclParser :: P Decl
defaultDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordDefault
  DeclDefault <$> parens (typeParser `sepEndBy` expectedTok TkSpecialComma)

-------------------------------------------------------------------------------
-- Declaration heads

-- | 'Aihc.Parser.Internal.Decl.declHeadParserWith'.
declHeadParserWith :: P UnqualifiedName -> P (BinderHead UnqualifiedName)
declHeadParserWith opParser =
  try parenthesizedInfixDeclHeadParser
    <|> try parenthesizedPrefixDeclHeadParser
    <|> try infixDeclHeadParser
    <|> prefixDeclHeadParser
  where
    prefixDeclHeadParser = do
      name <- constructorUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
      params <- many declTypeParamParser
      pure (PrefixBinderHead name params)

    infixDeclHeadParser = do
      lhs <- declTypeParamParser
      op <- opParser
      rhs <- declTypeParamParser
      pure (InfixBinderHead lhs op rhs [])

    parenthesizedInfixDeclHeadParser = do
      (lhs, op, rhs) <- parens ((,,) <$> declTypeParamParser <*> opParser <*> declTypeParamParser)
      tailParams <- many declTypeParamParser
      pure (InfixBinderHead lhs op rhs tailParams)

    parenthesizedPrefixDeclHeadParser = do
      (name, params) <- parens ((,) <$> constructorUnqualifiedNameParser <*> some declTypeParamParser)
      tailParams <- many declTypeParamParser
      pure (PrefixBinderHead name (params <> tailParams))

-- | 'Aihc.Parser.Internal.Decl.typeDeclHeadParser'.
typeDeclHeadParser :: P (BinderHead UnqualifiedName)
typeDeclHeadParser = declHeadParserWith typeSynonymOperatorParser
  where
    typeSynonymOperatorParser = symbolic <|> backtickIdentifier
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
          TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
          _ -> Nothing
    backtickIdentifier = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
          _ -> Nothing
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Decl.classHeadParser'.
classHeadParser :: P (BinderHead UnqualifiedName)
classHeadParser = declHeadParserWith (nameToUnqualified <$> typeFamilyOperatorParser)

-- | 'Aihc.Parser.Internal.Decl.declTypeParamParser'.
declTypeParamParser :: P TyVarBinder
declTypeParamParser = try invisibleDeclTypeParamParser <|> explicitForallBinderParser

invisibleDeclTypeParamParser :: P TyVarBinder
invisibleDeclTypeParamParser = withSpan $ do
  expectedTok TkTypeApp
  plain <|> kinded
  where
    name =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just ident
          TkQVarId modName ident -> Just (modName <> "." <> ident)
          TkKeywordUnderscore -> Just "_"
          _ -> Nothing
    plain = do
      ident <- name
      pure (\span' -> TyVarBinder span' ident Nothing TyVarBSpecified TyVarBInvisible)
    kinded = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- name
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) TyVarBSpecified TyVarBInvisible)

-- | 'Aihc.Parser.Internal.Decl.explicitForallBinderParser'.
explicitForallBinderParser :: P TyVarBinder
explicitForallBinderParser = withSpan (plain <|> kinded)
  where
    plain = do
      ident <- typeParamBinderNameParser
      pure (\span' -> TyVarBinder span' ident Nothing TyVarBSpecified TyVarBVisible)
    kinded = do
      expectedTok TkSpecialLParen
      delimited $ do
        ident <- typeParamBinderNameParser
        expectedTok TkReservedDoubleColon
        kind <- typeParser
        expectedTok TkSpecialRParen
        pure (\span' -> TyVarBinder span' ident (Just kind) TyVarBSpecified TyVarBVisible)

-- | 'Aihc.Parser.Internal.Decl.explicitForallParser'.
explicitForallParser :: P [TyVarBinder]
explicitForallParser = forallBindersParser

typeParamBinderNameParser :: P Text
typeParamBinderNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId name
        | isTypeVarName name -> Just name
      TkKeywordUnderscore -> Just "_"
      _ -> Nothing
  where
    isTypeVarName name =
      case T.uncons name of
        Just (c, _) -> c == '_' || isLower c
        Nothing -> False

-------------------------------------------------------------------------------
-- Classes and instances

-- | 'Aihc.Parser.Internal.Decl.classDeclParser'.
classDeclParser :: P Decl
classDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordClass
  (context, classHead) <- declHeadWithOptionalContext classHeadParser
  classFundeps <- try classFundepsParser <|> pure []
  items <- concat <$> whereClauseItemsParser (afterCommentPragmas classPragmaItem classDeclItemParser) <|> pure []
  pure $
    DeclClass
      ClassDecl
        { classDeclContext = context,
          classDeclHead = classHead,
          classDeclFundeps = classFundeps,
          classDeclItems = items
        }

classFundepsParser :: P [FunctionalDependency]
classFundepsParser = do
  expectedTok TkReservedPipe
  classFundepParser `sepBy1` expectedTok TkSpecialComma

classFundepParser :: P FunctionalDependency
classFundepParser = withSpan $ do
  determinedBy <- many lowerIdentifierParser
  expectedTok TkReservedRightArrow
  determines <- many lowerIdentifierParser
  pure $ \span' ->
    FunctionalDependency
      { functionalDependencySourceSpan = span',
        functionalDependencyDeterminers = determinedBy,
        functionalDependencyDetermined = determines
      }

lowerIdentifierParser :: P Text
lowerIdentifierParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just ident
      TkQVarId modName ident -> Just (modName <> "." <> ident)
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.whereClauseItemsParser'.
{-# INLINE whereClauseItemsParser #-}
whereClauseItemsParser :: P a -> P [a]
whereClauseItemsParser itemParser = do
  expectedTok TkKeywordWhere
  bracedSemiSep BlockStrict itemParser <|> plainSemiSep1 itemParser <|> pure []

classPragmaItem :: SourceSpan -> Pragma -> ClassDeclItem
classPragmaItem pragmaSpan = ClassItemSourceSpan pragmaSpan . ClassItemPragma

-- | 'Aihc.Parser.Internal.Decl.classDeclItemParser'.
classDeclItemParser :: P ClassDeclItem
classDeclItemParser = do
  pending <- pendingPragmas
  case pending of
    _ : _ -> uncurry classPragmaItem <$> pragmaWithSpanParser
    [] -> classDeclOrdinaryItemParser

classDeclOrdinaryItemParser :: P ClassDeclItem
classDeclOrdinaryItemParser = do
  (tokKind, nextTokKind) <- lookAhead peekTwoTokenKinds
  typeSigPrefix <- startsWithTypeSig
  case tokKind of
    TkKeywordInfix -> fixityItemParser ClassItemSourceSpan ClassItemFixity
    TkKeywordInfixl -> fixityItemParser ClassItemSourceSpan ClassItemFixity
    TkKeywordInfixr -> fixityItemParser ClassItemSourceSpan ClassItemFixity
    TkKeywordData -> classDataFamilyDeclParser
    TkKeywordDefault -> classDefaultSigItemParser
    TkKeywordType
      | nextTokKind == TkKeywordInstance -> classDefaultTypeInstParser True
      | nextTokKind == TkVarId "family" -> classTypeFamilyDeclParser
      | otherwise -> try classTypeFamilyDeclParser <|> classDefaultTypeInstParser False
    _
      | typeSigPrefix -> typeSigItemParser ClassItemSourceSpan ClassItemTypeSig
      | otherwise -> valueItemParser ClassItemSourceSpan ClassItemDefault

classDefaultSigItemParser :: P ClassDeclItem
classDefaultSigItemParser = withSpanAnn ClassItemSourceSpan $ do
  expectedTok TkKeywordDefault
  name <- binderNameParser
  expectedTok TkReservedDoubleColon
  ClassItemDefaultSig name <$> typeSignatureParser

-- | The overlap pragma and the warning pragma after @instance@.
overlapAndWarningPragmas :: P ([Pragma], Maybe Pragma)
overlapAndWarningPragmas = do
  (overlap, warning) <- takeTwoPragmas overlapPragma warningPragma
  pure (maybeToList overlap, warning)

-- | 'Aihc.Parser.Internal.Decl.instanceOverlapPragmaParser'.
overlapPragma :: Pragma -> Maybe Pragma
overlapPragma p =
  case pragmaType p of
    PragmaInstanceOverlap _ -> Just p
    _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.instanceDeclParser'.
instanceDeclParser :: P Decl
instanceDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordInstance
  (overlapPragmas, warningText) <- overlapAndWarningPragmas
  forallBinders <- optional explicitForallParser
  (context, instanceHead) <- declHeadWithOptionalContext typeInfixParser
  items <- concat <$> whereClauseItemsParser (afterCommentPragmas instancePragmaItem instanceDeclItemParser) <|> pure []
  pure $
    DeclInstance
      InstanceDecl
        { instanceDeclPragmas = overlapPragmas,
          instanceDeclWarning = warningText,
          instanceDeclForall = fromMaybe [] forallBinders,
          instanceDeclContext = fromMaybe [] context,
          instanceDeclHead = instanceHead,
          instanceDeclItems = items
        }

instancePragmaItem :: SourceSpan -> Pragma -> InstanceDeclItem
instancePragmaItem pragmaSpan = InstanceItemSourceSpan pragmaSpan . InstanceItemPragma

-- | 'Aihc.Parser.Internal.Decl.instanceDeclItemParser'.
instanceDeclItemParser :: P InstanceDeclItem
instanceDeclItemParser = do
  pending <- pendingPragmas
  case pending of
    _ : _ -> uncurry instancePragmaItem <$> pragmaWithSpanParser
    [] -> do
      tok <- peekToken
      typeSigPrefix <- startsWithTypeSig
      case lexTokenKind tok of
        TkKeywordInfix -> fixityItemParser InstanceItemSourceSpan InstanceItemFixity
        TkKeywordInfixl -> fixityItemParser InstanceItemSourceSpan InstanceItemFixity
        TkKeywordInfixr -> fixityItemParser InstanceItemSourceSpan InstanceItemFixity
        TkKeywordData -> instanceDataFamilyInstParser False
        TkKeywordNewtype -> instanceDataFamilyInstParser True
        TkKeywordType -> instanceTypeFamilyInstParser
        _
          | typeSigPrefix -> typeSigItemParser InstanceItemSourceSpan InstanceItemTypeSig
          | otherwise -> valueItemParser InstanceItemSourceSpan InstanceItemBind

fixityItemParser :: (SourceSpan -> a -> a) -> (FixityAssoc -> Maybe IEEntityNamespace -> Maybe Int -> [UnqualifiedName] -> a) -> P a
fixityItemParser ann ctor = withSpanAnn ann $ do
  (assoc, prec, mNamespace, ops) <- fixityDeclPartsParser
  pure (ctor assoc mNamespace prec ops)

typeSigItemParser :: (SourceSpan -> a -> a) -> ([UnqualifiedName] -> Type -> a) -> P a
typeSigItemParser ann ctor = withSpanAnn ann $ uncurry ctor <$> typedSignaturePrefixParser typeSignatureParser

valueItemParser :: (SourceSpan -> a -> a) -> (ValueDecl -> a) -> P a
valueItemParser ann ctor = withSpan $ do
  (headForm, name, pats) <- functionHeadParser
  (\rhs !span' -> let !value = functionBindValue span' headForm name pats rhs in ann span' $! ctor value) <$> equationRhsParser

-------------------------------------------------------------------------------
-- Names

constructorUnqualifiedNameParser :: P UnqualifiedName
constructorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

constructorOperatorUnqualifiedNameParser :: P UnqualifiedName
constructorOperatorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
      TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.variableOperatorParser'.
variableOperatorParser :: P UnqualifiedName
variableOperatorParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
      _ -> Nothing

constructorNameParser :: P Name
constructorNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
      TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
      _ -> Nothing

-------------------------------------------------------------------------------
-- RULES pragmas

-- | 'Aihc.Parser.Internal.Decl.rulesDeclParser'.
rulesDeclParser :: P Decl
rulesDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok (TkPragmaOpen "RULES")
  rules <- semiSep ruleDeclParser
  expectedTok TkPragmaClose
  pure (DeclRules rules)

-- | 'Aihc.Parser.Internal.Decl.ruleDeclParser'.
ruleDeclParser :: P RuleDecl
ruleDeclParser = withSpan $ do
  name <- stringTextParser
  activation <- optional ruleActivationParser
  binders <- ruleForallParser <|> pure []
  (typeBinders, termBinders) <-
    ( do
        termBinders <- ruleForallParser
        pure (map ruleBinderToTyVarBinder binders, termBinders)
    )
      <|> pure ([], binders)
  lhs <- exprParser
  expectedTok TkReservedEquals
  rhs <- exprParser
  pure $ \span' ->
    RuleDecl
      { ruleSourceSpan = span',
        ruleName = name,
        ruleActivation = activation,
        ruleTypeBinders = typeBinders,
        ruleBinders = termBinders,
        ruleLhs = lhs,
        ruleRhs = rhs
      }

-- | 'Aihc.Parser.Internal.Decl.ruleActivationParser'.
ruleActivationParser :: P RuleActivation
ruleActivationParser = do
  expectedTok TkSpecialLBracket
  delimited $ do
    activation <-
      (ruleTildeParser *> (RuleActiveBefore <$> rulePhaseParser <|> pure RuleNeverActive))
        <|> (RuleActiveAfter <$> rulePhaseParser)
    expectedTok TkSpecialRBracket
    pure activation
  where
    ruleTildeParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkPrefixTilde -> Just ()
          TkVarSym "~" -> Just ()
          _ -> Nothing
    rulePhaseParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkInteger n _ | n >= 0 && n <= fromIntegral (maxBound :: Int) -> Just (fromInteger n)
          _ -> Nothing

-- | 'Aihc.Parser.Internal.Decl.ruleForallParser'.
ruleForallParser :: P [RuleBinder]
ruleForallParser = do
  expectedTok TkKeywordForall
  binders <- many ruleBinderParser
  expectedTok (TkVarSym ".")
  pure binders
  where
    ruleBinderParser =
      withSpan $
        ( do
            name <- ruleBinderNameParser
            pure (\span' -> RuleBinder span' name Nothing)
        )
          <|> ( do
                  expectedTok TkSpecialLParen
                  delimited $ do
                    name <- ruleBinderNameParser
                    expectedTok TkReservedDoubleColon
                    ty <- typeParser
                    expectedTok TkSpecialRParen
                    pure (\span' -> RuleBinder span' name (Just ty))
              )
    ruleBinderNameParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          _ -> Nothing

ruleBinderToTyVarBinder :: RuleBinder -> TyVarBinder
ruleBinderToTyVarBinder binder =
  TyVarBinder
    { tyVarBinderSourceSpan = ruleBinderSourceSpan binder,
      tyVarBinderName = unqualifiedNameText (ruleBinderName binder),
      tyVarBinderKind = ruleBinderType binder,
      tyVarBinderSpecificity = TyVarBSpecified,
      tyVarBinderVisibility = TyVarBVisible
    }

-------------------------------------------------------------------------------
-- Foreign declarations

-- | 'Aihc.Parser.Internal.Decl.foreignDeclParser'.
foreignDeclParser :: P Decl
foreignDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordForeign
  direction <-
    (ForeignImport <$ expectedTok TkKeywordImport)
      <|> (ForeignExport <$ varIdTok "export")
  callConv <-
    (CCall <$ varIdTok "ccall")
      <|> (StdCall <$ varIdTok "stdcall")
      <|> (CApi <$ varIdTok "capi")
      <|> (CPrim <$ varIdTok "prim")
      <|> (JavaScript <$ varIdTok "javascript")
  safety <-
    case direction of
      ForeignImport ->
        optional
          ( (Safe <$ varIdTok "safe")
              <|> (Unsafe <$ varIdTok "unsafe")
              <|> (Interruptible <$ varIdTok "interruptible")
          )
      ForeignExport -> pure Nothing
  entity <- optional (foreignEntityFromString <$> stringTextParser)
  name <- binderNameParser
  expectedTok TkReservedDoubleColon
  ty <- typeSignatureParser
  pure $
    DeclForeign
      ForeignDecl
        { foreignDirection = direction,
          foreignCallConv = callConv,
          foreignSafety = safety,
          foreignEntity = fromMaybe ForeignEntityOmitted entity,
          foreignName = name,
          foreignType = ty
        }

foreignEntityFromString :: Text -> ForeignEntitySpec
foreignEntityFromString txt
  | txt == "dynamic" = ForeignEntityDynamic
  | txt == "wrapper" = ForeignEntityWrapper
  | txt == "static" = ForeignEntityStatic Nothing
  | Just rest <- T.stripPrefix "static " txt = ForeignEntityStatic (Just rest)
  | txt == "&" = ForeignEntityAddress Nothing
  | Just rest <- T.stripPrefix "&" txt = ForeignEntityAddress (Just rest)
  | otherwise = ForeignEntityNamed txt

-------------------------------------------------------------------------------
-- Type synonyms, kind signatures and role annotations

-- | 'Aihc.Parser.Internal.Decl.typeDeclarationParser'.
typeDeclarationParser :: P Decl
typeDeclarationParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordType
  typeHead <- typeDeclHeadParser
  nextTok <- anySingle
  case lexTokenKind nextTok of
    TkReservedDoubleColon
      | null (binderHeadParams typeHead) ->
          DeclStandaloneKindSig (binderHeadName typeHead) <$> typeParser
    TkReservedEquals -> do
      body <- typeParser
      pure (DeclTypeSyn TypeSynDecl {typeSynHead = typeHead, typeSynBody = body})
    _ -> failHere

-- | 'Aihc.Parser.Internal.Decl.roleAnnotationDeclParser'.
roleAnnotationDeclParser :: P Decl
roleAnnotationDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordType
  varIdTok "role"
  typeName <- constructorUnqualifiedNameParser <|> parens (constructorOperatorUnqualifiedNameParser <|> variableOperatorParser)
  roles <- many roleParser
  pure (DeclRoleAnnotation RoleAnnotation {roleAnnotationName = typeName, roleAnnotationRoles = roles})
  where
    roleParser =
      (RoleNominal <$ varIdTok "nominal")
        <|> (RoleRepresentational <$ varIdTok "representational")
        <|> (RolePhantom <$ varIdTok "phantom")
        <|> (RoleInfer <$ expectedTok TkKeywordUnderscore)

-------------------------------------------------------------------------------
-- Type data

-- | 'Aihc.Parser.Internal.Decl.typeDataDeclParser'.
typeDataDeclParser :: P Decl
typeDataDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordType
  expectedTok TkKeywordData
  typeHead <- typeDeclHeadParser
  inlineKind <- optionalTokThen TkReservedDoubleColon typeParser
  constructors <- whereClauseItemsParser gadtTypeDataConDeclParser <|> traditionalStyle
  pure $
    DeclTypeData
      DataDecl
        { dataDeclCTypePragma = Nothing,
          dataDeclHead = typeHead,
          dataDeclContext = [],
          dataDeclKind = inlineKind,
          dataDeclConstructors = constructors,
          dataDeclDeriving = []
        }
  where
    traditionalStyle =
      fromMaybe [] <$> optionalTokThen TkReservedEquals (typeDataConDeclParser `sepBy1` expectedTok TkReservedPipe)

-- | 'Aihc.Parser.Internal.Decl.typeDataConDeclParser'.
typeDataConDeclParser :: P DataConDecl
typeDataConDeclParser = label "constructor" $ withSpanAnn DataConSourceSpan $ do
  (forallVars, context) <- dataConQualifiersParser
  try (prefixParser forallVars context) <|> infixParser forallVars context
  where
    prefixParser forallVars context = do
      conName <- constructorUnqualifiedNameParser <|> parens constructorOperatorUnqualifiedNameParser
      args <- many typeDataConArgParser
      followed <- optional (try (lookAhead constructorOperatorParser))
      guardP (isNothing followed)
      pure (PrefixCon forallVars context conName args)
    infixParser forallVars context = do
      lhs <- typeDataConArgParser
      op <- constructorOperatorUnqualifiedNameParser <|> backtickConstructor
      InfixCon forallVars context lhs op <$> typeDataConArgParser
    backtickConstructor = do
      expectedTok TkSpecialBacktick
      name <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure name

typeDataConArgParser :: P BangType
typeDataConArgParser = withSpanAnn plainBangType typeAtomParser

plainBangType :: SourceSpan -> Type -> BangType
plainBangType span' = BangType span' [] False False

-- | 'Aihc.Parser.Internal.Decl.gadtTypeDataConDeclParser'.
gadtTypeDataConDeclParser :: P DataConDecl
gadtTypeDataConDeclParser = withSpanAnn DataConSourceSpan $ do
  names <- gadtConNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  forallBinders <- many forallTelescopeParser
  context <- contextPrefixDispatchList
  GadtCon forallBinders context names <$> bodyParser
  where
    bodyParser = do
      firstTy <- spanned
      rest <- many ((,) <$> arrowKindParser <*> spanned)
      case rest of
        [] -> pure (GadtPrefixBody [] (snd firstTy))
        _ ->
          let allTys = firstTy : map snd rest
              arrowKinds = map fst rest
              argTys = init allTys
              resultTy = snd (last allTys)
           in pure (GadtPrefixBody (zip (map (uncurry plainBangType) argTys) arrowKinds) resultTy)
    spanned = withSpanAnn (,) typeAppParser

gadtConNameParser :: P UnqualifiedName
gadtConNameParser =
  constructorUnqualifiedNameParser
    <|> parens constructorOperatorUnqualifiedNameParser

-------------------------------------------------------------------------------
-- Type families

-- | 'Aihc.Parser.Internal.Decl.typeFamilyDeclParser'.
typeFamilyDeclParser :: P Decl
typeFamilyDeclParser =
  withSpanAnn DeclSourceSpan $
    DeclTypeFamilyDecl <$> typeFamilyDeclBodyParser True

-- | 'Aihc.Parser.Internal.Decl.typeFamilyDeclBodyParser'. The argument is
-- 'True' if the @family@ keyword is required.
typeFamilyDeclBodyParser :: Bool -> P TypeFamilyDecl
typeFamilyDeclBodyParser familyRequired = do
  expectedTok TkKeywordType
  explicitFamilyKeyword <-
    if familyRequired
      then True <$ varIdTok "family"
      else optionalTok (TkVarId "family")
  (headForm, headType, params) <- typeFamilyHeadParser
  resultSig <- typeFamilyResultSigParser explicitFamilyKeyword
  equations <-
    if familyRequired
      then optional (try (whereClauseItemsParser typeFamilyEqParser))
      else pure Nothing
  pure
    TypeFamilyDecl
      { typeFamilyDeclHeadForm = headForm,
        typeFamilyDeclExplicitFamilyKeyword = explicitFamilyKeyword,
        typeFamilyDeclHead = headType,
        typeFamilyDeclParams = params,
        typeFamilyDeclResultSig = resultSig,
        typeFamilyDeclEquations = equations
      }

-- | 'Aihc.Parser.Internal.Decl.typeFamilyHeadParser'.
typeFamilyHeadParser :: P (TypeHeadForm, Type, [TyVarBinder])
typeFamilyHeadParser = withSpan $ do
  binderHead <- declHeadParserWith (nameToUnqualified <$> typeFamilyOperatorParser)
  pure (`binderHeadToTypeFamilyHead` binderHead)

binderHeadToTypeFamilyHead :: SourceSpan -> BinderHead UnqualifiedName -> (TypeHeadForm, Type, [TyVarBinder])
binderHeadToTypeFamilyHead span' binderHead =
  case binderHead of
    PrefixBinderHead name params ->
      ( TypeHeadPrefix,
        TSourceSpan span' (TCon (qualifyName Nothing name) Unpromoted),
        params
      )
    InfixBinderHead lhs op rhs tailParams ->
      ( TypeHeadInfix,
        TSourceSpan span' (TInfix (binderTypeVar lhs) (qualifyName Nothing op) Unpromoted (binderTypeVar rhs)),
        [lhs, rhs] <> tailParams
      )
  where
    binderTypeVar binder = TVar (UnqualifiedName NameVarId (tyVarBinderName binder) (tyVarBinderSourceSpan binder))

-- | 'Aihc.Parser.Internal.Decl.typeFamilyResultSigParser'.
typeFamilyResultSigParser :: Bool -> P (Maybe TypeFamilyResultSig)
typeFamilyResultSigParser explicitFamily =
  optional (kindSigParser <|> namedSigParser)
  where
    kindSigParser = TypeFamilyKindSig <$> (expectedTok TkReservedDoubleColon *> typeParser)
    namedSigParser = do
      expectedTok TkReservedEquals
      result <- namedResultBinderParser
      mInjectivity <- optional typeFamilyInjectivityParser
      case mInjectivity of
        Just injectivity -> pure (TypeFamilyInjectiveSig result injectivity)
        Nothing
          | explicitFamily -> pure (TypeFamilyTyVarSig result)
          | otherwise -> failHere
    namedResultBinderParser =
      withSpan $
        ( do
            ident <- lowerIdentifierParser
            pure (\span' -> TyVarBinder span' ident Nothing TyVarBSpecified TyVarBVisible)
        )
          <|> ( do
                  expectedTok TkSpecialLParen
                  delimited $ do
                    ident <- lowerIdentifierParser
                    expectedTok TkReservedDoubleColon
                    kind <- typeParser
                    expectedTok TkSpecialRParen
                    pure (\span' -> TyVarBinder span' ident (Just kind) TyVarBSpecified TyVarBVisible)
              )

-- | 'Aihc.Parser.Internal.Decl.typeFamilyInjectivityParser'.
typeFamilyInjectivityParser :: P TypeFamilyInjectivity
typeFamilyInjectivityParser = withSpan $ do
  expectedTok TkReservedPipe
  result <- lowerIdentifierParser
  expectedTok TkReservedRightArrow
  determined <- some lowerIdentifierParser
  pure $ \span' ->
    TypeFamilyInjectivity
      { typeFamilyInjectivitySourceSpan = span',
        typeFamilyInjectivityResult = result,
        typeFamilyInjectivityDetermined = determined
      }

-- | 'Aihc.Parser.Internal.Decl.typeFamilyEqParser'.
typeFamilyEqParser :: P TypeFamilyEq
typeFamilyEqParser = withSpan $ do
  forallBinders <- explicitForallParser <|> pure []
  (headForm, lhs) <- typeFamilyLhsParser
  expectedTok TkReservedEquals
  rhs <- typeParser
  pure $ \span' ->
    TypeFamilyEq
      { typeFamilyEqSourceSpan = span',
        typeFamilyEqForall = forallBinders,
        typeFamilyEqHeadForm = headForm,
        typeFamilyEqLhs = lhs,
        typeFamilyEqRhs = rhs
      }

-- | 'Aihc.Parser.Internal.Decl.typeFamilyLhsParser'.
typeFamilyLhsParser :: P (TypeHeadForm, Type)
typeFamilyLhsParser = do
  lhs <- typeAppParser
  hasInfixTail <- optional (lookAhead typeInfixOperatorParser)
  case hasInfixTail of
    Just _ -> do
      rest <- many ((,) <$> typeInfixOperatorParser <*> typeAppParser)
      pure (TypeHeadInfix, foldInfixR buildInfixType lhs rest)
    Nothing -> pure (TypeHeadPrefix, lhs)
  where
    buildInfixType left ((op, promoted), right) = TInfix left op promoted right

-- | 'Aihc.Parser.Internal.Decl.dataFamilyDeclParser'.
dataFamilyDeclParser :: P Decl
dataFamilyDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordData
  varIdTok "family"
  head' <- typeDeclHeadParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  pure (DeclDataFamilyDecl DataFamilyDecl {dataFamilyDeclHead = head', dataFamilyDeclKind = kind})

-- | 'Aihc.Parser.Internal.Decl.typeFamilyInstParser'.
typeFamilyInstParser :: P Decl
typeFamilyInstParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordType
  expectedTok TkKeywordInstance
  DeclTypeFamilyInst <$> typeFamilyInstBodyParser

typeFamilyInstBodyParser :: P TypeFamilyInst
typeFamilyInstBodyParser = do
  forallBinders <- explicitForallParser <|> pure []
  (headForm, lhs) <- typeFamilyLhsParser
  expectedTok TkReservedEquals
  rhs <- typeParser
  pure
    TypeFamilyInst
      { typeFamilyInstForall = forallBinders,
        typeFamilyInstHeadForm = headForm,
        typeFamilyInstLhs = lhs,
        typeFamilyInstRhs = rhs
      }

-- | 'Aihc.Parser.Internal.Decl.dataFamilyInstParser'.
dataFamilyInstParser :: P Decl
dataFamilyInstParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordData
  expectedTok TkKeywordInstance
  forallBinders <- explicitForallParser <|> pure []
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructors, derivingClauses) <- gadtDataDeclParser <|> traditionalDataDeclParser
  pure $
    DeclDataFamilyInst
      DataFamilyInst
        { dataFamilyInstIsNewtype = False,
          dataFamilyInstForall = forallBinders,
          dataFamilyInstHead = head',
          dataFamilyInstKind = kind,
          dataFamilyInstConstructors = constructors,
          dataFamilyInstDeriving = derivingClauses
        }

-- | 'Aihc.Parser.Internal.Decl.newtypeFamilyInstParser'.
newtypeFamilyInstParser :: P Decl
newtypeFamilyInstParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordNewtype
  expectedTok TkKeywordInstance
  forallBinders <- explicitForallParser <|> pure []
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructor, derivingClauses) <- newtypeFamilyInstBodyParser
  pure $
    DeclDataFamilyInst
      DataFamilyInst
        { dataFamilyInstIsNewtype = True,
          dataFamilyInstForall = forallBinders,
          dataFamilyInstHead = head',
          dataFamilyInstKind = kind,
          dataFamilyInstConstructors = [constructor],
          dataFamilyInstDeriving = derivingClauses
        }

-- | 'Aihc.Parser.Internal.Decl.newtypeFamilyInstBodyParser'.
newtypeFamilyInstBodyParser :: P (DataConDecl, [DerivingClause])
newtypeFamilyInstBodyParser = gadtStyle <|> traditionalStyle
  where
    traditionalStyle = do
      expectedTok TkReservedEquals
      constructor <- dataConDeclParser
      derivingClauses <- many derivingClauseParser
      pure (constructor, derivingClauses)
    gadtStyle = do
      constructors <- gadtWhereClauseParser
      case constructors of
        [constructor] -> do
          derivingClauses <- many derivingClauseParser
          pure (constructor, derivingClauses)
        _ -> failHere

-- | 'Aihc.Parser.Internal.Decl.classTypeFamilyDeclParser'.
classTypeFamilyDeclParser :: P ClassDeclItem
classTypeFamilyDeclParser =
  withSpanAnn ClassItemSourceSpan $
    ClassItemTypeFamilyDecl <$> typeFamilyDeclBodyParser False <* classFamilyDeclEnd

-- | 'Aihc.Parser.Internal.Decl.classFamilyDeclEnd'.
classFamilyDeclEnd :: P ()
classFamilyDeclEnd = do
  next <- peekTokenKind
  guardP $
    case next of
      Nothing -> True
      Just TkSpecialSemicolon -> True
      Just TkSpecialRBrace -> True
      Just TkTHExpQuoteClose -> True
      Just TkEOF -> True
      Just _ -> False

-- | 'Aihc.Parser.Internal.Decl.classDataFamilyDeclParser'.
classDataFamilyDeclParser :: P ClassDeclItem
classDataFamilyDeclParser = withSpanAnn ClassItemSourceSpan $ do
  expectedTok TkKeywordData
  head' <- typeDeclHeadParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  classFamilyDeclEnd
  pure (ClassItemDataFamilyDecl DataFamilyDecl {dataFamilyDeclHead = head', dataFamilyDeclKind = kind})

-- | 'Aihc.Parser.Internal.Decl.classDefaultTypeInstParser''. The argument
-- is 'True' if the @instance@ keyword is required.
classDefaultTypeInstParser :: Bool -> P ClassDeclItem
classDefaultTypeInstParser requireInstance = withSpanAnn ClassItemSourceSpan $ do
  expectedTok TkKeywordType
  when requireInstance (expectedTok TkKeywordInstance)
  ClassItemDefaultTypeInst <$> typeFamilyInstBodyParser

-- | 'Aihc.Parser.Internal.Decl.instanceTypeFamilyInstParser'.
instanceTypeFamilyInstParser :: P InstanceDeclItem
instanceTypeFamilyInstParser = withSpanAnn InstanceItemSourceSpan $ do
  expectedTok TkKeywordType
  _ <- optionalTok TkKeywordInstance
  InstanceItemTypeFamilyInst <$> typeFamilyInstBodyParser

-- | 'Aihc.Parser.Internal.Decl.instanceDataFamilyInstParser' and
-- 'Aihc.Parser.Internal.Decl.instanceNewtypeFamilyInstParser'. The argument
-- is 'True' for @newtype@.
instanceDataFamilyInstParser :: Bool -> P InstanceDeclItem
instanceDataFamilyInstParser isNewtype = withSpanAnn InstanceItemSourceSpan $ do
  expectedTok (if isNewtype then TkKeywordNewtype else TkKeywordData)
  _ <- optionalTok TkKeywordInstance
  (_, head') <- typeFamilyLhsParser
  kind <- optionalTokThen TkReservedDoubleColon typeParser
  (constructors, derivingClauses) <-
    if isNewtype
      then (\(c, d) -> ([c], d)) <$> newtypeFamilyInstBodyParser
      else gadtDataDeclParser <|> traditionalDataDeclParser
  pure $
    InstanceItemDataFamilyInst
      DataFamilyInst
        { dataFamilyInstIsNewtype = isNewtype,
          dataFamilyInstForall = [],
          dataFamilyInstHead = head',
          dataFamilyInstKind = kind,
          dataFamilyInstConstructors = constructors,
          dataFamilyInstDeriving = derivingClauses
        }

-------------------------------------------------------------------------------
-- Pattern synonyms

-- | 'Aihc.Parser.Internal.Decl.patternSynonymParser'.
patternSynonymParser :: P Decl
patternSynonymParser = try patternSynonymSigDeclParser <|> patternSynonymDeclParser

patternSynonymSigDeclParser :: P Decl
patternSynonymSigDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordPattern
  names <- patSynNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  DeclPatSynSig names <$> typeSignatureParser

patSynNameParser :: P UnqualifiedName
patSynNameParser =
  constructorUnqualifiedNameParser
    <|> (nameToUnqualified <$> parens constructorOperatorParser)

patternSynonymDeclParser :: P Decl
patternSynonymDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordPattern
  (name, args) <- try infixLhs <|> recordOrPrefixLhs
  (dir, pat) <- dirAndPat
  pure (DeclPatSyn PatSynDecl {patSynDeclName = name, patSynDeclArgs = args, patSynDeclPat = pat, patSynDeclDir = dir})
  where
    infixLhs = do
      lhs <- lowerIdentifierParser
      op <- constructorOperatorParser
      rhs <- lowerIdentifierParser
      pure (nameToUnqualified op, PatSynInfixArgs lhs rhs)
    recordOrPrefixLhs = do
      name <- patSynNameParser
      mFields <- optional recordFields
      case mFields of
        Just fields -> pure (name, PatSynRecordArgs fields)
        Nothing -> do
          args <- many lowerIdentifierParser
          pure (name, PatSynPrefixArgs args)
    recordFields = do
      expectedTok TkSpecialLBrace
      braced (lowerIdentifierParser `sepEndBy` expectedTok TkSpecialComma <* expectedTok TkSpecialRBrace)
    dirAndPat =
      ( do
          expectedTok TkReservedEquals
          pat <- patternParser
          pure (PatSynBidirectional, pat)
      )
        <|> ( do
                expectedTok TkReservedLeftArrow
                pat <- patternParser
                mMatches <- optional (whereClauseItemsParser patSynWhereMatch)
                case mMatches of
                  Nothing -> pure (PatSynUnidirectional, pat)
                  Just matches -> pure (PatSynExplicitBidirectional matches, pat)
            )

-- | 'Aihc.Parser.Internal.Decl.patSynWhereMatch'.
patSynWhereMatch :: P Match
patSynWhereMatch = withSpan $ do
  (headForm, pats) <- try infixHead <|> try parenthesizedInfixHead <|> prefixHead
  rhs <- equationRhsParser
  pure $ \span' ->
    Match
      { matchSourceSpan = span',
        matchHeadForm = headForm,
        matchPats = pats,
        matchRhs = rhs
      }
  where
    prefixHead = do
      _ <- patSynNameParser
      pats <- many apatParser
      pure (MatchHeadPrefix, pats)
    infixHead = do
      lhsPat <- lpatParser
      _ <- constructorInfixOperatorNameParser
      rhsPat <- lpatParser
      pure (MatchHeadInfix, [lhsPat, rhsPat])
    parenthesizedInfixHead = do
      expectedTok TkSpecialLParen
      (lhsPat, rhsPat) <- delimited $ do
        lhsPat <- lpatParser
        _ <- constructorInfixOperatorNameParser
        rhsPat <- lpatParser
        expectedTok TkSpecialRParen
        pure (lhsPat, rhsPat)
      tailPats <- many apatParser
      pure (MatchHeadInfix, [lhsPat, rhsPat] <> tailPats)

-- | 'Aihc.Parser.Internal.Common.constructorInfixOperatorNameParser'.
constructorInfixOperatorNameParser :: P UnqualifiedName
constructorInfixOperatorNameParser = constructorOperatorUnqualifiedNameParser <|> backtick
  where
    backtick = do
      expectedTok TkSpecialBacktick
      op <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Decl.typeFamilyOperatorParser'.
typeFamilyOperatorParser :: P Name
typeFamilyOperatorParser = operatorNameParser <|> backtick
  where
    backtick = do
      expectedTok TkSpecialBacktick
      op <- constructorNameParser
      expectedTok TkSpecialBacktick
      pure op
