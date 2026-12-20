{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Decl
-- Description : Declarations for the flatparse parser
--
-- This module is a port of "Aihc.Parser.Internal.Decl". Each parser has the
-- name of the megaparsec parser that it copies, and it makes the same AST
-- with the same spans.
--
-- Ported: value declarations, type signatures, @data@, @newtype@, @class@,
-- @instance@, standalone @deriving@ and @default@ declarations. The other
-- declarations start with a keyword or a pragma that
-- "Aihc.Parser.Internal.Flat" does not accept, or the parser stops with
-- 'unsupported'.
module Aihc.Parser.Internal.Flat.Decl
  ( declParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import Aihc.Parser.Internal.Flat.Expr (equationRhsParser, exprParser, functionBindDecl, functionBindValue, functionHeadParser, startsWithTypeSig, typedBindingOrSignatureParser, typedSignaturePrefixParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Pattern (binderNameParser, operatorUnqualifiedNameParser, patternParser)
import Aihc.Parser.Internal.Flat.Type (arrowKindParser, contextItemsParserWith, forallTelescopeParser, typeAppParser, typeAtomParser, typeInfixParser, typeParser, typeSignatureParser)
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..))
import Aihc.Parser.Syntax
import Control.Applicative qualified as A
import Data.Char (isLower)
import Data.Maybe (fromMaybe, isNothing)
import Data.Text (Text)
import Data.Text qualified as T

-- | 'Aihc.Parser.Internal.Decl.declParser' and
-- 'Aihc.Parser.Internal.Decl.ordinaryDeclParser'.
declParser :: P Decl
declParser = do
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
      | nextTokKind == TkVarId "family" -> unsupported "data families"
      | nextTokKind == TkKeywordInstance -> unsupported "data instances"
      | otherwise -> dataDeclParser
    TkKeywordClass -> classDeclParser
    TkKeywordDefault -> defaultDeclParser
    TkKeywordDeriving -> standaloneDerivingDeclParser
    TkKeywordInstance -> instanceDeclParser
    TkKeywordNewtype
      | nextTokKind == TkKeywordInstance -> unsupported "newtype instances"
      | otherwise -> newtypeDeclParser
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
exprDeclParser :: P Decl
exprDeclParser = withSpanAnn DeclSourceSpan $ DeclSplice <$> exprParser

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
--
-- Missing: the @CTYPE@ pragma. "Aihc.Parser.Internal.Flat" does not accept
-- pragma tokens.
dataDeclParser :: P Decl
dataDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordData
  (context, typeHead, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (constructors, derivingClauses) <- gadtDataDeclParser <|> traditionalDataDeclParser
  pure $
    DeclData
      DataDecl
        { dataDeclCTypePragma = Nothing,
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
  (context, typeHead, inlineKind) <- declHeadPreferringInlineKind typeDeclHeadParser
  (constructor, derivingClauses) <- gadtStyleNewtypeDecl <|> traditionalStyleNewtypeDecl
  pure $
    DeclNewtype
      NewtypeDecl
        { newtypeDeclCTypePragma = Nothing,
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
declHeadWithOptionalContext :: P head -> P (Maybe [Type], head)
declHeadWithOptionalContext headParser =
  try ((,) . Just <$> (declContextParser <* expectedTok TkReservedDoubleArrow) <*> headParser)
    <|> ((Nothing,) <$> headParser)

-- | 'Aihc.Parser.Internal.Decl.declContextParser'.
declContextParser :: P [Type]
declContextParser = contextItemsParserWith typeParser typeAtomParser

-- | 'Aihc.Parser.Internal.Decl.contextPrefixDispatchList'.
contextPrefixDispatchList :: P [Type]
contextPrefixDispatchList = try (declContextParser <* expectedTok TkReservedDoubleArrow) <|> pure []

-- | 'Aihc.Parser.Internal.Decl.dataConDeclParser'.
dataConDeclParser :: P DataConDecl
dataConDeclParser = withSpanAnn DataConSourceSpan $ do
  (forallVars, context) <- dataConQualifiersParser
  tok <- peekToken
  case lexTokenKind tok of
    TkSpecialUnboxedLParen ->
      try (dataConInfixParser forallVars context)
        <|> unsupported "unboxed constructors"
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

-- | 'Aihc.Parser.Internal.Decl.dataConRecordOrPrefixParser'.
dataConRecordOrPrefixParser :: [TyVarBinder] -> [Type] -> P DataConDecl
dataConRecordOrPrefixParser forallVars context = do
  name <- constructorUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
  mRecordFields <- optional (try recordFieldsParserAfterLayoutSemicolon)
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
      recordFieldsParser
        <|> (layoutSemicolon >>= guardP >> recordFieldsParser)

-- | 'Aihc.Parser.Internal.Decl.dataConInfixParser'.
dataConInfixParser :: [TyVarBinder] -> [Type] -> P DataConDecl
dataConInfixParser forallVars context = do
  lhs <- infixConstructorArgParser
  op <- constructorOperatorUnqualifiedNameParser <|> backtickConstructorUnqualifiedParser
  InfixCon forallVars context lhs op <$> infixConstructorArgParser
  where
    backtickConstructorUnqualifiedParser = do
      expectedTok TkSpecialBacktick
      name <- constructorUnqualifiedNameParser
      expectedTok TkSpecialBacktick
      pure name

-- | 'Aihc.Parser.Internal.Decl.recordFieldsParser'.
recordFieldsParser :: P [FieldDecl]
recordFieldsParser = do
  expectedTok TkSpecialLBrace
  delimited (recordFieldDeclParser `sepEndBy` expectedTok TkSpecialComma <* expectedTok TkSpecialRBrace)

-- | 'Aihc.Parser.Internal.Decl.recordFieldDeclParser'.
--
-- Missing: the multiplicity of a field. "Aihc.Parser.Internal.Flat" does not
-- accept its @%@ token.
recordFieldDeclParser :: P FieldDecl
recordFieldDeclParser = withSpan $ do
  names <- binderNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  fieldTy <- bangTypeParserWith typeParser
  pure $ \span' ->
    FieldDecl
      { fieldSourceSpan = span',
        fieldNames = names,
        fieldMultiplicity = Nothing,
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
--
-- Missing: the @UNPACK@ pragmas.
bangTypeParserWith :: P Type -> P BangType
bangTypeParserWith typeP = withSpan $ do
  strict <- optionalTok TkPrefixBang
  isLazy <- optionalTok TkPrefixTilde
  ty <- typeP
  pure $ \span' ->
    BangType
      { bangSourceSpan = span',
        bangPragmas = [],
        bangStrict = strict,
        bangLazy = isLazy,
        bangType = ty
      }

-- | 'Aihc.Parser.Internal.Decl.constructorOperatorParser'.
constructorOperatorParser :: P Name
constructorOperatorParser =
  symbolic <|> backtickConstructorIdentifierParser
  where
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op)
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":")
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op)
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
gadtConDeclParser = withSpanAnn DataConSourceSpan $ do
  names <- gadtConNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  forallBinders <- many forallTelescopeParser
  context <- contextPrefixDispatchList
  GadtCon forallBinders context names <$> (gadtRecordBodyParser <|> gadtPrefixBodyParser)
  where
    gadtConNameParser =
      constructorUnqualifiedNameParser
        <|> parens constructorOperatorUnqualifiedNameParser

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
  forallBinders <- optional explicitForallParser
  (context, derivingHead) <- declHeadWithOptionalContext typeInfixParser
  pure $
    DeclStandaloneDeriving
      StandaloneDerivingDecl
        { standaloneDerivingStrategy = strategy,
          standaloneDerivingPragmas = [],
          standaloneDerivingWarning = Nothing,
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
          TkVarSym op -> Just (mkUnqualifiedNameAt tok NameVarSym op)
          TkConSym op -> Just (mkUnqualifiedNameAt tok NameConSym op)
          TkReservedAt -> Just (mkUnqualifiedNameAt tok NameVarSym "@")
          _ -> Nothing
    backtickIdentifier = do
      expectedTok TkSpecialBacktick
      op <- tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just (mkUnqualifiedNameAt tok NameVarId ident)
          TkConId ident -> Just (mkUnqualifiedNameAt tok NameConId ident)
          _ -> Nothing
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Decl.classHeadParser'.
classHeadParser :: P (BinderHead UnqualifiedName)
classHeadParser = declHeadParserWith (nameToUnqualified <$> typeFamilyOperatorParser)
  where
    typeFamilyOperatorParser = symbolic <|> backtickIdentifier
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just (mkNameAt tok Nothing NameVarSym op)
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op)
          TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op)
          TkReservedAt -> Just (mkNameAt tok Nothing NameVarSym "@")
          _ -> Nothing
    backtickIdentifier = do
      expectedTok TkSpecialBacktick
      op <- constructorNameParser
      expectedTok TkSpecialBacktick
      pure op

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
  items <- whereClauseItemsParser classDeclItemParser <|> pure []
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
whereClauseItemsParser :: P a -> P [a]
whereClauseItemsParser itemParser = do
  expectedTok TkKeywordWhere
  bracedSemiSep BlockStrict itemParser <|> plainSemiSep1 itemParser <|> pure []

-- | 'Aihc.Parser.Internal.Decl.classDeclItemParser'.
--
-- Missing: pragmas, fixity declarations and associated types. Each starts
-- with a token that "Aihc.Parser.Internal.Flat" does not accept.
classDeclItemParser :: P ClassDeclItem
classDeclItemParser = do
  (tokKind, _) <- lookAhead peekTwoTokenKinds
  typeSigPrefix <- startsWithTypeSig
  case tokKind of
    TkKeywordData -> unsupported "associated data families"
    TkKeywordDefault -> classDefaultSigItemParser
    _
      | typeSigPrefix -> typeSigItemParser ClassItemSourceSpan ClassItemTypeSig
      | otherwise -> valueItemParser ClassItemSourceSpan ClassItemDefault

classDefaultSigItemParser :: P ClassDeclItem
classDefaultSigItemParser = withSpanAnn ClassItemSourceSpan $ do
  expectedTok TkKeywordDefault
  name <- binderNameParser
  expectedTok TkReservedDoubleColon
  ClassItemDefaultSig name <$> typeSignatureParser

-- | 'Aihc.Parser.Internal.Decl.instanceDeclParser'.
--
-- Missing: the overlap and warning pragmas.
instanceDeclParser :: P Decl
instanceDeclParser = withSpanAnn DeclSourceSpan $ do
  expectedTok TkKeywordInstance
  forallBinders <- optional explicitForallParser
  (context, instanceHead) <- declHeadWithOptionalContext typeInfixParser
  items <- whereClauseItemsParser instanceDeclItemParser <|> pure []
  pure $
    DeclInstance
      InstanceDecl
        { instanceDeclPragmas = [],
          instanceDeclWarning = Nothing,
          instanceDeclForall = fromMaybe [] forallBinders,
          instanceDeclContext = fromMaybe [] context,
          instanceDeclHead = instanceHead,
          instanceDeclItems = items
        }

-- | 'Aihc.Parser.Internal.Decl.instanceDeclItemParser'.
--
-- Missing: pragmas, fixity declarations and associated types.
instanceDeclItemParser :: P InstanceDeclItem
instanceDeclItemParser = do
  tok <- peekToken
  typeSigPrefix <- startsWithTypeSig
  case lexTokenKind tok of
    TkKeywordData -> unsupported "associated data instances"
    TkKeywordNewtype -> unsupported "associated newtype instances"
    _
      | typeSigPrefix -> typeSigItemParser InstanceItemSourceSpan InstanceItemTypeSig
      | otherwise -> valueItemParser InstanceItemSourceSpan InstanceItemBind

typeSigItemParser :: (SourceSpan -> a -> a) -> ([UnqualifiedName] -> Type -> a) -> P a
typeSigItemParser ann ctor = withSpanAnn ann $ uncurry ctor <$> typedSignaturePrefixParser typeSignatureParser

valueItemParser :: (SourceSpan -> a -> a) -> (ValueDecl -> a) -> P a
valueItemParser ann ctor = withSpan $ do
  (headForm, name, pats) <- functionHeadParser
  (\rhs span' -> ann span' (ctor (functionBindValue span' headForm name pats rhs))) <$> equationRhsParser

-------------------------------------------------------------------------------
-- Names

constructorUnqualifiedNameParser :: P UnqualifiedName
constructorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just (mkUnqualifiedNameAt tok NameConId ident)
      _ -> Nothing

constructorOperatorUnqualifiedNameParser :: P UnqualifiedName
constructorOperatorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConSym op -> Just (mkUnqualifiedNameAt tok NameConSym op)
      TkReservedColon -> Just (mkUnqualifiedNameAt tok NameConSym ":")
      _ -> Nothing

constructorNameParser :: P Name
constructorNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just (mkNameAt tok Nothing NameConId ident)
      TkQConId modName ident -> Just (mkNameAt tok (Just modName) NameConId ident)
      _ -> Nothing

varIdTok :: Text -> P ()
varIdTok expected =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident | ident == expected -> Just ()
      _ -> Nothing
