{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Expr
-- Description : Expressions for the flat parser
--
-- This module is a port of "Aihc.Parser.Internal.Expr". Each parser has the
-- name of the megaparsec parser that it copies, and it makes the same AST
-- with the same spans.
--
-- It also has a port of "Aihc.Parser.Internal.Cmd", the commands of the
-- arrow notation.
module Aihc.Parser.Internal.Flat.Expr
  ( exprParser,
    atomExprParser,
    equationRhsParser,
    functionHeadParser,
    functionBindDecl,
    functionBindValue,
    typedSignaturePrefixParser,
    startsWithTypeSig,
    typedBindingOrSignatureParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import {-# SOURCE #-} Aihc.Parser.Internal.Flat.Decl (declParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Pattern (apatParser, binderNameParser, caseAltPatternParser, checkPattern, isConLikeName, nPlusKOrPatParser, patParser, patternParser)
import Aihc.Parser.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenSpan, lexTokenText)
import Aihc.Parser.Internal.Flat.Type (typeAtomParser, typeParser, typeSignatureParser)
import Aihc.Parser.Internal.Testing (LexTokenKind (..))
import Aihc.Parser.Syntax
import Control.Monad (when)
import Data.Maybe (fromMaybe, isJust, isNothing)
import Data.Text (Text)

-- | 'Aihc.Parser.Internal.Expr.exprParser'.
exprParser :: P Expr
exprParser = exprParserWithTypeSigParser typeSignatureParser

-- | 'Aihc.Parser.Internal.Expr.exprParserWithTypeSigParser'.
exprParserWithTypeSigParser :: P Type -> P Expr
exprParserWithTypeSigParser typeSigParser = withSCCPragmas $ do
  base <- exprInfixChainParser lexpParser
  mType <- optionalTokThen TkReservedDoubleColon typeSigParser
  pure (maybe base (ETypeSig base) mType)

-- | 'Aihc.Parser.Internal.Expr.withSCCPragmas'.
withSCCPragmas :: P Expr -> P Expr
withSCCPragmas parser =
  withPragma sccPragma $ \case
    Just pragma -> EPragma pragma <$> withSCCPragmas parser
    Nothing -> parser

-- | 'Aihc.Parser.Internal.Expr.exprCoreParserWithoutTypeSig'.
exprCoreParserWithoutTypeSig :: P Expr
exprCoreParserWithoutTypeSig = withSCCPragmas (exprInfixChainParser lexpParser)

-- | 'Aihc.Parser.Internal.Expr.getSCCPragma'.
sccPragma :: Pragma -> Maybe Pragma
sccPragma p =
  case pragmaType p of
    PragmaSCC _ -> Just p
    _ -> Nothing

-- | 'Aihc.Parser.Internal.Expr.maybeViewPattern'.
maybeViewPattern :: Expr -> P Expr
maybeViewPattern lhs = do
  hasArrow <- optionalTok TkReservedRightArrow
  if hasArrow
    then EViewPat lhs <$> texprParser
    else pure lhs

-- | 'Aihc.Parser.Internal.Expr.texprParser'.
texprParser :: P Expr
texprParser = withSCCPragmas (exprParser >>= maybeViewPattern)

-- | 'Aihc.Parser.Internal.Expr.exprInfixChainParser'.
exprInfixChainParser :: P Expr -> P Expr
exprInfixChainParser lexp = do
  lhs <- lexp
  rest <- many infixOperatorAndOperand
  pure (foldInfixL buildInfix lhs rest)
  where
    infixOperatorAndOperand = do
      mKind <- peekTokenKind
      case mKind of
        Just kind
          | startsInfixOperator kind ->
              (,) <$> infixOperatorParser <*> region "after infix operator" lexp
        _ -> failHere
{-# INLINE exprInfixChainParser #-}

buildInfix :: Expr -> (Name, Expr) -> Expr
buildInfix lhs (op, rhs) = EInfix lhs op rhs

-- | 'Aihc.Parser.Internal.Common.infixOperatorParser'.
infixOperatorParser :: P Name
infixOperatorParser =
  label "operator" $
    symbolicOperatorParser <||> backtickIdentifierOperatorParser
  where
    symbolicOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkNameAt tok Nothing NameVarSym op
          TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
          TkPrefixPercent -> Just $! mkNameAt tok Nothing NameVarSym "%"
          TkQVarSym modName op -> Just $! mkNameAt tok (Just modName) NameVarSym op
          TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
          TkMinusOperator -> Just $! mkNameAt tok Nothing NameVarSym "-"
          TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
          _ -> Nothing

    backtickIdentifierOperatorParser =
      expectedTok TkSpecialBacktick *> tokenSatisfy identifierName <* expectedTok TkSpecialBacktick

-- | 'Aihc.Parser.Internal.Expr.AtomContext'. On the left side of an arrow
-- tail (@-<@ or @-<<@), @proc@ does not start an expression at the level of
-- @lexp@ or of an atom.
data AtomContext
  = NormalExprAtom
  | CmdArrAppLhsAtom
  deriving (Eq)

-- | 'Aihc.Parser.Internal.Expr.lexpParser'.
lexpParser :: P Expr
lexpParser = lexpParserWith NormalExprAtom

-- | 'Aihc.Parser.Internal.Expr.lexpParserWith'.
lexpParserWith :: AtomContext -> P Expr
lexpParserWith atomContext = withSCCPragmas (lexpBaseParser atomContext)

lexpBaseParser :: AtomContext -> P Expr
lexpBaseParser atomContext = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    kind
      | Just blockParser <- lexpBlockParserForToken atomContext kind ->
          blockOrAppParser blockParser (appExprParserWithToken atomContext tok)
    TkVarSym "-" -> negateOrApp
    TkMinusOperator -> negateOrApp
    TkPrefixMinus -> negateOrApp
    _ -> appExprParserWithToken atomContext tok
  where
    negateOrApp = try negateExprParser <|> appExprParserWith atomContext

-- | 'Aihc.Parser.Internal.Expr.blockOrAppParser'.
blockOrAppParser :: P Expr -> P Expr -> P Expr
blockOrAppParser blockParser appParser = do
  blockArgsEnabled <- isExtensionEnabled BlockArguments
  if blockArgsEnabled then appParser else blockParser

-- | 'Aihc.Parser.Internal.Expr.lexpBlockParser'.
lexpBlockParser :: P Expr
lexpBlockParser = do
  tok <- peekTokenOf "expression"
  fromMaybe (failExpecting "expression") (lexpBlockParserForToken NormalExprAtom (lexTokenKind tok))

lexpBlockParserForToken :: AtomContext -> LexTokenKind -> Maybe (P Expr)
lexpBlockParserForToken atomContext kind =
  case kind of
    TkKeywordProc | atomContext == NormalExprAtom -> Just procExprParser
    TkKeywordIf -> Just ifExprParser
    TkKeywordDo -> Just doExprParser
    TkKeywordMdo -> Just mdoExprParser
    TkQualifiedDo {} -> Just qualifiedDoExprParser
    TkQualifiedMdo {} -> Just qualifiedMdoExprParser
    TkKeywordCase -> Just caseExprParser
    TkKeywordLet -> Just letExprParser
    TkReservedBackslash -> Just lambdaExprParser
    _ -> Nothing

-- | 'Aihc.Parser.Internal.Expr.ifExprParser'.
ifExprParser :: P Expr
ifExprParser = do
  ifKeyword
  -- The layout algorithm opens a multi-way if block only when @|@ comes
  -- directly after @if@. A pragma between them stops this.
  next <- peekRawTokenKind
  case next of
    Just TkReservedPipe -> multiWayIfExprParser
    _ -> do
      visible <- peekTokenKind
      case visible of
        Just TkSpecialLBrace -> bracedMultiWayIfExprParser
        _ -> classicIfExprParser

-- | 'Aihc.Parser.Internal.Expr.multiWayIfExprParser' with explicit braces.
-- The span starts at the @{@ token.
--
-- The layout algorithm sees no @|@ after @if@, thus it counts the @if@ as a
-- classic @if@ in the nearest block that a @do@ after @then@ or @else@
-- opened. No @else@ comes to stop the count. This parser does not follow
-- that count. The count has an effect only on a @then@ or @else@ at the
-- indentation of the block: with the count, the layout algorithm puts a
-- virtual @;@ before the token, not a virtual @}@. The block ends at that
-- token in the two cases, because no statement starts with it. A classic
-- @if@ in the block takes the token after a virtual @;@, but this parser
-- counts such an @if@.
bracedMultiWayIfExprParser :: P Expr
bracedMultiWayIfExprParser =
  withSpanAnn ESourceSpan $ do
    expectedTok TkSpecialLBrace
    alts <- braced (some multiWayIfAlternative <* expectedTok TkSpecialRBrace)
    pure (EMultiWayIf alts)

-- | 'Aihc.Parser.Internal.Expr.multiWayIfExprParser'.
--
-- Call it after @if@, when the next token is @|@. The span starts at
-- @if@: the megaparsec parser takes a virtual @{@ first, and the span of the
-- virtual @{@ is that of the @if@ token.
multiWayIfExprParser :: P Expr
multiWayIfExprParser = do
  i <- tokIndex
  alts <- multiWayIfBlock (some multiWayIfAlternative)
  span' <- spanFrom (i - 1)
  pure (ESourceSpan span' (EMultiWayIf alts))

-- | 'Aihc.Parser.Internal.Expr.multiWayIfAlternative'. See
-- 'guardedRhsParser' for the guards.
multiWayIfAlternative :: P (GuardedRhs Expr)
multiWayIfAlternative = withSpan $ do
  expectedTok TkReservedPipe
  first <- guardQualifierParser RhsArrowCase
  rest <- many (expectedTok TkSpecialComma *> guardQualifierParser RhsArrowCase)
  expectedTok TkReservedRightArrow
  body <- exprParser
  pure $ \span' ->
    GuardedRhs
      { guardedRhsSourceSpan = span',
        guardedRhsGuards = first : rest,
        guardedRhsBody = body
      }

-- | 'Aihc.Parser.Internal.Expr.classicIfExprParser'. The span starts after
-- @if@, as in the megaparsec parser.
classicIfExprParser :: P Expr
classicIfExprParser = withSpanAnn ESourceSpan $ do
  (cond, yes) <- withClassicIf $ do
    cond <- exprParser
    skipSemicolons
    expectedTok TkKeywordThen
    yes <- exprParser
    skipSemicolons
    expectedTok TkKeywordElse
    pure (cond, yes)
  EIf cond yes <$> exprParser

-- | 'Aihc.Parser.Internal.Expr.caseExprParser'.
caseExprParser :: P Expr
caseExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkKeywordCase
  scrutinee <- region "while parsing case expression" exprParser
  expectedTok TkKeywordOf
  ECase scrutinee <$> bracedSemiSep BlockCaseAlts caseAltParser

-- | 'Aihc.Parser.Internal.Expr.lambdaExprParser'. The token after the
-- backslash selects the form. The megaparsec parser tries the forms in
-- sequence, but each form fails without consuming a token unless its first
-- token is there.
lambdaExprParser :: P Expr
lambdaExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkReservedBackslash
  -- The layout algorithm opens a block of alternatives only when @case@ or
  -- @cases@ comes directly after the backslash. After a pragma, the
  -- alternatives must be in braces.
  rawNext <- peekRawTokenKind
  let afterPragma = case rawNext of
        Just (TkPragma _) -> True
        _ -> False
      alternatives :: P a -> P [a]
      alternatives item = do
        when afterPragma $ nextTokenIs TkSpecialLBrace >>= guardP
        bracedSemiSep BlockCaseAlts item
  next <- peekTokenKind
  case next of
    Just TkKeywordCase -> do
      expectedTok TkKeywordCase
      ELambdaCase <$> alternatives caseAltParser
    Just (TkVarId "cases") -> do
      lambdaCaseEnabled <- isExtensionEnabled LambdaCase
      if lambdaCaseEnabled
        then do
          expectedTok (TkVarId "cases")
          ELambdaCases <$> alternatives lambdaCaseAltParser
        else lambdaPatsParser
    _ -> lambdaPatsParser
  where
    lambdaPatsParser = do
      pats <- some apatParser
      expectedTok TkReservedRightArrow
      ELambdaPats pats <$> region "while parsing lambda body" exprParser

-- | 'Aihc.Parser.Internal.Expr.lambdaCaseAltParser'.
lambdaCaseAltParser :: P LambdaCaseAlt
lambdaCaseAltParser = label "case alternative" $ withSpan $ do
  pats <- many apatParser
  rhs <- rhsParser
  pure $ \span' ->
    LambdaCaseAlt
      { lambdaCaseAltSourceSpan = span',
        lambdaCaseAltPats = pats,
        lambdaCaseAltRhs = rhs
      }

-- | 'Aihc.Parser.Internal.Expr.caseAltParser'.
caseAltParser :: P (CaseAlt Expr)
caseAltParser = label "case alternative" $ withSpan $ do
  pat <- caseAltPatternParser
  rhs <- rhsParser
  pure $ \span' ->
    CaseAlt
      { caseAltSourceSpan = span',
        caseAltPattern = pat,
        caseAltRhs = rhs
      }

-- | 'Aihc.Parser.Internal.Expr.rhsParser': the right-hand side of a case
-- alternative.
rhsParser :: P (Rhs Expr)
rhsParser = rhsParserWithArrow RhsArrowCase

-- | 'Aihc.Parser.Internal.Expr.equationRhsParser'.
equationRhsParser :: P (Rhs Expr)
equationRhsParser = rhsParserWithArrow RhsArrowEquation

data RhsArrowKind = RhsArrowCase | RhsArrowEquation

rhsStart :: RhsArrowKind -> Text
rhsStart RhsArrowCase = "'->' or '|'"
rhsStart RhsArrowEquation = "'=' or '|'"

rhsContext :: RhsArrowKind -> Text
rhsContext RhsArrowCase = "while parsing case alternative right-hand side"
rhsContext RhsArrowEquation = "while parsing equation right-hand side"

rhsArrowTok :: RhsArrowKind -> P ()
rhsArrowTok RhsArrowCase = expectedTok TkReservedRightArrow
rhsArrowTok RhsArrowEquation = expectedTok TkReservedEquals

-- | 'Aihc.Parser.Internal.Expr.rhsParserWithBodyParser'.
rhsParserWithArrow :: RhsArrowKind -> P (Rhs Expr)
rhsParserWithArrow arrowKind = rhsParserWithBodyParser arrowKind exprParser

-- | 'Aihc.Parser.Internal.Expr.rhsParserWithBodyParser'.
{-# INLINE rhsParserWithBodyParser #-}
rhsParserWithBodyParser :: RhsArrowKind -> P body -> P (Rhs body)
rhsParserWithBodyParser arrowKind bodyParser = do
  tok <- peekTokenOf (rhsStart arrowKind)
  case (lexTokenKind tok, arrowKind) of
    (TkReservedPipe, _) -> guardedRhssParser arrowKind bodyParser
    (TkReservedRightArrow, RhsArrowCase) -> unguardedRhsParser arrowKind bodyParser
    (TkReservedEquals, RhsArrowEquation) -> unguardedRhsParser arrowKind bodyParser
    _ -> failExpecting (rhsStart arrowKind)

{-# INLINE unguardedRhsParser #-}
unguardedRhsParser :: RhsArrowKind -> P body -> P (Rhs body)
unguardedRhsParser arrowKind bodyParser = withSpan $ do
  rhsArrowTok arrowKind
  body <- region (rhsContext arrowKind) bodyParser
  whereDecls <- optional whereClauseParser
  pure (\span' -> UnguardedRhs span' body whereDecls)

{-# INLINE guardedRhssParser #-}
guardedRhssParser :: RhsArrowKind -> P body -> P (Rhs body)
guardedRhssParser arrowKind bodyParser = withSpan $ do
  grhss <- some (guardedRhsParser arrowKind bodyParser)
  whereDecls <- optional whereClauseParser
  pure (\span' -> GuardedRhss span' grhss whereDecls)

-- | 'Aihc.Parser.Internal.Expr.guardedRhsParserWithBodyParser'.
--
-- The megaparsec parser separates the guards with 'layoutSepBy1'. Its
-- fallback closes an implicit layout block and tries the comma again. That
-- second try always fails, because the virtual @}@ comes before the comma.
-- Thus a plain list of guards gives the same result.
{-# INLINE guardedRhsParser #-}
guardedRhsParser :: RhsArrowKind -> P body -> P (GuardedRhs body)
guardedRhsParser arrowKind bodyParser = withSpan $ do
  expectedTok TkReservedPipe
  first <- guardQualifierParser arrowKind
  rest <- many (expectedTok TkSpecialComma *> guardQualifierParser arrowKind)
  rhsArrowTok arrowKind
  body <- region (rhsContext arrowKind) bodyParser
  pure $ \span' ->
    GuardedRhs
      { guardedRhsSourceSpan = span',
        guardedRhsGuards = first : rest,
        guardedRhsBody = body
      }

-- | 'Aihc.Parser.Internal.Expr.guardQualifierParser'.
guardQualifierParser :: RhsArrowKind -> P GuardQualifier
guardQualifierParser arrowKind = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkKeywordLet -> try guardLetParser <|> guardBindOrExprParser arrowKind
    _ -> guardBindOrExprParser arrowKind

-- | 'Aihc.Parser.Internal.Expr.guardBindOrExprParser'.
guardBindOrExprParser :: RhsArrowKind -> P GuardQualifier
guardBindOrExprParser arrowKind =
  withSpanAnn GuardSourceSpan $
    exprOrPatternBindParser (guardExprParser arrowKind) exprParser GuardPat GuardExpr

-- | 'Aihc.Parser.Internal.Expr.guardExprParser'. An equation guard can
-- have a type signature, a case guard cannot.
guardExprParser :: RhsArrowKind -> P Expr
guardExprParser RhsArrowEquation = exprParserWithTypeSigParser typeParser
guardExprParser RhsArrowCase = exprCoreParserWithoutTypeSig

-- | 'Aihc.Parser.Internal.Expr.guardLetParser'.
guardLetParser :: P GuardQualifier
guardLetParser = withSpanAnn GuardSourceSpan $ GuardLet <$> parseLetDeclsStmtParser

-- | 'Aihc.Parser.Internal.Expr.letExprParser'.
letExprParser :: P Expr
letExprParser = withSpanAnn ESourceSpan $ do
  decls <- parseLetDeclsParser
  expectedTok TkKeywordIn
  ELetDecls decls <$> exprParser

-- | 'Aihc.Parser.Internal.Expr.parseLetDeclsParser'.
parseLetDeclsParser :: P [Decl]
parseLetDeclsParser = expectedTok TkKeywordLet *> bracedDeclsMaybeEmpty

-- | 'Aihc.Parser.Internal.Expr.parseLetDeclsStmtParser'.
parseLetDeclsStmtParser :: P [Decl]
parseLetDeclsStmtParser = do
  decls <- parseLetDeclsParser
  next <- peekTokenKind
  case next of
    Just TkKeywordIn -> failHere
    _ -> pure decls

-- | 'Aihc.Parser.Internal.Expr.bracedDeclsMaybeEmpty'.
bracedDeclsMaybeEmpty :: P [Decl]
bracedDeclsMaybeEmpty = concat <$> bracedSemiSep BlockStrict (afterCommentPragmas pragmaDecl localDeclsParser)
  where
    pragmaDecl pragmaSpan = DeclSourceSpan pragmaSpan . DeclPragma

-- | 'Aihc.Parser.Internal.Expr.whereClauseParser'.
whereClauseParser :: P [Decl]
whereClauseParser = do
  expectedTok TkKeywordWhere
  bracedDeclsMaybeEmpty

-- | 'Aihc.Parser.Internal.Expr.localDeclsParser'.
localDeclsParser :: P Decl
localDeclsParser = do
  typeSigPrefix <- startsWithTypeSig
  pragmaDeclParser
    <|> implicitParamDeclParser
    <|> fixityDeclParser
    <|> (if typeSigPrefix then localTypeSigDeclsParser else failHere)
    <|> localFunctionDeclParser
    <|> localPatternDeclParser

-- | 'Aihc.Parser.Internal.Expr.implicitParamDeclParser'.
implicitParamDeclParser :: P Decl
implicitParamDeclParser = withSpanAnn DeclSourceSpan $ do
  name <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkImplicitParam ident -> Just ident
      _ -> Nothing
  expectedTok TkReservedEquals
  rhsExpr <- exprParser
  whereDecls <- optional whereClauseParser
  pure (DeclImplicitParam name rhsExpr whereDecls)

-- | 'Aihc.Parser.Internal.Expr.localTypeSigDeclsParser'.
localTypeSigDeclsParser :: P Decl
localTypeSigDeclsParser =
  withSpanAnn DeclSourceSpan $
    typedBindingOrSignatureParser typeParser

-- | 'Aihc.Parser.Internal.Common.startsWithTypeSig': does the input start
-- with @name1, name2, ... ::@?
--
-- The megaparsec parser also tries an operator in parentheses with a
-- smaller set of operators. That branch can never run, because the first
-- branch consumes the parenthesis.
startsWithTypeSig :: P Bool
startsWithTypeSig = do
  found <- optional . try . lookAhead $ do
    _ <- binderNameParser `sepBy1` expectedTok TkSpecialComma
    expectedTok TkReservedDoubleColon
  pure (isJust found)

-- | 'Aihc.Parser.Internal.Common.typedSignaturePrefixParser'.
typedSignaturePrefixParser :: P Type -> P ([UnqualifiedName], Type)
typedSignaturePrefixParser typeSigParser = do
  names <- binderNameParser `sepBy1` expectedTok TkSpecialComma
  expectedTok TkReservedDoubleColon
  ty <- typeSigParser
  pure (names, ty)

-- | 'Aihc.Parser.Internal.Common.typedBindingOrSignatureParser' with the
-- binding of 'Aihc.Parser.Internal.Expr.localTypeSigDeclsParser' and
-- 'Aihc.Parser.Internal.Decl.typeSigOrPatternTypeSigDeclParser'. The two
-- bindings are the same.
typedBindingOrSignatureParser :: P Type -> P Decl
typedBindingOrSignatureParser typeSigParser = do
  (names, ty) <- typedSignaturePrefixParser typeSigParser
  nextKind <- peekTokenKind
  if nextKind == Just TkReservedEquals || nextKind == Just TkReservedPipe
    then case names of
      [name] ->
        DeclValue . PatternBind NoMultiplicityTag (PTypeSig (binderPattern name) ty) <$> equationRhsParser
      _ -> failHere
    else pure (DeclTypeSig names ty)
  where
    -- 'Aihc.Parser.Internal.Common.typedBinderPattern'.
    binderPattern name
      | isConLikeName conName = PCon conName [] []
      | otherwise = PVar name
      where
        conName = qualifyName Nothing name

-- | 'Aihc.Parser.Internal.Expr.localFunctionDeclParser'.
localFunctionDeclParser :: P Decl
localFunctionDeclParser = withSpan $ do
  (headForm, name, pats) <- try $ do
    headParts <- functionHeadParser
    _ <- lookAhead (expectedTok TkReservedEquals <|> expectedTok TkReservedPipe)
    pure headParts
  (\rhs span' -> DeclSourceSpan span' (functionBindDecl span' headForm name pats rhs)) <$> equationRhsParser

-- | 'Aihc.Parser.Internal.Expr.localPatternDeclParser'.
localPatternDeclParser :: P Decl
localPatternDeclParser = withSpanAnn DeclSourceSpan $ do
  linearEnabled <- isExtensionEnabled LinearTypes
  multTag <-
    if linearEnabled
      then try localMultiplicityTagParser <|> pure NoMultiplicityTag
      else pure NoMultiplicityTag
  pat <- patternParser
  DeclValue . PatternBind multTag pat <$> equationRhsParser

-- | 'Aihc.Parser.Internal.Expr.localMultiplicityTagParser'.
localMultiplicityTagParser :: P MultiplicityTag
localMultiplicityTagParser = do
  expectedTok TkPrefixPercent
  kind <- peekTokenKind
  case kind of
    Just (TkInteger 1 _) -> LinearMultiplicityTag <$ anySingle
    _ -> ExplicitMultiplicityTag <$> typeAtomParser

-- | 'Aihc.Parser.Internal.Common.functionHeadParserWith' with 'patParser'
-- and 'apatParser'.
functionHeadParser :: P (MatchHeadForm, UnqualifiedName, [Pattern])
functionHeadParser = do
  (firstKind, secondKind) <- lookAhead peekTwoTokenKinds
  case firstKind of
    TkVarId {}
      | startsPrefixHead secondKind -> prefixHeadParser
      | otherwise -> try infixHeadParser <|> prefixHeadParser
    TkSpecialLParen ->
      try parenthesizedInfixHeadParser
        <|> try infixHeadParser
        <|> prefixHeadParser
    _ -> infixHeadParser
  where
    startsPrefixHead kind =
      case kind of
        TkVarId {} -> True
        TkConId {} -> True
        TkQConId {} -> True
        TkInteger {} -> True
        TkFloat {} -> True
        TkChar {} -> True
        TkCharHash {} -> True
        TkString {} -> True
        TkStringHash {} -> True
        TkSpecialLParen -> True
        TkSpecialUnboxedLParen -> True
        TkSpecialLBracket -> True
        TkKeywordUnderscore -> True
        TkPrefixBang -> True
        TkPrefixTilde -> True
        TkPrefixMinus -> True
        TkQuasiQuote {} -> True
        TkTypeApp -> True
        TkReservedEquals -> True
        TkReservedPipe -> True
        _ -> False

    prefixHeadParser = do
      name <- functionBinderNameParser
      pats <- many apatParser
      pure (MatchHeadPrefix, name, pats)

    infixHeadParser = do
      lhsPat <- patParser
      op <- infixOperatorNameParser
      rhsPat <- patParser
      pure (MatchHeadInfix, op, [lhsPat, rhsPat])

    parenthesizedInfixHeadParser = do
      expectedTok TkSpecialLParen
      (lhsPat, op, rhsPat) <- delimited $ do
        lhsPat <- patParser
        op <- infixOperatorNameParser
        rhsPat <- patParser
        expectedTok TkSpecialRParen
        pure (lhsPat, op, rhsPat)
      tailPats <- many apatParser
      nPlusK <- isExtensionEnabled NPlusKPatterns
      guardP (not (nPlusK && null tailPats && isNPlusKHead lhsPat op))
      pure (MatchHeadInfix, op, [lhsPat, rhsPat] <> tailPats)

    isNPlusKHead lhsPat op =
      unqualifiedNameType op == NameVarSym
        && unqualifiedNameText op == "+"
        && case peelPatternSourceSpan lhsPat of
          PVar var -> unqualifiedNameType var == NameVarId
          _ -> False

-- | 'Aihc.Parser.Internal.Common.functionBinderNameParser'.
functionBinderNameParser :: P UnqualifiedName
functionBinderNameParser =
  label "function name" $
    variableIdentifierParser
      <||> (expectedTok TkSpecialLParen *> delimited (variableOperatorParser <* expectedTok TkSpecialRParen))
  where
    variableIdentifierParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
          _ -> Nothing
    variableOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym ident -> Just $! mkUnqualifiedNameAt tok NameVarSym ident
          TkReservedAt -> Just $! mkUnqualifiedNameAt tok NameVarSym "@"
          _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.infixOperatorNameParser'.
infixOperatorNameParser :: P UnqualifiedName
infixOperatorNameParser =
  label "operator" $
    symbolicOperatorParser <||> backtickIdentifierParser
  where
    symbolicOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          _ -> Nothing
    backtickIdentifierParser = do
      expectedTok TkSpecialBacktick
      op <-
        tokenSatisfy $ \tok ->
          case lexTokenKind tok of
            TkVarId name -> Just $! mkUnqualifiedNameAt tok NameVarId name
            _ -> Nothing
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Common.functionBindDecl'.
functionBindDecl :: SourceSpan -> MatchHeadForm -> UnqualifiedName -> [Pattern] -> Rhs Expr -> Decl
functionBindDecl span' headForm name pats rhs = DeclValue (functionBindValue span' headForm name pats rhs)

-- | 'Aihc.Parser.Internal.Common.functionBindValue'.
functionBindValue :: SourceSpan -> MatchHeadForm -> UnqualifiedName -> [Pattern] -> Rhs Expr -> ValueDecl
functionBindValue span' headForm name pats rhs =
  case pats of
    [] -> PatternBind NoMultiplicityTag (PVar name) rhs
    _ ->
      let !match =
            Match
              { matchSourceSpan = span',
                matchHeadForm = headForm,
                matchPats = pats,
                matchRhs = rhs
              }
       in FunctionBind name [match]

-- | 'Aihc.Parser.Internal.Expr.doExprParser'.
doExprParser :: P Expr
doExprParser = withSpanAnn ESourceSpan $ do
  prev <- prevTokenKind
  expectedTok TkKeywordDo
  let kind =
        case prev of
          Just TkKeywordThen -> BlockThenElseDo
          Just TkKeywordElse -> BlockThenElseDo
          _ -> BlockOrdinary
  stmts <- bracedSemiSep1 kind doStmtParser
  pure (EDo stmts DoPlain)

-- | 'Aihc.Parser.Internal.Expr.mdoExprParser'.
mdoExprParser :: P Expr
mdoExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkKeywordMdo
  stmts <- bracedSemiSep1 BlockOrdinary doStmtParser
  pure (EDo stmts DoMdo)

-- | 'Aihc.Parser.Internal.Expr.qualifiedDoExprParser'.
qualifiedDoExprParser :: P Expr
qualifiedDoExprParser = withSpanAnn ESourceSpan $ do
  prev <- prevTokenKind
  modName <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkQualifiedDo m -> Just m
      _ -> Nothing
  let kind =
        case prev of
          Just TkKeywordThen -> BlockThenElseDo
          Just TkKeywordElse -> BlockThenElseDo
          _ -> BlockOrdinary
  stmts <- bracedSemiSep1 kind doStmtParser
  pure (EDo stmts (DoQualified modName))

-- | 'Aihc.Parser.Internal.Expr.qualifiedMdoExprParser'.
qualifiedMdoExprParser :: P Expr
qualifiedMdoExprParser = withSpanAnn ESourceSpan $ do
  modName <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkQualifiedMdo m -> Just m
      _ -> Nothing
  stmts <- bracedSemiSep1 BlockOrdinary doStmtParser
  pure (EDo stmts (DoQualifiedMdo modName))

-- | 'Aihc.Parser.Internal.Expr.procExprParser'.
procExprParser :: P Expr
procExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkKeywordProc
  pat <- apatParser
  expectedTok TkReservedRightArrow
  EProc pat <$> cmdParser

-------------------------------------------------------------------------------
-- Arrow commands

-- | 'Aihc.Parser.Internal.Cmd.cmdParser'.
cmdParser :: P Cmd
cmdParser = label "command" $
  do
    tok <- peekToken
    case lexTokenKind tok of
      TkKeywordDo -> cmd0Parser
      TkKeywordIf -> cmd0Parser
      TkKeywordCase -> cmd0Parser
      TkKeywordLet -> cmd0Parser
      TkReservedBackslash -> cmd0Parser
      TkBananaOpen -> cmd0Parser
      TkSpecialLParen -> try cmd0Parser <|> cmdArrAppParser
      _ -> try cmdArrAppParser <|> cmd0Parser

cmd0Parser :: P Cmd
cmd0Parser = do
  lhs <- cmd10Parser
  rest <- many ((,) <$> infixOperatorParser <*> cmd10Parser)
  pure (foldl (\l (op, r) -> CmdInfix l op r) lhs rest)

cmd10Parser :: P Cmd
cmd10Parser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkKeywordDo -> cmdDoParser
    TkKeywordIf -> cmdIfParser
    TkKeywordCase -> cmdCaseParser
    TkKeywordLet -> cmdLetParser
    TkReservedBackslash -> cmdLamParser
    _ -> cmdFcmdParser

cmdArrAppParser :: P Cmd
cmdArrAppParser = do
  expr <- exprInfixChainParser (lexpParserWith CmdArrAppLhsAtom)
  (appType, rhs) <- cmdArrTailParser
  pure (CmdArrApp expr appType rhs)

cmdFcmdParser :: P Cmd
cmdFcmdParser = do
  headCmd <- cmdAtomParser
  args <- many atomExprParser
  pure (foldl CmdApp headCmd args)

-- | @(cmd)@ or @(| aexp acmd ... acmd |)@.
cmdAtomParser :: P Cmd
cmdAtomParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkBananaOpen -> cmdArrFormParser
    _ -> cmdParenParser

-- | 'Aihc.Parser.Internal.Cmd.cmdArrFormParser'. The layout algorithm does
-- not count the banana brackets as delimiters.
cmdArrFormParser :: P Cmd
cmdArrFormParser = withSpanAnn CmdSourceSpan $ do
  expectedTok TkBananaOpen
  op <- atomOrRecordExprParser
  args <- many cmdAtomParser
  expectedTok TkBananaClose
  pure (CmdArrForm op args)

cmdArrTailParser :: P (ArrAppType, Expr)
cmdArrTailParser = do
  appType <- tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkArrowTail -> Just HsFirstOrderApp
      TkDoubleArrowTail -> Just HsHigherOrderApp
      _ -> Nothing
  rhs <- exprParser
  pure (appType, rhs)

cmdDoParser :: P Cmd
cmdDoParser = withSpanAnn CmdSourceSpan $ do
  prev <- prevTokenKind
  expectedTok TkKeywordDo
  let kind =
        case prev of
          Just TkKeywordThen -> BlockThenElseDo
          Just TkKeywordElse -> BlockThenElseDo
          _ -> BlockOrdinary
  CmdDo <$> bracedSemiSep1 kind cmdStmtParser

-- | 'Aihc.Parser.Internal.Cmd.cmdIfParser'. The span starts at @if@. The
-- layout algorithm counts the @if@ as a classic @if@.
cmdIfParser :: P Cmd
cmdIfParser = withSpanAnn CmdSourceSpan $ do
  ifKeyword
  (cond, yes) <- withClassicIf $ do
    cond <- exprParser
    skipSemicolons
    expectedTok TkKeywordThen
    yes <- cmdParser
    skipSemicolons
    expectedTok TkKeywordElse
    pure (cond, yes)
  CmdIf cond yes <$> cmdParser

cmdCaseParser :: P Cmd
cmdCaseParser = withSpanAnn CmdSourceSpan $ do
  expectedTok TkKeywordCase
  scrut <- exprParser
  expectedTok TkKeywordOf
  CmdCase scrut <$> bracedSemiSep1 BlockCaseAlts cmdCaseAltParser

cmdCaseAltParser :: P (CaseAlt Cmd)
cmdCaseAltParser = withSpan $ do
  pat <- caseAltPatternParser
  rhs <- rhsParserWithBodyParser RhsArrowCase cmdParser
  pure (\span' -> CaseAlt span' pat rhs)

cmdLetParser :: P Cmd
cmdLetParser = withSpanAnn CmdSourceSpan $ do
  decls <- parseLetDeclsParser
  expectedTok TkKeywordIn
  CmdLet decls <$> cmdParser

cmdLamParser :: P Cmd
cmdLamParser = withSpanAnn CmdSourceSpan $ do
  expectedTok TkReservedBackslash
  pats <- some apatParser
  expectedTok TkReservedRightArrow
  CmdLam pats <$> cmdParser

cmdParenParser :: P Cmd
cmdParenParser = withSpanAnn CmdSourceSpan (CmdPar <$> parens cmdParser)

-- | 'Aihc.Parser.Internal.Cmd.cmdStmtParser'.
cmdStmtParser :: P (DoStmt Cmd)
cmdStmtParser = label "statement" $
  do
    tok <- peekToken
    case lexTokenKind tok of
      TkKeywordLet -> try cmdLetStmtParser <|> cmdBodyStmtParser
      TkKeywordRec -> cmdRecStmtParser
      TkKeywordDo -> cmdBodyStmtParser
      TkKeywordIf -> cmdBodyStmtParser
      TkKeywordCase -> cmdBodyStmtParser
      TkReservedBackslash -> cmdBodyStmtParser
      TkBananaOpen -> cmdBodyStmtParser
      TkSpecialLParen -> try cmdBodyStmtParser <|> try cmdBindOrBodyStmtParser <|> cmdBindStmtParser
      _ -> do
        isPatternBind <- startsWithPatternBind
        if isPatternBind
          then cmdBindStmtParser
          else cmdBindOrBodyStmtParser
  where
    startsWithPatternBind = do
      found <- optional (try (lookAhead (patternParser *> expectedTok TkReservedLeftArrow)))
      pure (isJust found)

-- | 'Aihc.Parser.Internal.Cmd.cmdBindOrBodyStmtParser'.
cmdBindOrBodyStmtParser :: P (DoStmt Cmd)
cmdBindOrBodyStmtParser = withSpanAnn DoSourceSpan $ do
  expr <- exprParser
  hasArrow <- optionalTok TkReservedLeftArrow
  if hasArrow
    then DoBind <$> checkPattern expr <*> cmdParser
    else do
      mArrTail <- optional cmdArrTailParser
      case mArrTail of
        Just (appType, rhs) -> pure (DoExpr (CmdArrApp expr appType rhs))
        Nothing -> failHere

cmdBindStmtParser :: P (DoStmt Cmd)
cmdBindStmtParser = withSpanAnn DoSourceSpan $ do
  pat <- patternParser
  expectedTok TkReservedLeftArrow
  DoBind pat <$> cmdParser

cmdBodyStmtParser :: P (DoStmt Cmd)
cmdBodyStmtParser = withSpanAnn DoSourceSpan (DoExpr <$> cmdParser)

cmdLetStmtParser :: P (DoStmt Cmd)
cmdLetStmtParser = withSpanAnn DoSourceSpan (DoLetDecls <$> parseLetDeclsStmtParser)

cmdRecStmtParser :: P (DoStmt Cmd)
cmdRecStmtParser = withSpanAnn DoSourceSpan $ do
  expectedTok TkKeywordRec
  DoRecStmt <$> bracedSemiSep1 BlockOrdinary cmdStmtParser

-- | 'Aihc.Parser.Internal.Expr.doStmtParser'.
doStmtParser :: P (DoStmt Expr)
doStmtParser =
  do
    tok <- peekTokenOf "statement"
    case lexTokenKind tok of
      TkKeywordLet -> try doLetStmtParser <|> doBindOrExprStmtParser
      TkKeywordRec -> doRecStmtParser
      _ -> doBindOrExprStmtParser

-- | 'Aihc.Parser.Internal.Expr.doRecStmtParser'.
doRecStmtParser :: P (DoStmt Expr)
doRecStmtParser = withSpanAnn DoSourceSpan $ do
  expectedTok TkKeywordRec
  DoRecStmt <$> bracedSemiSep1 BlockOrdinary doStmtParser

-- | 'Aihc.Parser.Internal.Expr.doLetStmtParser'.
doLetStmtParser :: P (DoStmt Expr)
doLetStmtParser = withSpanAnn DoSourceSpan $ DoLetDecls <$> parseLetDeclsStmtParser

-- | 'Aihc.Parser.Internal.Expr.doBindOrExprStmtParser'.
doBindOrExprStmtParser :: P (DoStmt Expr)
doBindOrExprStmtParser =
  withSpanAnn DoSourceSpan $
    exprOrPatternBindParser exprParser exprParser DoBind DoExpr

-- | 'Aihc.Parser.Internal.Expr.exprOrPatternBindParser'.
{-# INLINE exprOrPatternBindParser #-}
exprOrPatternBindParser :: P Expr -> P Expr -> (Pattern -> Expr -> a) -> (Expr -> a) -> P a
exprOrPatternBindParser exprP rhsP bindCtor exprCtor = do
  lhs <- tryUnless startsBlockExpr exprOrPattern <|> patternBind
  case lhs of
    Left pat -> bindCtor pat <$> region "while parsing '<-' binding" rhsP
    Right expr -> pure (exprCtor expr)
  where
    exprOrPattern = do
      expr <- exprP
      mKind <- peekTokenKind
      case mKind of
        Just TkReservedAt -> failHere
        Just TkPrefixBang -> failHere
        Just TkPrefixTilde -> failHere
        Just TkReservedDoubleColon -> failHere
        _ -> pure ()
      hasArrow <- optionalTok TkReservedLeftArrow
      if hasArrow
        then Left <$> checkPattern expr
        else pure (Right expr)

    patternBind = do
      pat <- patternParser
      expectedTok TkReservedLeftArrow
      pure (Left pat)

-- | Does an expression such as @let@ or @if@ come next? No pattern starts with
-- the token of such an expression. The parser uses this only after a failure,
-- thus it is not INLINE.
startsBlockExpr :: P Bool
startsBlockExpr = maybe False (isJust . lexpBlockParserForToken NormalExprAtom) <$> peekTokenKind
{-# NOINLINE startsBlockExpr #-}

-- | 'Aihc.Parser.Internal.Expr.negateExprParser'.
negateExprParser :: P Expr
negateExprParser = withSpanAnn ESourceSpan $ do
  _ <- minusTokenValueParser
  ENegate <$> negateOperandParser

-- | 'Aihc.Parser.Internal.Expr.negateOperandParser'.
negateOperandParser :: P Expr
negateOperandParser = blockOrAppParser lexpBlockParser appExprParser <|> appExprParser

minusTokenValueParser :: P Token
minusTokenValueParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym "-" -> Just tok
      TkMinusOperator -> Just tok
      TkPrefixMinus -> Just tok
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Expr.appExprParser'.
appExprParser :: P Expr
appExprParser = appExprParserWith NormalExprAtom

-- | 'Aihc.Parser.Internal.Expr.appExprParserWith' with
-- 'Aihc.Parser.Internal.Expr.atomOrRecordExprParserWith'.
appExprParserWith :: AtomContext -> P Expr
appExprParserWith atomContext = peekTokenOf "expression" >>= appExprParserWithToken atomContext

-- | 'appExprParserWith' after a 'peekToken' that gave the token.
appExprParserWithToken :: AtomContext -> Token -> P Expr
appExprParserWithToken atomContext tok0 = do
  start <- tokIndex
  first <- headParser
  rest <- many appArg
  case rest of
    [] -> pure first
    _ -> do
      appSpan <- spanFrom start
      pure (ESourceSpan appSpan (foldl applyArg first rest))
  where
    -- The lexer gives 'TkKeywordStatic' only when StaticPointers is on.
    headParser =
      case lexTokenKind tok0 of
        TkKeywordStatic -> staticExprParser
        _ -> atomOrRecordExprParserWithToken atomContext tok0
    -- GHC does not check BlockArguments for the operand of @static@.
    staticExprParser = withSpanAnn ESourceSpan $ do
      expectedTok TkKeywordStatic
      tok <- peekTokenOf "expression"
      EStatic <$> fromMaybe appExprArgParser (lexpBlockParserForToken NormalExprAtom (lexTokenKind tok))
    -- A type application, or else an argument. If the type application
    -- fails, the argument parser fails at the same token, thus this parser
    -- fails at the start.
    appArg = do
      tok <- peekTokenOf "expression"
      case lexTokenKind tok of
        TkTypeApp -> Left <$> try (expectedTok TkTypeApp *> typeAtomParser)
        -- GHC rejects bare explicit namespace syntax as a function argument.
        TkKeywordType -> failExpecting "expression"
        _ -> Right <$> atomOrRecordExprParserWithToken atomContext tok
    -- GHC rejects bare explicit namespace syntax as a function argument.
    appExprArgParser = do
      tok <- peekTokenOf "expression"
      case lexTokenKind tok of
        TkKeywordType -> failExpecting "expression"
        _ -> atomOrRecordExprParserWithToken atomContext tok
    applyArg fn (Left ty) = ETypeApp fn ty
    applyArg fn (Right arg) = EApp fn arg

-- | 'Aihc.Parser.Internal.Expr.atomOrRecordExprParser'.
atomOrRecordExprParser :: P Expr
atomOrRecordExprParser = atomOrRecordExprParserWith NormalExprAtom

-- | 'Aihc.Parser.Internal.Expr.atomOrRecordExprParserWith'.
atomOrRecordExprParserWith :: AtomContext -> P Expr
atomOrRecordExprParserWith atomContext = peekTokenOf "expression" >>= atomOrRecordExprParserWithToken atomContext

-- | 'atomOrRecordExprParserWith' after a 'peekToken' that gave the token.
atomOrRecordExprParserWithToken :: AtomContext -> Token -> P Expr
atomOrRecordExprParserWithToken atomContext tok =
  if startsAtomOnlyForm atomContext (lexTokenKind tok)
    then atomExprParserWith atomContext
    else simpleAtomExprParserWithToken atomContext tok >>= applyRecordSuffixes

-- | Record braces and record dots after an atom.
applyRecordSuffixes :: Expr -> P Expr
applyRecordSuffixes e = do
  next <- peekTokenKind
  case next of
    Just TkSpecialLBrace -> do
      (fields, hasWildcard) <- recordBracesParser
      let result =
            case peelExprSourceSpan e of
              EVar name
                | isConLikeName name ->
                    ERecordCon name (map normalizeField fields) hasWildcard
              _ -> ERecordUpd e (map normalizeField fields)
      applyRecordSuffixes result
    Just TkRecordDot
      | recordDotMayFollow e -> do
          recordDotEnabled <- isExtensionEnabled OverloadedRecordDot
          if recordDotEnabled
            then do
              expectedTok TkRecordDot
              fieldName <- recordFieldNameParser
              applyRecordSuffixes (EGetField e fieldName)
            else pure e
    _ -> pure e
  where
    normalizeField (fieldName, mExpr, sp) =
      case mExpr of
        Just expr' -> RecordField fieldName expr' False
        Nothing -> RecordField fieldName (ESourceSpan sp (EVar fieldName)) True

    recordDotMayFollow expr =
      case expr of
        ESourceSpan _ sub -> recordDotMayFollow sub
        ETypeSyntax TypeSyntaxExplicitNamespace _ -> False
        _ -> True

-- | 'Aihc.Parser.Internal.Expr.recordBracesParser'.
recordBracesParser :: P ([(Name, Maybe Expr, SourceSpan)], Bool)
recordBracesParser = do
  expectedTok TkSpecialLBrace
  braced $ do
    out <- recordFieldsWithWildcardsParser (sepEndBy recordFieldBindingParser (expectedTok TkSpecialComma))
    expectedTok TkSpecialRBrace
    pure out

-- | 'Aihc.Parser.Internal.Expr.recordFieldBindingParser'.
recordFieldBindingParser :: P (Name, Maybe Expr, SourceSpan)
recordFieldBindingParser = withSpan $ do
  fieldName <- recordFieldNameParser
  mAssign <- optionalTokThen TkReservedEquals exprParser
  pure (fieldName,mAssign,)

startsAtomOnlyForm :: AtomContext -> LexTokenKind -> Bool
startsAtomOnlyForm atomContext kind =
  case kind of
    TkKeywordProc -> atomContext == NormalExprAtom
    TkKeywordType -> True
    TkKeywordIf -> True
    TkKeywordDo -> True
    TkKeywordMdo -> True
    TkQualifiedDo {} -> True
    TkQualifiedMdo {} -> True
    TkKeywordCase -> True
    TkKeywordLet -> True
    TkReservedBackslash -> True
    _ -> False

-- | 'Aihc.Parser.Internal.Expr.atomExprParser'.
atomExprParser :: P Expr
atomExprParser = atomExprParserWith NormalExprAtom

-- | 'Aihc.Parser.Internal.Expr.atomExprParserWith'.
atomExprParserWith :: AtomContext -> P Expr
atomExprParserWith atomContext = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkKeywordType -> do
      explicitNamespacesEnabled <- isExtensionEnabled ExplicitNamespaces
      requiredTypeArgumentsEnabled <- isExtensionEnabled RequiredTypeArguments
      if explicitNamespacesEnabled || requiredTypeArgumentsEnabled
        then explicitTypeExprParser
        else simpleAtomExprParserWith atomContext
    TkKeywordIf -> blockAtom ifExprParser
    TkKeywordDo -> blockAtom doExprParser
    TkKeywordMdo -> blockAtom mdoExprParser
    TkQualifiedDo {} -> blockAtom qualifiedDoExprParser
    TkQualifiedMdo {} -> blockAtom qualifiedMdoExprParser
    TkKeywordCase -> blockAtom caseExprParser
    TkKeywordLet -> blockAtom letExprParser
    TkKeywordProc
      | atomContext == NormalExprAtom -> blockAtom procExprParser
    TkReservedBackslash -> lambdaExprParser
    _ -> simpleAtomExprParserWith atomContext
  where
    blockAtom parser = do
      blockArgsEnabled <- isExtensionEnabled BlockArguments
      if blockArgsEnabled
        then parser
        else simpleAtomExprParserWith atomContext

-- | 'Aihc.Parser.Internal.Expr.simpleAtomExprParserWith'.
simpleAtomExprParserWith :: AtomContext -> P Expr
simpleAtomExprParserWith atomContext = peekTokenOf "expression" >>= simpleAtomExprParserWithToken atomContext

-- | 'simpleAtomExprParserWith' after a 'peekToken' that gave the token.
simpleAtomExprParserWithToken :: AtomContext -> Token -> P Expr
simpleAtomExprParserWithToken atomContext tok =
  case lexTokenKind tok of
    TkSpecialLParen -> do
      -- The token after the parenthesis is in a delimiter context.
      mAfterParen <- peekRawTokenKindAt 1
      case mAfterParen of
        Just afterParen
          | startsParenOperator afterParen ->
              try parenOperatorExprParser <|> parenExprParser
        _ -> parenExprParser
    TkPrefixMinus -> withSpanAnn ESourceSpan $ do
      expectedTok TkPrefixMinus
      ENegate <$> atomExprParserWith atomContext
    TkSpecialLBracket -> listExprParser
    TkInteger i nt -> literal tok (EInt i nt (lexTokenText tok))
    TkFloat x ft -> literal tok (EFloat x ft (lexTokenText tok))
    TkChar x -> literal tok (EChar x (lexTokenText tok))
    TkCharHash x txt -> literal tok (ECharHash x txt)
    TkString x -> literal tok (EString x (lexTokenText tok))
    TkStringHash x txt -> literal tok (EStringHash x txt)
    TkKeywordUnderscore -> literal tok (EVar (mkNameAt tok Nothing NameVarId "_"))
    TkQuasiQuote quoter body -> literal tok (EQuasiQuote quoter body)
    -- The megaparsec parser takes an implicit parameter before it calls
    -- 'Aihc.Parser.Internal.Expr.simpleAtomExprParserWith', in
    -- 'Aihc.Parser.Internal.Expr.recordBaseAtomExprParserWith' and
    -- 'Aihc.Parser.Internal.Expr.atomExprParserWith'. Each call of this
    -- parser is in one of the two, or has a keyword as the next token.
    TkImplicitParam name -> literal tok (EImplicitParam name)
    TkSpecialUnboxedLParen -> unboxedParenExprParser
    TkOverloadedLabel lbl repr -> literal tok (EOverloadedLabel lbl repr)
    TkTHExpQuoteOpen -> thAtom (thQuoteParser TkTHExpQuoteOpen TkTHExpQuoteClose exprParser ETHExpQuote)
    TkTHTypedQuoteOpen -> thAtom (thQuoteParser TkTHTypedQuoteOpen TkTHTypedQuoteClose exprParser ETHTypedQuote)
    TkTHDeclQuoteOpen -> thAtom (thQuoteParser TkTHDeclQuoteOpen TkTHExpQuoteClose (bracedSemiSep BlockStrict declParser) ETHDeclQuote)
    TkTHTypeQuoteOpen -> thAtom (thQuoteParser TkTHTypeQuoteOpen TkTHExpQuoteClose typeParser ETHTypeQuote)
    TkTHPatQuoteOpen -> thAtom (thQuoteParser TkTHPatQuoteOpen TkTHExpQuoteClose nPlusKOrPatParser ETHPatQuote)
    TkTHQuoteTick -> thAtom thValueNameQuoteParser
    TkTHTypeQuoteTick -> thAtom thTypeNameQuoteParser
    TkTHTypedSplice -> thAtom (thSpliceParser TkTHTypedSplice ETHTypedSplice)
    TkTHSplice -> thAtom (thSpliceParser TkTHSplice ETHSplice)
    _ -> varExprParserWithToken tok
  where
    literal t value = let !r = ESourceSpan (lexTokenSpan t) value in r <$ takePeeked t
    thAtom parser = do
      thAny <- thAnyEnabled
      if thAny then parser else varExprParserWithToken tok

-- | 'Aihc.Parser.Internal.Expr.explicitTypeExprParser'.
explicitTypeExprParser :: P Expr
explicitTypeExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkKeywordType
  ETypeSyntax TypeSyntaxExplicitNamespace <$> typeParser

-- | 'Aihc.Parser.Internal.Common.thQuoteParser' for an expression. The
-- layout algorithm inserts no virtual token between the brackets, except
-- in the block of a declaration quote.
thQuoteParser :: LexTokenKind -> LexTokenKind -> P a -> (a -> Expr) -> P Expr
thQuoteParser openTok closeTok bodyParser ctor =
  withSpanAnn ESourceSpan $ do
    expectedTok openTok
    body <- delimited (bodyParser <* expectedTok closeTok)
    pure (ctor body)

-- | 'Aihc.Parser.Internal.Expr.thUntypedSpliceParser' and
-- 'Aihc.Parser.Internal.Expr.thTypedSpliceParser'.
thSpliceParser :: LexTokenKind -> (Expr -> Expr) -> P Expr
thSpliceParser spliceTok ctor = withSpanAnn ESourceSpan $ do
  expectedTok spliceTok
  ctor <$> compactSpliceBodyParser

-- | 'Aihc.Parser.Internal.Expr.compactSpliceBodyParser'.
compactSpliceBodyParser :: P Expr
compactSpliceBodyParser = do
  tok <- peekTokenOf "expression"
  case lexTokenKind tok of
    TkReservedBackslash -> failExpecting "expression"
    TkKeywordLet -> failExpecting "expression"
    TkKeywordDo -> failExpecting "expression"
    TkKeywordMdo -> failExpecting "expression"
    TkQualifiedDo {} -> failExpecting "expression"
    TkQualifiedMdo {} -> failExpecting "expression"
    TkKeywordCase -> failExpecting "expression"
    TkKeywordIf -> failExpecting "expression"
    TkKeywordProc -> failExpecting "expression"
    TkKeywordType -> failExpecting "expression"
    _ -> atomExprParser

-- | 'Aihc.Parser.Internal.Expr.thValueNameQuoteParser'.
thValueNameQuoteParser :: P Expr
thValueNameQuoteParser = withSpanAnn ESourceSpan $ do
  expectedTok TkTHQuoteTick
  body <- atomExprParser
  guardP (isTHValueNameQuoteBody body)
  pure (ETHNameQuote body)

isTHValueNameQuoteBody :: Expr -> Bool
isTHValueNameQuoteBody expr =
  case peelExprSourceSpan expr of
    EVar {} -> True
    EList [] -> True
    ETuple _ elems -> all isNothing elems
    _ -> False

-- | 'Aihc.Parser.Internal.Expr.thTypeNameQuoteParser'.
thTypeNameQuoteParser :: P Expr
thTypeNameQuoteParser = withSpanAnn ESourceSpan $ do
  expectedTok TkTHTypeQuoteTick
  body <- typeAtomParser
  guardP (isTHTypeNameQuoteBody body)
  pure (ETHTypeNameQuote body)

isTHTypeNameQuoteBody :: Type -> Bool
isTHTypeNameQuoteBody ty =
  case peelTypeSourceSpan ty of
    TVar {} -> True
    TCon {} -> True
    TBuiltinCon {} -> True
    TTuple _ _ [] -> True
    _ -> False

-- | A variable or constructor, after a 'peekToken' that gave the token.
varExprParserWithToken :: Token -> P Expr
varExprParserWithToken tok =
  withIdentifierName tok (failExpecting "expression") $ \name ->
    let !r = ESourceSpan (nameSourceSpan name) (EVar name) in r <$ takePeeked tok

startsParenOperator :: LexTokenKind -> Bool
startsParenOperator kind =
  case kind of
    TkVarSym {} -> True
    TkConSym {} -> True
    TkQVarSym {} -> True
    TkQConSym {} -> True
    TkMinusOperator -> True
    TkReservedColon -> True
    TkReservedAt -> True
    _ -> False

-- | 'Aihc.Parser.Internal.Expr.parenOperatorExprParser'.
parenOperatorExprParser :: P Expr
parenOperatorExprParser =
  withSpanAnn ESourceSpan $
    EVar <$> (expectedTok TkSpecialLParen *> delimited (operatorExprNameParser <* expectedTok TkSpecialRParen))

operatorExprNameParser :: P Name
operatorExprNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym sym -> Just $! mkNameAt tok Nothing NameVarSym sym
      TkConSym sym -> Just $! mkNameAt tok Nothing NameConSym sym
      TkQVarSym modName sym -> Just $! mkNameAt tok (Just modName) NameVarSym sym
      TkQConSym modName sym -> Just $! mkNameAt tok (Just modName) NameConSym sym
      TkMinusOperator -> Just $! mkNameAt tok Nothing NameVarSym "-"
      TkReservedColon -> Just $! mkNameAt tok Nothing NameConSym ":"
      TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Expr.parenExprParser', for boxed parentheses.
-- 'unboxedParenExprParser' is for unboxed parentheses.
parenExprParser :: P Expr
parenExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkSpecialLParen
  delimited parenContent
  where
    parenContent = do
      closedImmediately <- optionalTok TkSpecialRParen
      if closedImmediately
        then pure (ETuple Boxed [])
        else parsePragmaExpr <|> parseNegateParen <|> parseBoxedContent

    parsePragmaExpr =
      withPragma sccPragma $ \case
        Just pragma -> texprParser >>= finishBoxed . Just . EPragma pragma
        Nothing -> failHere

    -- The parser does not go back after the operand starts. Thus it reads
    -- nested negations such as @(-(-(-a)))@ only one time.
    parseNegateParen = do
      minusTok <- lookAhead minusTokenValueParser
      -- @(- -1)@ is a section.
      isSection <- lookAhead (anySingle *> ((True <$ minusTokenValueParser) <|> pure False))
      guardP (not isSection)
      -- With TkMinusOperator (LexicalNegation), @(- a)@ is a section.
      let isMinusOperator = lexTokenKind minusTok == TkMinusOperator
      negated <-
        withSpanAnn ESourceSpan $
          minusTokenValueParser *> (ENegate <$> if isMinusOperator then lexpParser else negateOperandParser)
      let negBase = case negated of
            ESourceSpan _ expr -> expr
            expr -> expr
          group hasView complete =
            case (lexTokenKind minusTok, negBase) of
              (TkPrefixMinus, _) -> complete negBase
              (TkMinusOperator, ENegate operand)
                | hasView -> EParen (complete negated)
                | otherwise -> EParen (ESectionR (mkNameAt minusTok Nothing NameVarSym "-") (complete operand))
              _ -> EParen (complete negBase)
      infixOrSectionL group negated []

    parseBoxedContent =
      try parseProjectionSection
        <|> try parseSectionR
        <|> do
          mBase <- optional lexpParser
          case mBase of
            Nothing -> finishBoxed Nothing
            Just base -> infixOrSectionL (\_ complete -> EParen (complete base)) base []

    -- The operands and operators after the first operand. Only the
    -- parenthesis can come after the operator of a section. Thus the parser
    -- does not go back to the operator if the next operand is not correct,
    -- and the error is in the operand.
    --
    -- @group@ makes the expression if there is no comma. It gets 'True' if
    -- there is a view pattern arrow, and a function that adds the operators
    -- and the suffixes to the first operand.
    infixOrSectionL group base operands = do
      let withOperands expr = foldInfixL buildInfix expr (reverse operands)
      mOp <- optional infixOperatorParser
      case mOp of
        Just op -> do
          closedAfterOperator <- optionalTok TkSpecialRParen
          if closedAfterOperator
            then pure (EParen (ESectionL (withOperands base) op))
            else do
              operand <- region "after infix operator" lexpParser
              infixOrSectionL group base ((op, operand) : operands)
        Nothing -> do
          mArrowSection <-
            if null operands
              then optional (try (arrowSectionOperatorParser <* expectedTok TkSpecialRParen))
              else pure Nothing
          case mArrowSection of
            Just op -> pure (EParen (ESectionL base op))
            Nothing -> do
              mTypeSig <- optionalTokThen TkReservedDoubleColon typeSignatureParser
              mView <- optionalTokThen TkReservedRightArrow texprParser
              let withTypeSig expr = maybe expr (ETypeSig expr) mTypeSig
                  withView expr = maybe expr (EViewPat expr) mView
                  complete = withView . withTypeSig . withOperands
              hasComma <- optionalTok TkSpecialComma
              if hasComma
                then ETuple Boxed . (Just (complete base) :) <$> parseTupleElems
                else group (isJust mView) complete <$ label "',' or ')'" (expectedTok TkSpecialRParen)

    parseProjectionSection = do
      recordDotEnabled <- isExtensionEnabled OverloadedRecordDot
      guardP recordDotEnabled
      fields <- some (expectedTok TkRecordDot *> recordFieldNameParser)
      expectedTok TkSpecialRParen
      pure (EParen (EGetFieldProjection fields))

    parseSectionR = do
      op <- reservedAtSectionOperatorParser <|> infixOperatorParser <|> arrowSectionOperatorParser
      rhs <- exprParser
      expectedTok TkSpecialRParen
      pure (EParen (ESectionR op rhs))

    reservedAtSectionOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
          _ -> Nothing

    arrowSectionOperatorParser =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkArrowTail -> Just $! mkNameAt tok Nothing NameVarSym "-<"
          TkDoubleArrowTail -> Just $! mkNameAt tok Nothing NameVarSym "-<<"
          _ -> Nothing

    finishBoxed mFirst = do
      hasComma <- optionalTok TkSpecialComma
      case (mFirst, hasComma) of
        (Just e, False) -> do
          label "',' or ')'" (expectedTok TkSpecialRParen)
          pure (EParen e)
        (_, True) -> do
          rest <- parseTupleElems
          pure (ETuple Boxed (mFirst : rest))
        (Nothing, False) -> failHere

    parseTupleElems = do
      e <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then (e :) <$> parseTupleElems
        else do
          label "',' or ')'" (expectedTok TkSpecialRParen)
          pure [e]

-- | 'Aihc.Parser.Internal.Expr.parenExprParser' for @(#@: an unboxed tuple
-- or an unboxed sum.
unboxedParenExprParser :: P Expr
unboxedParenExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkSpecialUnboxedLParen
  delimited $ do
    closedImmediately <- optionalTok TkSpecialUnboxedRParen
    if closedImmediately
      then pure (ETuple Unboxed [])
      else try leadingBarsSum <|> tupleOrSum
  where
    leadingBarsSum = do
      expectedTok TkReservedPipe
      leadingBars <- many (expectedTok TkReservedPipe)
      let altIdx = 1 + length leadingBars
      inner <- texprParser
      trailingBars <- many (expectedTok TkReservedPipe)
      expectedTok TkSpecialUnboxedRParen
      pure (EUnboxedSum altIdx (altIdx + 1 + length trailingBars) inner)

    tupleOrSum = do
      first <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      case (first, hasComma) of
        (Just e, False) -> do
          hasPipe <- optionalTok TkReservedPipe
          if hasPipe
            then do
              trailingBars <- many (expectedTok TkReservedPipe)
              expectedTok TkSpecialUnboxedRParen
              pure (EUnboxedSum 0 (2 + length trailingBars) e)
            else do
              expectedTok TkSpecialUnboxedRParen
              pure (ETuple Unboxed [Just e])
        (_, True) -> do
          rest <- tupleElems
          pure (ETuple Unboxed (first : rest))
        (Nothing, False) -> failHere

    tupleElems = do
      e <- optional texprParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then (e :) <$> tupleElems
        else do
          expectedTok TkSpecialUnboxedRParen
          pure [e]

-- | 'Aihc.Parser.Internal.Expr.listExprParser'.
listExprParser :: P Expr
listExprParser = withSpanAnn ESourceSpan $ do
  expectedTok TkSpecialLBracket
  delimited $ do
    closedImmediately <- optionalTok TkSpecialRBracket
    if closedImmediately
      then pure (EList [])
      else do
        first <- exprParser
        parseListTail first

parseListTail :: Expr -> P Expr
parseListTail first = listCompTailParser <|> arithFromToTailParser <|> commaTailParser <|> singletonTailParser
  where
    listCompTailParser = do
      expectedTok TkReservedPipe
      firstGroup <- compStmtParser `sepBy1` expectedTok TkSpecialComma
      moreGroups <- many (expectedTok TkReservedPipe *> (compStmtParser `sepBy1` expectedTok TkSpecialComma))
      expectedTok TkSpecialRBracket
      pure $
        case moreGroups of
          [] -> EListComp first firstGroup
          _ -> EListCompParallel first (firstGroup : moreGroups)

    arithFromToTailParser = do
      expectedTok TkReservedDotDot
      mTo <- optional exprParser
      expectedTok TkSpecialRBracket
      pure $
        EArithSeq $
          case mTo of
            Nothing -> ArithSeqFrom first
            Just toExpr -> ArithSeqFromTo first toExpr

    commaTailParser = do
      expectedTok TkSpecialComma
      second <- exprParser
      arithFromThenTailParser second <|> listTailParser second

    arithFromThenTailParser second = do
      expectedTok TkReservedDotDot
      mTo <- optional exprParser
      expectedTok TkSpecialRBracket
      pure $
        EArithSeq $
          case mTo of
            Nothing -> ArithSeqFromThen first second
            Just toExpr -> ArithSeqFromThenTo first second toExpr

    listTailParser second = do
      rest <- many (expectedTok TkSpecialComma *> exprParser)
      label "',' or ']'" (expectedTok TkSpecialRBracket)
      pure (EList (first : second : rest))

    singletonTailParser = do
      expectedTok TkSpecialRBracket
      pure (EList [first])

-- | 'Aihc.Parser.Internal.Expr.compStmtParser'.
compStmtParser :: P CompStmt
compStmtParser = do
  kind <- peekTokenKind
  case kind of
    Just TkKeywordLet -> try compLetStmtParser <|> compGenOrGuardParser
    Just TkKeywordThen -> do
      transform <- isExtensionEnabled TransformListComp
      if transform
        then compTransformStmtParser
        else compGenOrGuardParser
    _ -> compGenOrGuardParser

-- | 'Aihc.Parser.Internal.Expr.compTransformStmtParser': @then f@,
-- @then f by e@, @then group by e using f@ or @then group using f@.
compTransformStmtParser :: P CompStmt
compTransformStmtParser = withSpanAnn CompSourceSpan $ do
  expectedTok TkKeywordThen
  next <- peekTokenKind
  case next of
    Just (TkVarId "group") -> do
      varIdTok "group"
      afterGroup <- peekTokenKind
      case afterGroup of
        Just TkKeywordBy -> do
          expectedTok TkKeywordBy
          e <- compTransformExprParser
          expectedTok TkKeywordUsing
          CompGroupByUsing e <$> exprParser
        Just TkKeywordUsing -> do
          expectedTok TkKeywordUsing
          CompGroupUsing <$> exprParser
        _ -> failHere
    _ -> do
      f <- compTransformExprParser
      hasBy <- optionalTok TkKeywordBy
      if hasBy
        then CompThenBy f <$> exprParser
        else pure (CompThen f)

-- | 'Aihc.Parser.Internal.Expr.compTransformExprParser'. The @by@ and
-- @using@ tokens are keywords, thus no atom can start with them. The only
-- difference to 'exprParser' is that this parser takes no SCC pragma.
compTransformExprParser :: P Expr
compTransformExprParser = label "expression" $
  do
    base <- exprInfixChainParser compTransformLexpParser
    mType <- optionalTokThen TkReservedDoubleColon typeSignatureParser
    pure (maybe base (ETypeSig base) mType)
  where
    compTransformLexpParser = do
      kind <- lexTokenKind <$> peekToken
      case lexpBlockParserForToken NormalExprAtom kind of
        Just blockParser -> blockOrAppParser blockParser appExprParser
        Nothing -> try negateExprParser <|> appExprParser

compGenOrGuardParser :: P CompStmt
compGenOrGuardParser =
  withSpanAnn CompSourceSpan $
    exprOrPatternBindParser exprParser exprParser CompGen CompGuard

compLetStmtParser :: P CompStmt
compLetStmtParser = withSpanAnn CompSourceSpan $ CompLetDecls <$> parseLetDeclsStmtParser

-------------------------------------------------------------------------------
-- Helpers

startsInfixOperator :: LexTokenKind -> Bool
startsInfixOperator kind =
  case kind of
    TkVarSym {} -> True
    TkConSym {} -> True
    TkPrefixPercent -> True
    TkQVarSym {} -> True
    TkQConSym {} -> True
    TkMinusOperator -> True
    TkReservedColon -> True
    TkSpecialBacktick -> True
    _ -> False

foldInfixL :: (a -> (op, a) -> a) -> a -> [(op, a)] -> a
foldInfixL = foldl
