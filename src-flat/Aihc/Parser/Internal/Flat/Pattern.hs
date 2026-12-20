{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Pattern
-- Description : Patterns for the flatparse parser
--
-- This module is a port of "Aihc.Parser.Internal.Pattern". Each parser has
-- the name of the megaparsec parser that it copies, and it makes the same
-- AST with the same spans.
--
-- The port is not complete. "Aihc.Parser.Internal.Flat" gives up before the
-- parse if the input has a token that this module does not support. Thus a
-- megaparsec branch that starts with such a token is not here. A comment
-- tells where a branch is missing.
module Aihc.Parser.Internal.Flat.Pattern
  ( patternParser,
    caseAltPatternParser,
    patParser,
    apatParser,
    checkPattern,
  )
where

import {-# SOURCE #-} Aihc.Parser.Internal.Flat.Expr (exprParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..), checkPatternWith)
import Aihc.Parser.Syntax
import Data.Text (Text)

-- | 'Aihc.Parser.Internal.CheckPattern.checkPattern': convert an expression
-- to a pattern, or fail without consuming a token.
checkPattern :: Expr -> P Pattern
checkPattern expr = do
  nPlusK <- isExtensionEnabled NPlusKPatterns
  either (const failHere) pure (checkPatternWith nPlusK expr)

-- | 'Aihc.Parser.Internal.Pattern.patternParser'.
--
-- Missing: the @::@ type signature suffix.
patternParser :: P Pattern
patternParser = nPlusKOrPatParser

-- | 'Aihc.Parser.Internal.Pattern.caseAltPatternParser'.
caseAltPatternParser :: P Pattern
caseAltPatternParser = nPlusKOrPatParser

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
        TkVarId ident -> Just (mkUnqualifiedNameAt tok NameVarId ident)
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
  symbolicConOp <|> backtickConOp
  where
    symbolicConOp =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkConSym op -> Just (mkNameAt tok Nothing NameConSym op)
          TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op)
          TkReservedColon -> Just (mkNameAt tok Nothing NameConSym ":")
          _ -> Nothing
    backtickConOp =
      try $
        expectedTok TkSpecialBacktick *> constructorNameParser <* expectedTok TkSpecialBacktick

constructorNameParser :: P Name
constructorNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident -> Just (mkNameAt tok Nothing NameConId ident)
      TkQConId modName ident -> Just (mkNameAt tok (Just modName) NameConId ident)
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Pattern.lpatParser'.
lpatParser :: P Pattern
lpatParser =
  negativeLiteralPatternParser <|> do
    first <- apatParser
    if isPatternAppHead first
      then foldl buildPatternApp first <$> many apatParser
      else pure first

buildPatternApp :: Pattern -> Pattern -> Pattern
buildPatternApp lhs rhs =
  case peelPatternSourceSpan lhs of
    PCon name typeArgs args -> PCon name typeArgs (args <> [rhs])
    PBuiltinCon con typeArgs args -> PBuiltinCon con typeArgs (args <> [rhs])
    _ -> lhs

-- | 'Aihc.Parser.Internal.Pattern.apatParser'.
apatParser :: P Pattern
apatParser = asApatParser <|> nonAsApatParser

-- | 'Aihc.Parser.Internal.Pattern.asApatParser'.
asApatParser :: P Pattern
asApatParser = withSpanAnn PSourceSpan $ do
  name <- try (binderNameParser <* expectedTok TkReservedAt)
  PAs name <$> apatParser

-- | 'Aihc.Parser.Internal.Pattern.nonAsApatParser'.
--
-- Missing: type binders, explicit type patterns, quasi quotes and splices.
nonAsApatParser :: P Pattern
nonAsApatParser = do
  tok <- peekToken
  case lexTokenKind tok of
    TkPrefixBang -> strictPatternParser
    TkPrefixTilde -> irrefutablePatternParser
    TkKeywordUnderscore -> wildcardPatternParser
    TkInteger {} -> literalPatternParser
    TkFloat {} -> literalPatternParser
    TkChar {} -> literalPatternParser
    TkCharHash {} -> literalPatternParser
    TkString {} -> literalPatternParser
    TkStringHash {} -> literalPatternParser
    TkSpecialLBracket -> listPatternParser
    TkSpecialLParen -> parenOrTuplePatternParser
    _ -> varOrConPatternParser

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

wildcardPatternParser :: P Pattern
wildcardPatternParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkKeywordUnderscore -> Just (PSourceSpan (lexTokenSpan tok) PWildcard)
      _ -> Nothing

literalPatternParser :: P Pattern
literalPatternParser =
  tokenSatisfy $ \tok -> do
    lit <- literalFromToken tok
    let ann = lexTokenSpan tok
    pure (PSourceSpan ann (PLit (LitSourceSpan ann lit)))

tokenLiteralParser :: (LexToken -> Maybe Literal) -> P Literal
tokenLiteralParser matchToken =
  tokenSatisfy $ \tok ->
    LitSourceSpan (lexTokenSpan tok) <$> matchToken tok

literalFromToken :: LexToken -> Maybe Literal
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
-- Missing: record patterns. The token check lets a @{@ through only after
-- @do@, thus a constructor is not followed by @{@ here.
varOrConPatternParser :: P Pattern
varOrConPatternParser = do
  (tok, name) <- tokenSatisfy $ \tok -> (,) tok <$> identifierName tok
  next <- peekTokenKind
  let ann = lexTokenSpan tok
  case next of
    Just TkSpecialLBrace
      | isConLikeName name -> unsupported "record patterns are not ported"
    _ ->
      pure $
        PSourceSpan ann $
          if isConLikeName name
            then PCon name [] []
            else PVar (nameToUnqualified name)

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

-- | 'Aihc.Parser.Internal.Pattern.subpatternWithBareViewParser'.
subpatternWithBareViewParser :: P Pattern
subpatternWithBareViewParser = do
  mResult <- optional . try $ do
    expr <- exprParser
    tok <- peekToken
    case lexTokenKind tok of
      TkReservedRightArrow -> pure (Left expr)
      TkSpecialComma -> Right <$> checkPattern expr
      TkSpecialRBracket -> Right <$> checkPattern expr
      TkSpecialRBrace -> Right <$> checkPattern expr
      TkSpecialRParen -> Right <$> checkPattern expr
      TkSpecialUnboxedRParen -> Right <$> checkPattern expr
      TkReservedPipe -> Right <$> checkPattern expr
      TkSpecialSemicolon -> Right <$> checkPattern expr
      _ -> failHere
  case mResult of
    Just (Left expr) -> do
      expectedTok TkReservedRightArrow
      PView expr <$> subpatternWithBareViewParser
    Just (Right pat) -> pure pat
    Nothing -> patternParser

-- | 'Aihc.Parser.Internal.Pattern.parenOrTuplePatternParser', for boxed
-- parentheses.
--
-- Missing: unboxed tuples and sums, and record patterns of a constructor
-- operator.
parenOrTuplePatternParser :: P Pattern
parenOrTuplePatternParser = withSpanAnn PSourceSpan $ do
  expectedTok TkSpecialLParen
  delimited $ do
    next <- peekTokenKind
    case next of
      Just TkSpecialRParen -> do
        expectedTok TkSpecialRParen
        pure (PTuple Boxed [])
      Just TkSpecialComma -> do
        commas <- some (expectedTok TkSpecialComma)
        expectedTok TkSpecialRParen
        pure (PBuiltinCon (BuiltinTuple Boxed (length commas + 1)) [] [])
      _ -> do
        mView <- viewPatternParser
        maybe tupleOrParenPatternParser pure mView
  where
    parenOrSymConParser isBareOperator inner =
      case peelPatternSourceSpan inner of
        PVar name
          | isBareOperator,
            unqualifiedNameType name == NameVarSym ->
              pure inner
        PCon con [] []
          | isBareOperator,
            nameType con == NameConSym -> do
              next <- peekRawTokenKindAt 0
              case next of
                Just TkSpecialLBrace -> unsupported "record patterns are not ported"
                _ -> pure inner
        _ -> pure (PParen inner)

    viewPatternParser = optional . try $ do
      expr <- exprParser <* lookAhead (expectedTok TkReservedRightArrow)
      expectedTok TkReservedRightArrow
      inner <- subpatternWithBareViewParser
      expectedTok TkSpecialRParen
      pure (PParen (PView expr inner))

    tupleOrParenPatternParser = do
      (isBareOp, first) <- parenPatElementParser
      hasComma <- optionalTok TkSpecialComma
      if hasComma
        then do
          (_, second) <- parenPatElementParser
          more <- many (expectedTok TkSpecialComma *> (snd <$> parenPatElementParser))
          expectedTok TkSpecialRParen
          pure (PTuple Boxed (first : second : more))
        else do
          orAlts <- orPatternAltsParser
          expectedTok TkSpecialRParen
          case orAlts of
            _ : _ -> pure (POr (first : orAlts))
            [] -> parenOrSymConParser isBareOp first

    orPatternAltsParser = do
      orPatterns <- isExtensionEnabled OrPatterns
      if orPatterns
        then many (expectedTok TkSpecialSemicolon *> (snd <$> parenPatElementParser))
        else pure []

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
  found <- optional . try . lookAhead $ binderNameParser *> expectedTok TkReservedAt
  pure (found == Just ())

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
  identifierUnqualifiedNameParser
    <|> (expectedTok TkSpecialLParen *> delimited (operatorUnqualifiedNameParser <* expectedTok TkSpecialRParen))

identifierUnqualifiedNameParser :: P UnqualifiedName
identifierUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just (mkUnqualifiedNameAt tok NameVarId ident)
      TkConId ident -> Just (mkUnqualifiedNameAt tok NameConId ident)
      _ -> Nothing

operatorUnqualifiedNameParser :: P UnqualifiedName
operatorUnqualifiedNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just (mkUnqualifiedNameAt tok NameVarSym op)
      TkConSym op -> Just (mkUnqualifiedNameAt tok NameConSym op)
      TkReservedRightArrow -> Just (mkUnqualifiedNameAt tok NameVarSym "->")
      TkReservedLeftArrow -> Just (mkUnqualifiedNameAt tok NameVarSym "<-")
      TkReservedDoubleArrow -> Just (mkUnqualifiedNameAt tok NameVarSym "=>")
      TkReservedEquals -> Just (mkUnqualifiedNameAt tok NameVarSym "=")
      TkReservedPipe -> Just (mkUnqualifiedNameAt tok NameVarSym "|")
      TkReservedDotDot -> Just (mkUnqualifiedNameAt tok NameVarSym "..")
      TkReservedDoubleColon -> Just (mkUnqualifiedNameAt tok NameVarSym "::")
      TkReservedColon -> Just (mkUnqualifiedNameAt tok NameConSym ":")
      TkReservedAt -> Just (mkUnqualifiedNameAt tok NameVarSym "@")
      _ -> Nothing

identifierName :: LexToken -> Maybe Name
identifierName tok =
  case lexTokenKind tok of
    TkVarId ident -> Just (mkNameAt tok Nothing NameVarId ident)
    TkConId ident -> Just (mkNameAt tok Nothing NameConId ident)
    TkQVarId modName ident -> Just (mkNameAt tok (Just modName) NameVarId ident)
    TkQConId modName ident -> Just (mkNameAt tok (Just modName) NameConId ident)
    _ -> Nothing

mkNameAt :: LexToken -> Maybe Text -> NameType -> Text -> Name
mkNameAt tok qualifier ty txt = Name qualifier ty txt (lexTokenSpan tok)

mkUnqualifiedNameAt :: LexToken -> NameType -> Text -> UnqualifiedName
mkUnqualifiedNameAt tok ty txt = UnqualifiedName ty txt (lexTokenSpan tok)

nameToUnqualified :: Name -> UnqualifiedName
nameToUnqualified name = UnqualifiedName (nameType name) (nameText name) (nameSourceSpan name)

isConLikeName :: Name -> Bool
isConLikeName = isConLikeNameType . nameType

isConLikeNameType :: NameType -> Bool
isConLikeNameType ty =
  case ty of
    NameConId -> True
    NameConSym -> True
    _ -> False
