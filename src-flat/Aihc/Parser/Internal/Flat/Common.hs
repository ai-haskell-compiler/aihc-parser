{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Common
-- Description : Shared helpers of the flat parser
--
-- Copies of pure helpers from "Aihc.Parser.Internal.Common". This library
-- can import only the exposed modules of the main library.
module Aihc.Parser.Internal.Flat.Common
  ( identifierName,
    withIdentifierName,
    mkNameAt,
    mkUnqualifiedNameAt,
    nameToUnqualified,
    foldInfixR,
    parens,
    sepBy1,
    sepEndBy,
    recordFieldNameParser,
    recordFieldsWithWildcardsParser,
    operatorNameParser,
    stringTextParser,
    identifierUnqualifiedNameParserC,
    hiddenPragma,
    warningPragmaParser,
    warningPragma,
    pragmaDeclParser,
    pragmaWithSpanParser,
    afterCommentPragmas,
    fixityDeclParser,
    fixityDeclPartsParser,
    varIdTok,
    thAnyEnabled,
  )
where

import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Tokens (Token, lexTokenKind, lexTokenSpan)
import Aihc.Parser.Internal.Testing (LexTokenKind (..), opensModuleBlock)
import Aihc.Parser.Syntax
import Data.Maybe (fromMaybe)
import Data.Text (Text)

-- | 'Aihc.Parser.Internal.Common.identifierName'.
identifierName :: Token -> Maybe Name
identifierName tok =
  case lexTokenKind tok of
    TkVarId ident -> Just $! mkNameAt tok Nothing NameVarId ident
    TkConId ident -> Just $! mkNameAt tok Nothing NameConId ident
    TkQVarId modName ident -> Just $! mkNameAt tok (Just modName) NameVarId ident
    TkQConId modName ident -> Just $! mkNameAt tok (Just modName) NameConId ident
    _ -> Nothing

-- | The same as 'identifierName', but with continuations: one for a token
-- that is not an identifier, and one for the name. Thus there is no 'Maybe'
-- value on the heap. Use this function in the frequent parsers.
withIdentifierName :: Token -> P a -> (Name -> P a) -> P a
withIdentifierName tok notIdentifier found =
  case lexTokenKind tok of
    TkVarId ident -> found $! mkNameAt tok Nothing NameVarId ident
    TkConId ident -> found $! mkNameAt tok Nothing NameConId ident
    TkQVarId modName ident -> found $! mkNameAt tok (Just modName) NameVarId ident
    TkQConId modName ident -> found $! mkNameAt tok (Just modName) NameConId ident
    _ -> notIdentifier
{-# INLINE withIdentifierName #-}

mkNameAt :: Token -> Maybe Text -> NameType -> Text -> Name
mkNameAt tok qualifier ty txt = Name qualifier ty txt $! lexTokenSpan tok

mkUnqualifiedNameAt :: Token -> NameType -> Text -> UnqualifiedName
mkUnqualifiedNameAt tok ty txt = UnqualifiedName ty txt $! lexTokenSpan tok

nameToUnqualified :: Name -> UnqualifiedName
nameToUnqualified name = UnqualifiedName (nameType name) (nameText name) (nameSourceSpan name)

foldInfixR :: (a -> (op, a) -> a) -> a -> [(op, a)] -> a
foldInfixR _ lhs [] = lhs
foldInfixR build lhs ((op, rhs) : rest) =
  build lhs (op, foldInfixR build rhs rest)

-- | 'Aihc.Parser.Internal.Common.parens'. See 'delimited' for the
-- layout rule in the parentheses.
parens :: P a -> P a
parens parser = expectedTok TkSpecialLParen *> delimited (parser <* expectedTok TkSpecialRParen)
{-# INLINE parens #-}

-- | 'Text.Megaparsec.sepBy1'.
sepBy1 :: P a -> P sep -> P [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)
{-# INLINE sepBy1 #-}

-- | 'Aihc.Parser.Internal.Common.sepEndByDiscard'.
sepEndBy :: P a -> P sep -> P [a]
sepEndBy p sep = go
  where
    go = sepEndBy1 <|> pure []
    sepEndBy1 = do
      x <- p
      rest <- (sep *> go) <|> pure []
      pure (x : rest)
{-# INLINE sepEndBy #-}

-- | 'Aihc.Parser.Internal.Common.recordFieldNameParser'.
recordFieldNameParser :: P Name
recordFieldNameParser =
  label "field name" $
    tokenSatisfy identifierName <||> parens operatorNameParser

-- | 'Aihc.Parser.Internal.Common.operatorNameParser'.
operatorNameParser :: P Name
operatorNameParser =
  label "operator" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just $! mkNameAt tok Nothing NameVarSym op
      TkConSym op -> Just $! mkNameAt tok Nothing NameConSym op
      TkQVarSym modName op -> Just $! mkNameAt tok (Just modName) NameVarSym op
      TkQConSym modName op -> Just $! mkNameAt tok (Just modName) NameConSym op
      TkReservedAt -> Just $! mkNameAt tok Nothing NameVarSym "@"
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.recordFieldsWithWildcardsParser'. The
-- 'Bool' is 'True' if the fields end with @..@.
recordFieldsWithWildcardsParser :: P [a] -> P ([a], Bool)
recordFieldsWithWildcardsParser fieldsParser = do
  rwcEnabled <- isExtensionEnabled RecordWildCards
  fields <- fieldsParser
  if rwcEnabled
    then do
      hasDotDot <- optionalTok TkReservedDotDot
      if hasDotDot
        then do
          _ <- optionalTok TkSpecialComma
          pure (fields, True)
        else pure (fields, False)
    else pure (fields, False)

-- | 'Aihc.Parser.Internal.Common.stringTextParser'.
stringTextParser :: P Text
stringTextParser =
  label "string literal" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkString txt -> Just txt
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.identifierUnqualifiedNameParser'.
identifierUnqualifiedNameParserC :: P UnqualifiedName
identifierUnqualifiedNameParserC =
  label "name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident -> Just $! mkUnqualifiedNameAt tok NameVarId ident
      TkConId ident -> Just $! mkUnqualifiedNameAt tok NameConId ident
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.varIdTok'.
varIdTok :: Text -> P ()
varIdTok expected =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarId ident | ident == expected -> Just ()
      _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.hiddenPragma': take a pending pragma that
-- the function accepts, or fail.
hiddenPragma :: (Pragma -> Maybe a) -> P a
hiddenPragma f = takePragma f >>= maybe failHere pure

-- | 'Aihc.Parser.Internal.Import.warningPragmaParser'.
warningPragmaParser :: P Pragma
warningPragmaParser = hiddenPragma warningPragma

warningPragma :: Pragma -> Maybe Pragma
warningPragma p =
  case pragmaType p of
    PragmaWarning _ -> Just p
    PragmaDeprecated _ -> Just p
    _ -> Nothing

-- | 'Aihc.Parser.Internal.Common.pragmaWithSpanParser': take the first
-- pending pragma, with the span of its token.
pragmaWithSpanParser :: P (SourceSpan, Pragma)
pragmaWithSpanParser = takePragmaWithSpan Just >>= maybe failHere pure

-- | 'Aihc.Parser.Internal.Common.afterCommentPragmas'.
afterCommentPragmas :: (SourceSpan -> Pragma -> a) -> P a -> P [a]
afterCommentPragmas pragmaItem itemParser = go
  where
    go = do
      pending <- pendingPragmas
      case pending of
        pragma : _
          | not (opensModuleBlock pragma) -> do
              item <- uncurry pragmaItem <$> pragmaWithSpanParser
              (item :) . fromMaybe [] <$> optional go
        _ -> pure <$> itemParser
{-# INLINE afterCommentPragmas #-}

-- | 'Aihc.Parser.Internal.Decl.pragmaDeclParser'.
pragmaDeclParser :: P Decl
pragmaDeclParser = do
  (pragmaSpan, pragma) <- pragmaWithSpanParser
  pure (DeclSourceSpan pragmaSpan (DeclPragma pragma))

-- | 'Aihc.Parser.Internal.Decl.fixityDeclParser'.
fixityDeclParser :: P Decl
fixityDeclParser = withSpanAnn DeclSourceSpan $ do
  (parsedAssoc, prec, mNamespace, ops) <- fixityDeclPartsParser
  pure (DeclFixity parsedAssoc mNamespace prec ops)

-- | 'Aihc.Parser.Internal.Decl.fixityDeclPartsParser'.
fixityDeclPartsParser :: P (FixityAssoc, Maybe Int, Maybe IEEntityNamespace, [UnqualifiedName])
fixityDeclPartsParser = do
  assoc <-
    (Infix <$ expectedTok TkKeywordInfix)
      <|> (InfixL <$ expectedTok TkKeywordInfixl)
      <|> (InfixR <$ expectedTok TkKeywordInfixr)
  prec <- optional precedence
  mNamespace <-
    optional
      ( (IEEntityNamespaceType <$ expectedTok TkKeywordType)
          <|> (IEEntityNamespaceData <$ expectedTok TkKeywordData)
      )
  ops <- fixityOperatorParser `sepBy1` expectedTok TkSpecialComma
  pure (assoc, prec, mNamespace, ops)
  where
    precedence =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkInteger n _
            | n <= 9 -> Just (fromInteger n)
          _ -> Nothing
    fixityOperatorParser = label "operator" (symbolic <|> backtick)
    symbolic =
      tokenSatisfy $ \tok ->
        case lexTokenKind tok of
          TkVarSym op -> Just $! mkUnqualifiedNameAt tok NameVarSym op
          TkConSym op -> Just $! mkUnqualifiedNameAt tok NameConSym op
          TkReservedColon -> Just $! mkUnqualifiedNameAt tok NameConSym ":"
          TkReservedRightArrow -> Just $! mkUnqualifiedNameAt tok NameVarSym "->"
          _ -> Nothing
    backtick = do
      expectedTok TkSpecialBacktick
      op <- identifierUnqualifiedNameParserC
      expectedTok TkSpecialBacktick
      pure op

-- | 'Aihc.Parser.Internal.Common.thAnyEnabled'.
thAnyEnabled :: P Bool
thAnyEnabled = do
  thEnabled <- isExtensionEnabled TemplateHaskellQuotes
  thFullEnabled <- isExtensionEnabled TemplateHaskell
  pure (thEnabled || thFullEnabled)
