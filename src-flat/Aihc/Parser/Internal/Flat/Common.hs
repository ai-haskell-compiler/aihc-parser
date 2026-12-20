{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Common
-- Description : Shared helpers of the flatparse parser
--
-- Copies of pure helpers from "Aihc.Parser.Internal.Common". This library
-- can import only the exposed modules of the main library.
module Aihc.Parser.Internal.Flat.Common
  ( identifierName,
    mkNameAt,
    mkUnqualifiedNameAt,
    nameToUnqualified,
    foldInfixR,
    parens,
    sepBy1,
    sepEndBy,
    recordFieldNameParser,
    recordFieldsWithWildcardsParser,
  )
where

import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Testing (LexToken (..), LexTokenKind (..))
import Aihc.Parser.Syntax
import Data.Text (Text)

-- | 'Aihc.Parser.Internal.Common.identifierName'.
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

foldInfixR :: (a -> (op, a) -> a) -> a -> [(op, a)] -> a
foldInfixR _ lhs [] = lhs
foldInfixR build lhs ((op, rhs) : rest) =
  build lhs (op, foldInfixR build rhs rest)

-- | 'Aihc.Parser.Internal.Common.parens'. The layout algorithm inserts no
-- virtual token in the parentheses.
parens :: P a -> P a
parens parser = expectedTok TkSpecialLParen *> delimited (parser <* expectedTok TkSpecialRParen)

-- | 'Text.Megaparsec.sepBy1'.
sepBy1 :: P a -> P sep -> P [a]
sepBy1 p sep = (:) <$> p <*> many (sep *> p)

-- | 'Aihc.Parser.Internal.Common.sepEndByDiscard'.
sepEndBy :: P a -> P sep -> P [a]
sepEndBy p sep = sepEndBy1 <|> pure []
  where
    sepEndBy1 = do
      x <- p
      rest <- (sep *> sepEndBy p sep) <|> pure []
      pure (x : rest)

-- | 'Aihc.Parser.Internal.Common.recordFieldNameParser'.
recordFieldNameParser :: P Name
recordFieldNameParser = tokenSatisfy identifierName <|> parens operatorNameParser

-- | 'Aihc.Parser.Internal.Common.operatorNameParser'.
operatorNameParser :: P Name
operatorNameParser =
  tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkVarSym op -> Just (mkNameAt tok Nothing NameVarSym op)
      TkConSym op -> Just (mkNameAt tok Nothing NameConSym op)
      TkQVarSym modName op -> Just (mkNameAt tok (Just modName) NameVarSym op)
      TkQConSym modName op -> Just (mkNameAt tok (Just modName) NameConSym op)
      TkReservedAt -> Just (mkNameAt tok Nothing NameVarSym "@")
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
