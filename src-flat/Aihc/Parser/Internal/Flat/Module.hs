{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Module
-- Description : Modules, imports and exports for the flat parser
--
-- Ports of "Aihc.Parser.Internal.Module" and "Aihc.Parser.Internal.Import".
--
-- The two parsers fail on the same modules, and both continue after an error
-- in an import or a declaration. But they do not give the same errors: the
-- megaparsec parser continues at the next @;@, which can be in an inner block.
-- This parser continues at the next top-level item.
module Aihc.Parser.Internal.Flat.Module
  ( moduleParser,
    moduleImportsParser,
  )
where

import Aihc.Parser.Internal.Flat.Common
import Aihc.Parser.Internal.Flat.Decl (declParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Pattern (identifierUnqualifiedNameParser, operatorUnqualifiedNameParser)
import Aihc.Parser.Internal.Flat.Tokens (lexTokenKind, lexTokenSpan)
import Aihc.Parser.Internal.Testing (LexTokenKind (..), opensModuleBlock)
import Aihc.Parser.Syntax
import Control.Monad (when)
import Data.Char (isUpper)
import Data.List qualified as List
import Data.Maybe (isJust)
import Data.Text (Text)
import Data.Text qualified as T

-- | 'Aihc.Parser.Internal.Module.moduleParser', with the errors in source
-- order. The module has the imports and the declarations that the parser could
-- read. An error in the module header stops the parser.
--
-- The megaparsec parser puts the pragmas before the first token aside.
-- It takes each LANGUAGE pragma of them. With a module header, the
-- @module@ token drops the other pragmas. Without a header, the other
-- pragmas are pragma declarations, unless the first token is @import@ or
-- @{@, which drops them.
--
-- A pragma that is a token for GHC is the first token of the module, as in
-- @{-# INLINE f #-}; f = 1@. See 'opensModuleBlock'. The module then has no
-- header, and its block opens at the pragma. The pragma is an item of the
-- block, and it is not one of the pragmas before the first token.
--
-- The first token can also be a @;@, as in @{-# FOO #-}; f = 1@. The module
-- then has no header, and its block opens at the @;@. A @;@ keeps the
-- pragmas.
moduleParser :: P ([ParseFailure], Module)
moduleParser = do
  start <- tokIndex
  prelude <- leadingPragmas
  let languagePragmas = [names | (_, PragmaLanguage names) <- map (fmap pragmaType) prelude]
      otherPragmas = [(sp, p) | (sp, p) <- prelude, not (isLanguagePragma p)]
  env <- askEnv
  let first = start + length prelude
      firstTok = tokenAt env first
  skipToIndex first
  mHeader <- optionalModuleHeader
  let droppedPragmas =
        isJust mHeader
          || lexTokenKind firstTok == TkSpecialLBrace
          || lexTokenKind (tokenAt env (firstItemIndex env first)) == TkKeywordImport
      prefixDecls =
        if droppedPragmas
          then []
          else [DeclSourceSpan sp (DeclPragma p) | (sp, p) <- otherPragmas]
      startSpan
        -- A module with only pragmas starts at the last pragma. Each other
        -- module starts at the first token after the pragmas.
        | lexTokenKind firstTok == TkEOF && first > start = lexTokenSpan (tokenAt env (first - 1))
        | otherwise = lexTokenSpan firstTok
  (errs, (imports, decls), explicitClose) <- moduleBlock $ do
    -- An item in the imports can be neither an import nor a declaration, as
    -- in @imprt A@. The import section then continues after the item. The
    -- second argument is the parts of the import section, the last part first.
    let items errs parts = do
          (importErrs, imports) <- recoverLeadingItems errs importDeclParser
          (allErrs, decls) <- recoverItems importErrs declEnded declParser
          atImport <- nextTokenIs TkKeywordImport
          if atImport
            then items allErrs (imports : parts)
            else pure (allErrs, (List.foldl' (flip (<>)) imports parts, decls))
    items [] []
  endSpan <-
    case explicitClose of
      Just closeSpan -> pure closeSpan
      Nothing -> do
        let eofIndex = envCount env - 1
        pure $
          if eofIndex > 0
            then lexTokenSpan (tokenAt env (eofIndex - 1))
            else lexTokenSpan (tokenAt env eofIndex)
  -- These two fields of 'Module' are lazy. Calculate them here, so that the
  -- module holds no thunk.
  let !moduleSpan = mergeSourceSpans startSpan endSpan
      !allDecls = prefixDecls <> decls
  pure
    ( errs,
      Module
        { moduleSourceSpan = moduleSpan,
          moduleHead = mHeader,
          moduleLanguagePragmas = concat languagePragmas,
          moduleImports = imports,
          moduleDecls = allDecls
        }
    )
  where
    -- GHC reads some pragmas as comments. No separator comes after them.
    declEnded decl =
      case decl of
        DeclSourceSpan _ inner -> declEnded inner
        DeclPragma pragma
          | opensModuleBlock pragma -> atPragmaItemEnd
          | otherwise -> pure True
        _ -> atItemEnd

    isLanguagePragma p =
      case pragmaType p of
        PragmaLanguage _ -> True
        _ -> False

    -- The index of the first token that is not a @;@ or a pragma. The last
    -- token is 'TkEOF', thus the search ends.
    firstItemIndex env j =
      case lexTokenKind (tokenAt env j) of
        TkSpecialSemicolon -> firstItemIndex env (j + 1)
        TkPragma _ -> firstItemIndex env (j + 1)
        _ -> j

-- | The module header and the imports of a module. The parser stops at the
-- first item of the module body that is not an import. It does not parse
-- the declarations, thus it does not find errors in them.
--
-- For a module that the megaparsec parser parses without errors, the result
-- is the same as 'moduleHead' and 'moduleImports' of 'moduleParser'. The
-- errors are those of 'moduleParser' up to the first item that is not an
-- import.
moduleImportsParser :: P ([ParseFailure], (Maybe ModuleHead, [ImportDecl]))
moduleImportsParser = do
  start <- tokIndex
  prelude <- leadingPragmas
  skipToIndex (start + length prelude)
  mHeader <- optionalModuleHeader
  (errs, imports) <- moduleBlockStart (recoverLeadingItems [] importDeclParser)
  pure (reverse (map snd errs), (mHeader, imports))

-- | The pragma tokens at the index that do not open the block of the module,
-- with their spans.
leadingPragmas :: P [(SourceSpan, Pragma)]
leadingPragmas = do
  i <- tokIndex
  env <- askEnv
  let go j
        | j < envCount env,
          TkPragma p <- lexTokenKind (tokenAt env j),
          not (opensModuleBlock p) =
            (lexTokenSpan (tokenAt env j), p) : go (j + 1)
        | otherwise = []
  pure (go i)

-- | The module header, if the next token starts one. The parser usually steps
-- over a pragma token. But no header can come after a pragma that opens the
-- block of the module.
optionalModuleHeader :: P (Maybe ModuleHead)
optionalModuleHeader =
  peekRawTokenKind >>= \case
    Just (TkPragma _) -> pure Nothing
    _ -> optional moduleHeaderParser

-- | 'Aihc.Parser.Internal.Import.moduleHeaderParser'.
moduleHeaderParser :: P ModuleHead
moduleHeaderParser = label "module header" $ withSpan $ do
  expectedTok TkKeywordModule
  name <- moduleNameParser
  mWarning <- optional warningPragmaParser
  exports <- optional exportSpecListParser
  expectedTok TkKeywordWhere
  pure $ \span' ->
    ModuleHead
      { moduleHeadSourceSpan = span',
        moduleHeadName = name,
        moduleHeadWarningPragma = mWarning,
        moduleHeadExports = exports
      }

-- | 'Aihc.Parser.Internal.Common.moduleNameParser'.
moduleNameParser :: P Text
moduleNameParser =
  label "module name" $ tokenSatisfy $ \tok ->
    case lexTokenKind tok of
      TkConId ident | isModuleName ident -> Just ident
      TkQConId modName name ->
        let !full = modName <> "." <> name
         in if isModuleName full then Just full else Nothing
      _ -> Nothing

isModuleName :: Text -> Bool
isModuleName name =
  case T.uncons name of
    Just (c, _)
      | isUpper c ->
          let rest = T.dropWhile (/= '.') name
           in T.null rest || isModuleName (T.drop 1 rest)
    _ -> False

identifierNameParser :: P Name
identifierNameParser = label "name" $ tokenSatisfy identifierName

exportSpecListParser :: P [ExportSpec]
exportSpecListParser = parens (exportSpecParser `sepEndBy` expectedTok TkSpecialComma)

exportSpecParser :: P ExportSpec
exportSpecParser = label "export item" $
  withSpanAnn ExportSourceSpan $
    withPragma warningPragma $ \mWarning ->
      exportModuleParser mWarning <||> exportNameParser mWarning

exportModuleParser :: Maybe Pragma -> P ExportSpec
exportModuleParser mWarning = do
  expectedTok TkKeywordModule
  ExportModule mWarning <$> moduleNameParser

exportNameParser :: Maybe Pragma -> P ExportSpec
exportNameParser mWarning = do
  namespace <- optional exportImportNamespaceParser
  name <- identifierNameParser <|> parens operatorNameParser
  members <- optional membersParser
  pure $
    case members of
      Just MembersAll -> ExportAll mWarning namespace name
      Just (MembersList names) -> ExportWith mWarning namespace name names
      Just (MembersListAll wildcardIndex names) -> ExportWithAll mWarning namespace name wildcardIndex names
      Nothing
        | namespace == Just IEEntityNamespaceType || isTypeName name ->
            ExportAbs mWarning namespace name
        | otherwise ->
            ExportVar mWarning namespace name

data MembersResult
  = MembersAll
  | MembersList [IEBundledMember]
  | MembersListAll Int [IEBundledMember]

-- | 'Aihc.Parser.Internal.Import.membersParser'.
membersParser :: P MembersResult
membersParser =
  parens (parseDotDotFirst <|> parseMemberList <|> pure (MembersList []))
  where
    parseDotDotFirst = do
      expectedTok TkReservedDotDot
      optionalTok TkSpecialComma >>= \case
        False -> pure MembersAll
        True -> MembersListAll 0 <$> memberNameParser `sepBy` expectedTok TkSpecialComma

    parseMemberList = do
      firstMember <- memberNameParser
      parseMemberSegments [firstMember]

    parseMemberSegments members =
      optionalTok TkSpecialComma >>= \case
        False -> pure (MembersList members)
        True ->
          (expectedTok TkReservedDotDot *> parseWildcardTail members)
            <|> do
              nextMember <- memberNameParser
              parseMemberSegments (members <> [nextMember])

    parseWildcardTail members =
      optionalTok TkSpecialComma >>= \case
        False -> pure (MembersListAll (length members) members)
        True -> do
          trailingMembers <- memberNameParser `sepBy` expectedTok TkSpecialComma
          pure (MembersListAll (length members) (members <> trailingMembers))

    memberNameParser = do
      namespace <- optional bundledNamespaceParser
      name <- identifierNameParser <|> parens operatorNameParser
      pure (IEBundledMember namespace name)

-- | 'Text.Megaparsec.sepBy'.
sepBy :: P a -> P sep -> P [a]
sepBy p sep = sepBy1 p sep <|> pure []

isTypeName :: Name -> Bool
isTypeName name =
  case T.uncons (nameText name) of
    Just (c, _) -> isUpper c || c == ':'
    Nothing -> False

-- | 'Aihc.Parser.Internal.Import.importDeclParser'.
importDeclParser :: P ImportDecl
importDeclParser = withSpan $ do
  expectedTok TkKeywordImport
  importedSafe <- optionalTok (TkVarId "safe")
  importedSource <- takePragma $ \p -> case pragmaType p of
    PragmaSource {} -> Just p
    _ -> Nothing
  preQualified <- optionalTok (TkVarId "qualified")
  importedLevel <- optional importLevelParser
  importedPackage <- optional stringTextParser
  importedModule <- moduleNameParser
  postQualified <- nextTokenIs (TkVarId "qualified")
  when (preQualified && postQualified) $
    label "import declaration without duplicate 'qualified'" failHere
  _ <- optionalTok (TkVarId "qualified")
  importAlias <- optionalTokThen (TkVarId "as") moduleNameParser
  importSpec <- optional importSpecParser
  pure $ \span' ->
    ImportDecl
      { importDeclSourceSpan = span',
        importDeclLevel = importedLevel,
        importDeclPackage = importedPackage,
        importDeclSourcePragma = importedSource,
        importDeclSafe = importedSafe,
        importDeclQualified = preQualified || postQualified,
        importDeclQualifiedPost = postQualified,
        importDeclModule = importedModule,
        importDeclAs = importAlias,
        importDeclSpec = importSpec
      }

importLevelParser :: P ImportLevel
importLevelParser =
  (ImportLevelQuote <$ varIdTok "quote")
    <|> (ImportLevelSplice <$ varIdTok "splice")

importSpecParser :: P ImportSpec
importSpecParser = withSpan $ do
  isHiding <- optionalTok (TkVarId "hiding")
  items <- parens (importItemParser `sepEndBy` expectedTok TkSpecialComma)
  pure $ \span' ->
    ImportSpec
      { importSpecSourceSpan = span',
        importSpecHiding = isHiding,
        importSpecItems = items
      }

importItemParser :: P ImportItem
importItemParser = label "import item" $
  withSpanAnn ImportSourceSpan $ do
    namespace <- optional exportImportNamespaceParser
    itemName <- identifierUnqualifiedNameParser <|> parens operatorUnqualifiedNameParser
    let shouldTryMembers =
          case namespace of
            Just _ -> True
            Nothing -> isTypeName (qualifyName Nothing itemName)
    members <- if shouldTryMembers then optional membersParser else pure Nothing
    pure $
      case members of
        Just MembersAll -> ImportItemAll namespace itemName
        Just (MembersList names) -> ImportItemWith namespace itemName names
        Just (MembersListAll wildcardIndex names) -> ImportItemAllWith namespace itemName wildcardIndex names
        Nothing
          | namespace == Just IEEntityNamespaceType || isTypeName (qualifyName Nothing itemName) -> ImportItemAbs namespace itemName
          | otherwise -> ImportItemVar namespace itemName

exportImportNamespaceParser :: P IEEntityNamespace
exportImportNamespaceParser =
  (IEEntityNamespaceType <$ expectedTok TkKeywordType)
    <|> (IEEntityNamespaceData <$ expectedTok TkKeywordData)
    <|> patternNamespaceParser
  where
    patternNamespaceParser = do
      patSynEnabled <- isExtensionEnabled PatternSynonyms
      if patSynEnabled
        then IEEntityNamespacePattern <$ expectedTok TkKeywordPattern
        else failHere

bundledNamespaceParser :: P IEBundledNamespace
bundledNamespaceParser =
  (IEBundledNamespaceType <$ expectedTok TkKeywordType)
    <|> (IEBundledNamespaceData <$ expectedTok TkKeywordData)
