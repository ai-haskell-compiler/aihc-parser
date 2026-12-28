-- | Compare the results of aihc-parser and ghc-lib-parser for one module.
module Aihc.Parser.Compat.Module
  ( ModuleComparison (..),
    compareModule,
    describeDisagreement,
    explainDisagreement,
  )
where

import Aihc.Parser (ParserConfig (..), defaultConfig, formatParseErrors, parseModule)
import Aihc.Parser.Compat
import Aihc.Parser.Syntax
import Aihc.Parser.Token (LexToken (..), lexModuleTokensWithExtensions, readModuleHeaderPragmas)
import Data.Char (isAlphaNum)
import Data.Data (Data, cast, gmapQ)
import Data.List (intercalate)
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Hs (GhcPs, HsCmd (..), HsDecl (..), HsExpr (..), HsModule (..), SpliceDecl (..))
import GHC.Types.SrcLoc (unLoc)
import Language.Haskell.Syntax.Decls (SpliceDecoration (..))

-- | The result of 'compareModule'.
data ModuleComparison
  = -- | The comparison does not support the extensions of the module.
    UnsupportedExtensions
  | BothReject
  | -- | Only aihc-parser rejects the module, but the renamer of GHC rejects it
    -- also.
    RenamerRejects
  | -- | Only aihc-parser rejects the module. The fields are the constructor of
    -- the token at the first error, and the text of the errors.
    OnlyAihcRejects String String
  | OnlyGhcRejects GhcParseError
  | -- | The syntax tree of GHC comes first.
    DifferentAst AstDifference
  | SameAst
  deriving (Eq, Show)

-- | Parse a module with aihc-parser and with ghc-lib-parser, and compare the
-- results.
--
-- The base language is Haskell2010. The two parsers use the same extensions:
-- those that aihc-parser finds in the @LANGUAGE@ pragmas.
compareModule :: Text -> ModuleComparison
compareModule source
  | not (supportedExtensions extensions) = UnsupportedExtensions
  | otherwise =
      case (parseModule config source, parseGhcModule extensions source) of
        (([], modu), Right expected) -> maybe SameAst DifferentAst (ghcAstDifference expected (toGhcHsModule modu))
        (([], _), Left ghcError) -> OnlyGhcRejects ghcError
        ((errors@((place, _) : _), _), Right expected)
          | renamerRejects extensions expected -> RenamerRejects
          | otherwise -> OnlyAihcRejects (tokenAt place) (formatParseErrors (parserSourceName config) (Just source) errors)
        ((_ : _, _), Left _) -> BothReject
  where
    pragmas = readModuleHeaderPragmas source
    config = defaultConfig {parserExtensions = languageEditionExtensions (fromMaybe Haskell2010Edition (headerLanguageEdition pragmas))}
    extensions = applyExtensionSettings (applyImpliedExtensions (parserExtensions config)) (headerExtensionSettings pragmas)
    tokenAt place =
      case [lexTokenKind token | token <- lexModuleTokensWithExtensions (parserExtensions config) source, lexTokenSpan token == place] of
        kind : _ -> takeWhile isAlphaNum (show kind)
        [] -> "an unknown token"

-- | A module with @CPP@ needs the preprocessor. GHC does not have
-- @DependentTypes@. Without @ListTuplePuns@, GHC has different constructors for
-- the types of lists and tuples, but the conversion does not know the
-- extensions.
supportedExtensions :: [Extension] -> Bool
supportedExtensions extensions =
  CPP `notElem` extensions && DependentTypes `notElem` extensions && ListTuplePuns `elem` extensions

-- | 'True' for some modules that the parser of GHC accepts but the renamer of
-- GHC always rejects. It is correct that aihc-parser rejects them:
--
-- * An expression at the top level without @TemplateHaskell@.
-- * A @do@ block without statements.
renamerRejects :: [Extension] -> HsModule GhcPs -> Bool
renamerRejects extensions modu =
  (TemplateHaskell `notElem` extensions && or [True | SpliceD _ (SpliceDecl _ _ BareSplice) <- map unLoc (hsmodDecls modu)])
    || hasEmptyDo modu

hasEmptyDo :: (Data a) => a -> Bool
hasEmptyDo value = isEmptyDo || or (gmapQ hasEmptyDo value)
  where
    isEmptyDo =
      case (cast value, cast value) of
        (Just (HsDo _ _ stmts :: HsExpr GhcPs), _) -> null (unLoc stmts)
        (_, Just (HsCmdDo _ stmts :: HsCmd GhcPs)) -> null (unLoc stmts)
        _ -> False

-- | A short description if the parsers disagree. It has no text of the module.
-- Thus two modules that show the same defect usually have the same description.
describeDisagreement :: ModuleComparison -> Maybe String
describeDisagreement comparison =
  case comparison of
    UnsupportedExtensions -> Nothing
    BothReject -> Nothing
    RenamerRejects -> Nothing
    SameAst -> Nothing
    OnlyAihcRejects token _ -> Just ("only aihc-parser gives an error, at " <> token)
    OnlyGhcRejects ghcError -> Just ("only GHC gives an error: " <> intercalate ", " (ghcErrorNames ghcError))
    DifferentAst difference -> Just ("different syntax trees: " <> formatAstDifference "GHC" "aihc-parser" difference)

-- | The details of the disagreement. They can contain text of the module.
explainDisagreement :: ModuleComparison -> Maybe String
explainDisagreement comparison =
  case comparison of
    OnlyAihcRejects _ errors -> Just errors
    OnlyGhcRejects ghcError -> Just (T.unpack (ghcErrorText ghcError))
    DifferentAst difference -> Just (show difference)
    _ -> Nothing
