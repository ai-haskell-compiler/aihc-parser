{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE RankNTypes #-}
{-# LANGUAGE ScopedTypeVariables #-}

module Aihc.Parser.Compat.Internal.Ghc
  ( GhcParseError (..),
    compatGhcExtensions,
    normalizeGhcAst,
    parseCompatDecl,
    parseCompatLocatedDecl,
    parseCompatLocatedExpr,
    parseCompatExpr,
    parseGhcLocatedDecl,
    parseGhcLocatedExpr,
    parseGhcModule,
    unsafeParseCompatDecl,
    unsafeParseCompatLocatedDecl,
    unsafeParseCompatExpr,
    unsafeParseCompatLocatedExpr,
  )
where

import Aihc.Parser.Syntax qualified as Syntax
import Control.Exception (SomeException, catch, displayException, evaluate)
import Data.Bifunctor (first)
import Data.Data (Data (..), Typeable, cast)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Text (Text)
import Data.Text qualified as T
import GHC.Data.Bag (bagToList)
import GHC.Data.EnumSet qualified as EnumSet
import GHC.Data.FastString (mkFastString)
import GHC.Data.StringBuffer (stringToStringBuffer)
import GHC.Generics (C1, Constructor (..), D1, Generic (..), M1 (..), (:+:) (..))
import GHC.Hs (GhcPs, HsModule, LHsDecl, LHsExpr)
import GHC.LanguageExtensions.Type qualified as GHC
import GHC.Parser (parseDeclaration, parseExpression, parseModule)
import GHC.Parser.Annotation
  ( EpAnnComments,
    EpaLocation,
    emptyComments,
    noAnnSrcSpan,
  )
import GHC.Parser.Lexer
  ( P,
    PState,
    ParseResult (..),
    Token (..),
    getPsErrorMessages,
    initParserState,
    lexer,
    mkParserOpts,
    unP,
  )
import GHC.Parser.PostProcess (ECP (..), runPV)
import GHC.Types.Error (MsgEnvelope (errMsgDiagnostic), NoDiagnosticOpts (NoDiagnosticOpts), errorsFound, getMessages)
import GHC.Types.SrcLoc
  ( EpaLocation' (..),
    GenLocated (..),
    NoCommentsLocation,
    SrcSpan,
    mkRealSrcLoc,
    noSrcSpan,
    unLoc,
  )
import GHC.Utils.Error (emptyDiagOpts, pprMessages)
import GHC.Utils.Outputable (showSDocUnsafe)
import Language.Haskell.Syntax.Decls (HsDecl)
import Language.Haskell.Syntax.Expr (HsExpr)
import System.IO.Unsafe (unsafePerformIO)

compatGhcExtensions :: [GHC.Extension]
compatGhcExtensions =
  mapMaybe toGhcExtension compatAihcExtensions

compatAihcExtensions :: [Syntax.Extension]
compatAihcExtensions =
  Syntax.effectiveExtensions Syntax.GHC2024Edition $
    map
      Syntax.EnableExtension
      [ Syntax.Arrows,
        Syntax.BlockArguments,
        Syntax.CApiFFI,
        Syntax.ExplicitNamespaces,
        Syntax.ImplicitParams,
        Syntax.JavaScriptFFI,
        Syntax.LambdaCase,
        Syntax.LinearTypes,
        Syntax.MagicHash,
        Syntax.MultiWayIf,
        Syntax.NPlusKPatterns,
        Syntax.OrPatterns,
        Syntax.OverloadedLabels,
        Syntax.OverloadedRecordDot,
        Syntax.ParallelListComp,
        Syntax.PatternSynonyms,
        Syntax.QualifiedDo,
        Syntax.QuasiQuotes,
        Syntax.RecursiveDo,
        Syntax.RequiredTypeArguments,
        Syntax.StarIsType,
        Syntax.StaticPointers,
        Syntax.TemplateHaskell,
        Syntax.TransformListComp,
        Syntax.TupleSections,
        Syntax.TypeAbstractions,
        Syntax.TypeApplications,
        Syntax.UnboxedSums,
        Syntax.UnboxedTuples,
        Syntax.UnicodeSyntax,
        Syntax.ViewPatterns
      ]

parseCompatExpr :: Text -> Either Text (HsExpr GhcPs)
parseCompatExpr source = unLoc <$> parseCompatLocatedExpr source

parseCompatDecl :: Text -> Either Text (HsDecl GhcPs)
parseCompatDecl source = unLoc <$> parseCompatLocatedDecl source

parseCompatLocatedExpr :: Text -> Either Text (LHsExpr GhcPs)
parseCompatLocatedExpr source =
  case parseGhcLocatedExpr compatGhcExtensions source of
    Left err -> Left err
    Right expr -> Right (normalizeGhcAst expr)

parseCompatLocatedDecl :: Text -> Either Text (LHsDecl GhcPs)
parseCompatLocatedDecl source =
  case parseGhcLocatedDecl compatGhcExtensions source of
    Left err -> Left err
    Right decl -> Right (normalizeGhcAst decl)

unsafeParseCompatExpr :: Text -> HsExpr GhcPs
unsafeParseCompatExpr source = unLoc (unsafeParseCompatLocatedExpr source)

unsafeParseCompatDecl :: Text -> HsDecl GhcPs
unsafeParseCompatDecl source = unLoc (unsafeParseCompatLocatedDecl source)

unsafeParseCompatLocatedExpr :: Text -> LHsExpr GhcPs
unsafeParseCompatLocatedExpr source =
  case parseCompatLocatedExpr source of
    Left err -> error ("ghc-lib-parser failed to parse converted expression:\n" <> T.unpack err <> "\nsource:\n" <> T.unpack source)
    Right expr -> expr

unsafeParseCompatLocatedDecl :: Text -> LHsDecl GhcPs
unsafeParseCompatLocatedDecl source =
  case parseCompatLocatedDecl source of
    Left err -> error ("ghc-lib-parser failed to parse converted declaration:\n" <> T.unpack err <> "\nsource:\n" <> T.unpack source)
    Right decl -> decl

parseGhcLocatedExpr :: [GHC.Extension] -> Text -> Either Text (LHsExpr GhcPs)
parseGhcLocatedExpr exts input =
  let opts = mkParserOpts (EnumSet.fromList exts) emptyDiagOpts False False False True
      buffer = stringToStringBuffer (T.unpack input)
      start = mkRealSrcLoc (mkFastString "<aihc-parser-compat>") 1 1
   in case catchPureExceptionText $ case unP parseExpression (initParserState opts buffer start) of
        POk st ecp ->
          case unP (runPV (unECP ecp)) st of
            POk st' (expr :: LHsExpr GhcPs) ->
              if parserStateHasErrors st'
                then Left (renderParserErrors st')
                else case firstSignificantToken st' of
                  Right tok ->
                    case unLoc tok of
                      ITeof -> Right expr
                      _ -> Left ("GHC parser accepted expression prefix but left trailing token: " <> T.pack (show tok))
                  Left lexErr -> Left ("GHC lexer failed while checking for trailing tokens: " <> lexErr)
            PFailed st' -> Left (renderParserErrors st')
        PFailed st -> Left (renderParserErrors st) of
        Left err -> Left ("GHC parser exception: " <> err)
        Right result -> result

parseGhcLocatedDecl :: [GHC.Extension] -> Text -> Either Text (LHsDecl GhcPs)
parseGhcLocatedDecl exts = first ghcErrorText . parseGhcLocatedWith parseDeclaration exts

-- | The errors of ghc-lib-parser.
data GhcParseError = GhcParseError
  { -- | The constructors of the messages, for example @PsErrParse@.
    ghcErrorNames :: [String],
    ghcErrorText :: Text
  }
  deriving (Eq, Show)

-- | Parse a module with ghc-lib-parser. The list of extensions must be
-- complete: the function does not add the implied extensions, and it does not
-- read the @LANGUAGE@ pragmas of the module. It ignores an extension that GHC
-- does not have.
parseGhcModule :: [Syntax.Extension] -> Text -> Either GhcParseError (HsModule GhcPs)
parseGhcModule exts input =
  unLoc <$> parseGhcLocatedWith parseModule (mapMaybe toGhcExtension exts) input

parseGhcLocatedWith :: P a -> [GHC.Extension] -> Text -> Either GhcParseError a
parseGhcLocatedWith parser exts input =
  case catchPureExceptionText $ case unP parser (initParserState opts buffer start) of
    POk st parsed
      | parserStateHasErrors st -> Left (stateError st)
      | otherwise ->
          case firstSignificantToken st of
            Right tok ->
              case unLoc tok of
                ITeof -> Right parsed
                _ -> Left (GhcParseError ["trailing token"] ("GHC parser accepted prefix but left trailing token: " <> T.pack (show tok)))
            Left lexErr -> Left (GhcParseError ["trailing lexer error"] ("GHC lexer failed while checking for trailing tokens: " <> lexErr))
    PFailed st -> Left (stateError st) of
    Left err -> Left (GhcParseError ["exception"] ("GHC parser exception: " <> err))
    Right result -> result
  where
    opts = mkParserOpts (EnumSet.fromList exts) emptyDiagOpts False False False True
    buffer = stringToStringBuffer (T.unpack input)
    start = mkRealSrcLoc (mkFastString "<aihc-parser-compat>") 1 1
    stateError st = GhcParseError (parserErrorNames st) (renderParserErrors st)

-- | The constructors of the errors. The constructors have no text of the input.
parserErrorNames :: PState -> [String]
parserErrorNames st =
  [genericConstructor (from (errMsgDiagnostic message)) | message <- bagToList (getMessages (getPsErrorMessages st))]

class GenericConstructor f where
  genericConstructor :: f p -> String

instance (GenericConstructor f) => GenericConstructor (D1 meta f) where
  genericConstructor (M1 value) = genericConstructor value

instance (GenericConstructor f, GenericConstructor g) => GenericConstructor (f :+: g) where
  genericConstructor (L1 value) = genericConstructor value
  genericConstructor (R1 value) = genericConstructor value

instance (Constructor meta) => GenericConstructor (C1 meta f) where
  genericConstructor = conName

firstSignificantToken :: PState -> Either Text (GenLocated SrcSpan Token)
firstSignificantToken = firstSignificantTokenWithFuel 10000

firstSignificantTokenWithFuel :: Int -> PState -> Either Text (GenLocated SrcSpan Token)
firstSignificantTokenWithFuel fuel st
  | fuel <= 0 = Left "GHC lexer exceeded trailing-token scan limit"
  | otherwise =
      case unP (lexer False pure) st of
        POk st' tok
          | isIgnorableToken (unLoc tok) -> firstSignificantTokenWithFuel (fuel - 1) st'
          | otherwise -> Right tok
        PFailed st' -> Left (renderParserErrors st')

renderParserErrors :: PState -> Text
renderParserErrors st =
  T.pack (showSDocUnsafe (pprMessages NoDiagnosticOpts (getPsErrorMessages st)))

parserStateHasErrors :: PState -> Bool
parserStateHasErrors st = errorsFound (getPsErrorMessages st)

isIgnorableToken :: Token -> Bool
isIgnorableToken tok =
  case tok of
    ITlineComment {} -> True
    ITblockComment {} -> True
    _ -> False

catchPureExceptionText :: a -> Either Text a
catchPureExceptionText value =
  unsafePerformIO $ do
    (Right <$> evaluate value)
      `catch` \(err :: SomeException) ->
        pure (Left (T.pack (displayException err)))
{-# NOINLINE catchPureExceptionText #-}

-- This only catches exceptions raised while evaluating the parser's outer
-- result constructor.  Nested lazy exceptions are still surfaced by callers.

normalizeGhcAst :: (Data a) => a -> a
normalizeGhcAst =
  everywhere
    ( id
        `extT` emptySrcSpan
        `extT` emptyEpaLocation
        `extT` emptyNoCommentsLocation
        `extT` emptyEpAnnComments
    )

emptySrcSpan :: SrcSpan -> SrcSpan
emptySrcSpan _ = noSrcSpan

emptyEpaLocation :: EpaLocation -> EpaLocation
emptyEpaLocation _ = noAnnSrcSpan noSrcSpan

emptyNoCommentsLocation :: NoCommentsLocation -> NoCommentsLocation
emptyNoCommentsLocation _ = EpaSpan noSrcSpan

emptyEpAnnComments :: EpAnnComments -> EpAnnComments
emptyEpAnnComments _ = emptyComments

everywhere :: (forall a. (Data a) => a -> a) -> forall a. (Data a) => a -> a
everywhere f = go
  where
    go :: (Data a) => a -> a
    go = f . gmapT go

extT :: forall a b. (Typeable a, Typeable b) => (a -> a) -> (b -> b) -> a -> a
extT f g x =
  case cast x of
    Just y -> fromMaybe (f x) (cast (g y))
    Nothing -> f x

toGhcExtension :: Syntax.Extension -> Maybe GHC.Extension
toGhcExtension ext =
  case ext of
    Syntax.NondecreasingIndentation ->
      lookupAny ["NondecreasingIndentation", "AlternativeLayoutRule", "AlternativeLayoutRuleTransitional", "RelaxedLayout"]
    _ ->
      lookupAny [toGhcExtensionName ext]
  where
    ghcExtensions = [(show ghcExt, ghcExt) | ghcExt <- [minBound .. maxBound]]

    lookupAny [] = Nothing
    lookupAny (name : names) =
      case lookup name ghcExtensions of
        Just ghcExt -> Just ghcExt
        Nothing -> lookupAny names

    toGhcExtensionName Syntax.CPP = "Cpp"
    toGhcExtensionName Syntax.GeneralizedNewtypeDeriving = "GeneralisedNewtypeDeriving"
    toGhcExtensionName Syntax.SafeHaskell = "Safe"
    toGhcExtensionName Syntax.Trustworthy = "Trustworthy"
    toGhcExtensionName Syntax.UnsafeHaskell = "Unsafe"
    toGhcExtensionName Syntax.Rank2Types = "RankNTypes"
    toGhcExtensionName Syntax.PolymorphicComponents = "RankNTypes"
    toGhcExtensionName other = T.unpack (Syntax.extensionName other)
