{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

module Aihc.Parser.Compat
  ( toGhcHsDecl,
    toGhcHsExpr,
    toGhcHsModule,
    toGhcHsModuleDecls,
    parseGhcModule,
    GhcParseError (..),
    AstDifference (..),
    AstMismatch (..),
    formatAstDifference,
    ghcAstDifference,
    dumpGhcAst,
    renderGhcAst,
    sameGhcAst,
  )
where

import Aihc.Parser.Compat.Internal.Compare (AstDifference (..), AstMismatch (..), formatAstDifference, ghcAstDifference)
import Aihc.Parser.Compat.Internal.Convert qualified as Convert
import Aihc.Parser.Compat.Internal.Ghc (GhcParseError (..), normalizeGhcAst, parseGhcModule)
import Aihc.Parser.Syntax (Decl, Expr, Module, moduleDecls)
import Data.ByteString (ByteString)
import Data.Data (Data (..), cast, gmapQ, showConstr, toConstr)
import Data.List (isPrefixOf)
import Data.Maybe (isNothing)
import Data.Proxy (Proxy (..))
import Data.Text (Text)
import GHC.Data.FastString (FastString)
import GHC.Hs (GhcPs, HsModule)
import GHC.Types.Name.Reader (RdrName, rdrNameOcc)
import GHC.Utils.Outputable (Outputable, ppr, showSDocUnsafe)
import Language.Haskell.Syntax.Decls (HsDecl)
import Language.Haskell.Syntax.Expr (HsExpr)

-- | Convert an aihc-parser declaration into the matching ghc-lib-parser AST.
--
-- All locations and exact-print comments in the result are empty/default GHC
-- values.
toGhcHsDecl :: Decl -> HsDecl GhcPs
toGhcHsDecl = Convert.toGhcHsDecl

-- | Convert an aihc-parser expression into the matching ghc-lib-parser AST.
--
-- All locations and exact-print comments in the result are empty/default GHC
-- values.
toGhcHsExpr :: Expr -> HsExpr GhcPs
toGhcHsExpr = Convert.toGhcHsExpr

-- | Convert an aihc-parser module into the matching ghc-lib-parser AST.
--
-- All locations and exact-print comments in the result are empty/default GHC
-- values. The syntax tree of aihc-parser has only the raw text of some
-- pragmas. See 'ghcAstDifference' for the parts that are not exact.
toGhcHsModule :: Module -> HsModule GhcPs
toGhcHsModule = Convert.toGhcHsModule

-- | Convert every declaration in an aihc-parser module into ghc-lib-parser AST
-- declarations.
toGhcHsModuleDecls :: Module -> [HsDecl GhcPs]
toGhcHsModuleDecls = map toGhcHsDecl . moduleDecls

-- | 'True' if 'ghcAstDifference' finds no difference.
sameGhcAst :: (Data a) => a -> a -> Bool
sameGhcAst left right = isNothing (ghcAstDifference left right)

data SomeData = forall a. (Data a) => SomeData a

isIgnoredAnnotationPayload :: (Data a) => a -> Bool
isIgnoredAnnotationPayload value =
  case (showConstr (toConstr value), gmapQ SomeData value) of
    (name, _) | isIgnoredAnnotationCon name -> True
    ("Nothing", []) -> True
    ("Just", [payload]) -> isIgnoredAnnotationSome payload
    ("[]", []) -> True
    (":", [headPayload, tailPayload]) -> isIgnoredAnnotationSome headPayload && isIgnoredAnnotationSome tailPayload
    ("(,)", payloads) -> all isIgnoredAnnotationSome payloads
    _ -> False

isIgnoredAnnotationCon :: String -> Bool
isIgnoredAnnotationCon name =
  any (`isPrefixOf` name) ["Ann", "Ep", "Epa", "NameAnn", "NoEp"]
    || name
      `elem` [ "Anchor",
               "NameSquare",
               "NameParens",
               "NameBackquotes",
               "NoComments",
               "NormalSyntax",
               "UnicodeSyntax",
               "NoSourceText",
               "SourceText"
             ]

isIgnoredAnnotationSome :: SomeData -> Bool
isIgnoredAnnotationSome (SomeData value) =
  isIgnoredAnnotationPayload value

-- | Render a normalized comparison tree for diagnostics.
dumpGhcAst :: (Data a) => a -> String
dumpGhcAst = unlines . dumpLines 0 . normalizeGhcAst

dumpLines :: (Data a) => Int -> a -> [String]
dumpLines depth value =
  let conName = showConstr (toConstr value)
      children = gmapQ SomeData value
   in if isIgnoredDumpPayload value
        then []
        else case (primitiveValue value, conName, children) of
          (Just leaf, _, _) -> [indent depth <> leaf]
          (_, "L", [_, payload]) -> dumpSome depth payload
          _ ->
            let childLines = concatMap (dumpSome (depth + 1)) children
             in if null childLines
                  then [indent depth <> conName]
                  else (indent depth <> conName) : childLines

dumpSome :: Int -> SomeData -> [String]
dumpSome depth (SomeData value) =
  dumpLines depth value

isIgnoredDumpPayload :: (Data a) => a -> Bool
isIgnoredDumpPayload value =
  isIgnoredAnnotationPayload value
    || showConstr (toConstr value)
      `elem` [ "NoExtField",
               "NoExtCon",
               "NoAnnSortKey"
             ]

primitiveValue :: (Data a) => a -> Maybe String
primitiveValue value =
  prim (Proxy @Bool)
    <> prim (Proxy @Char)
    <> prim (Proxy @Int)
    <> prim (Proxy @Integer)
    <> prim (Proxy @Rational)
    <> prim (Proxy @String)
    <> prim (Proxy @Text)
    <> prim (Proxy @ByteString)
    <> prim (Proxy @FastString)
    <> primRdrName
  where
    primRdrName =
      case cast value of
        Just (value' :: RdrName) -> Just (renderGhcAst (rdrNameOcc value'))
        Nothing -> Nothing

    prim :: forall c. (Show c, Data c) => Proxy c -> Maybe String
    prim _ =
      case cast value of
        Just (value' :: c) -> Just (show value')
        Nothing -> Nothing

indent :: Int -> String
indent depth = replicate (depth * 2) ' '

-- | Render a GHC AST value with GHC's pretty-printer.
renderGhcAst :: (Outputable a) => a -> String
renderGhcAst = showSDocUnsafe . ppr
