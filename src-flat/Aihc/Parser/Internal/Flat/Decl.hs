{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Decl
-- Description : Declarations for the flatparse parser
--
-- This module is a port of "Aihc.Parser.Internal.Decl". Each parser has the
-- name of the megaparsec parser that it copies, and it makes the same AST
-- with the same spans.
--
-- Only value declarations are ported. The other declarations start with a
-- keyword or a pragma that "Aihc.Parser.Internal.Flat" does not accept, and
-- type signatures need the @::@ token, which it does not accept either.
module Aihc.Parser.Internal.Flat.Decl
  ( declParser,
  )
where

import Aihc.Parser.Internal.Flat.Expr (equationRhsParser, exprParser, functionBindDecl, functionHeadParser)
import Aihc.Parser.Internal.Flat.Monad
import Aihc.Parser.Internal.Flat.Pattern (patternParser)
import Aihc.Parser.Internal.Testing (LexTokenKind (..))
import Aihc.Parser.Syntax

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
      fallbackDecl = do
        exprFallback <- exprDeclEnabled
        try valueDeclParser
          <|> patternBindDeclParser
          <|> (if exprFallback then exprDeclParser else failHere)
  case tokKind of
    TkVarId {} ->
      case nextTokKind of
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

-- | 'Aihc.Parser.Internal.Decl.valueDeclParser'.
valueDeclParser :: P Decl
valueDeclParser = withSpan $ do
  (headForm, name, pats) <- functionHeadParser
  (\rhs span' -> DeclSourceSpan span' (functionBindDecl span' headForm name pats rhs)) <$> equationRhsParser
