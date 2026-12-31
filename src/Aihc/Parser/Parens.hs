{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE OverloadedStrings #-}

-- |
-- Module      : Aihc.Parser.Parens
-- Description : Parenthesization pass for AST
--
-- This module provides a parenthesization pass that inserts 'EParen', 'PParen',
-- 'TParen', and 'CmdPar' nodes at all required positions in the AST. After this
-- pass, the pretty-printer can format code without worrying about parentheses.
--
-- The pass is __idempotent__: calling it twice produces the same result as
-- calling it once. It never adds unnecessary parentheses, so parsed code
-- (which already has explicit paren nodes from the source) is not modified.
--
-- __Entry points:__
--
-- * 'addModuleParens'  — parenthesise an entire module
-- * 'addDeclParens'    — parenthesise a declaration
-- * 'addExprParens'    — parenthesise an expression
-- * 'addPatternParens' — parenthesise a pattern
-- * 'addSignatureTypeParens' — parenthesise a signature type
-- * 'addTypeParens'          — parenthesise a plain type
module Aihc.Parser.Parens
  ( addModuleParens,
    addDeclParens,
    addExprParens,
    addPatternParens,
    addSignatureTypeParens,
    addTypeParens,
  )
where

import Aihc.Parser.Syntax
import Data.Bifunctor (bimap, first)
import Data.Char (isHexDigit)
import Data.Maybe (isJust)
import Data.Text qualified as T

-- $setup
-- >>> :set -XOverloadedStrings
-- >>> import Aihc.Parser.Shorthand (Shorthand(..))
-- >>> import Aihc.Parser.Syntax

-- ---------------------------------------------------------------------------
-- Helpers
-- ---------------------------------------------------------------------------

-- | Wrap an expression in 'EParen' if the predicate holds, unless it is
-- already parenthesised.
wrapExpr :: Bool -> Expr -> Expr
wrapExpr True (ESourceSpan ann sub) = ESourceSpan ann (wrapExpr True sub)
wrapExpr True e@EParen {} = e
wrapExpr True e = EParen e
wrapExpr False e = e

wrapCmd :: Bool -> Cmd -> Cmd
wrapCmd True (CmdSourceSpan ann sub) = CmdSourceSpan ann (wrapCmd True sub)
wrapCmd True c@CmdPar {} = c
wrapCmd True c = CmdPar c
wrapCmd False c = c

-- | Wrap a pattern in 'PParen' if the predicate holds, unless already wrapped.
wrapPat :: Bool -> Pattern -> Pattern
wrapPat True (PSourceSpan ann sub) = PSourceSpan ann (wrapPat True sub)
wrapPat True p@PParen {} = p
wrapPat True p = PParen p
wrapPat False p = p

-- | Wrap a type in 'TParen' if the predicate holds, unless already wrapped.
wrapTy :: Bool -> Type -> Type
wrapTy True (TSourceSpan ann sub) = TSourceSpan ann (wrapTy True sub)
wrapTy True t@TParen {} = t
wrapTy True t = TParen t
wrapTy False t = t

-- ---------------------------------------------------------------------------
-- Expression classification helpers (mirrored from Pretty.hs)
-- ---------------------------------------------------------------------------

-- | Check if an expression is a "block expression" that can appear without
-- parentheses as a function argument when BlockArguments is enabled.
isBlockExpr :: Expr -> Bool
isBlockExpr = \case
  ESourceSpan _ sub -> isBlockExpr sub
  EIf {} -> True
  EMultiWayIf {} -> True
  ECase {} -> True
  EDo {} -> True
  ELambdaPats {} -> True
  ELambdaCase {} -> True
  ELambdaCases {} -> True
  ELetDecls {} -> True
  EProc {} -> True
  _ -> False

-- | Check if an expression is "greedy" - i.e., it could consume trailing syntax.
isGreedyExpr :: Expr -> Bool
isGreedyExpr = \case
  ESourceSpan _ sub -> isGreedyExpr sub
  ECase {} -> True
  EIf {} -> True
  EMultiWayIf {} -> True
  ELambdaPats {} -> True
  ELambdaCase {} -> True
  ELambdaCases {} -> True
  ELetDecls {} -> True
  EDo {} -> True
  EProc {} -> True
  EApp _ arg | isBlockExpr arg -> isOpenEnded arg
  EApp _ arg -> isGreedyExpr arg
  EStatic arg | isBlockExpr arg -> isOpenEnded arg
  EStatic arg -> isGreedyExpr arg
  _ -> False

-- | Check if an expression is "open-ended" - its rightmost component can
-- capture a trailing where clause.
isOpenEnded :: Expr -> Bool
isOpenEnded = \case
  ESourceSpan _ sub -> isOpenEnded sub
  ECase _ alts -> not (null alts)
  EIf {} -> True
  EMultiWayIf {} -> True
  ELambdaPats {} -> True
  ELetDecls {} -> True
  EProc {} -> True
  ENegate inner -> isOpenEnded inner
  EInfix _ _ rhs -> isOpenEnded rhs
  EApp _ arg | isBlockExpr arg -> isOpenEnded arg
  EStatic arg | isBlockExpr arg -> isOpenEnded arg
  EPragma _ inner -> isOpenEnded inner
  _ -> False

-- | Does the pretty-printed form of an expression end with @:: Type@?
endsWithTypeSig :: Expr -> Bool
endsWithTypeSig = \case
  ESourceSpan _ sub -> endsWithTypeSig sub
  ETypeSig {} -> True
  ELetDecls _ body -> endsWithTypeSig body
  ELambdaPats _ body -> endsWithTypeSig body
  EMultiWayIf rhss ->
    case reverse rhss of
      grhs : _ -> endsWithTypeSig (guardedRhsBody grhs)
      [] -> False
  ENegate inner -> endsWithTypeSig inner
  EInfix _ _ rhs -> endsWithTypeSig rhs
  EApp _ arg -> endsWithTypeSig arg
  EStatic arg -> endsWithTypeSig arg
  EIf _ _ no -> endsWithTypeSig no
  EPragma _ inner -> endsWithTypeSig inner
  _ -> False

-- | Check whether an expression needs parenthesization before a record dot.
-- Qualified constructors (e.g., @A.B@), ambiguous TH name quotes, TH splices
-- (@$x@, @$$x@), primitive literals, MagicHash literals, and identifiers ending in @#@ all
-- need parens to prevent ambiguity:
-- - Qualified constructors: @A.B.field@ is the qualified name @A.B.field@.
--   Qualified variables are safe: as in GHC, @A.x.field@ is @A.x@, then
--   field access with @.field@.
-- - TH quotes: @'M.x.field@ looks like quoting the qualified name @M.x.field@
-- - TH splices: the splice body has the same rules as a plain name, thus
--   @$A.B.field@ is the splice @$A.B.field@. @$x.field@ and @$A.x.field@ are
--   field access on the splice.
-- - Primitive numeric literals: @10#.field@ makes @#.@ part of an operator
-- - MagicHash: @'c'#.field@ or @x#.field@ — the @#.@ merges into an operator
needsParensBeforeDot :: Expr -> Bool
needsParensBeforeDot = \case
  ESourceSpan _ sub -> needsParensBeforeDot sub
  ENegate inner -> startsWithPrimitiveLiteral inner
  EVar name -> nameNeedsParensBeforeDot name
  ETHSplice body -> spliceBodyNeedsParensBeforeDot body
  ETHTypedSplice body -> spliceBodyNeedsParensBeforeDot body
  -- Most TH value name quotes are already delimited enough for record dot:
  -- @'x.field@, @'().field@, and @'(M.+).field@ parse as field access.
  -- Qualified identifiers are different: @'M.x.field@ quotes @M.x.field@.
  -- Hash-ending names also need grouping because @'x#.field@ does not parse
  -- as record-dot access on the quoted name.
  ETHNameQuote body -> thNameQuoteNeedsParensBeforeDot body
  -- TH type name quotes need the same distinction.  Built-in type
  -- constructors are accepted as @''().field@ and @''[].field@, while
  -- @''T.field@ and @''(T).field@ are rejected unless the quote is grouped.
  ETHTypeNameQuote ty -> thTypeNameQuoteNeedsParensBeforeDot ty
  EInt _ nt _ -> nt /= TInteger
  EFloat _ ft _ -> ft /= TFractional
  -- MagicHash literals: the trailing # merges with . to form an operator
  ECharHash {} -> True
  EStringHash {} -> True
  _ -> False

spliceBodyNeedsParensBeforeDot :: Expr -> Bool
spliceBodyNeedsParensBeforeDot = \case
  ESourceSpan _ sub -> spliceBodyNeedsParensBeforeDot sub
  -- The splice body ends at the name. Thus the name rules are the same as
  -- for a plain name: @$A.x.field@ is field access on @$A.x@, but
  -- @$A.B.field@ is the splice @$A.B.field@.
  EVar name -> nameNeedsParensBeforeDot name
  EInt _ nt _ -> nt /= TInteger
  EFloat _ ft _ -> ft /= TFractional
  ECharHash {} -> True
  EStringHash {} -> True
  _ -> False

nameNeedsParensBeforeDot :: Name -> Bool
nameNeedsParensBeforeDot name =
  T.isSuffixOf "#" (nameText name)
    || ( isJust (nameQualifier name)
           && case nameType name of
             -- A qualifier segment comes only after a conid segment, thus
             -- @A.x.field@ lexes as @A.x@, then @.field@.
             NameVarId -> False
             NameConId -> True
             NameVarSym -> False
             NameConSym -> False
       )

thNameQuoteNeedsParensBeforeDot :: Expr -> Bool
thNameQuoteNeedsParensBeforeDot = \case
  ESourceSpan _ sub -> thNameQuoteNeedsParensBeforeDot sub
  EVar name ->
    T.isSuffixOf "#" (nameText name)
      || ( isJust (nameQualifier name)
             && case nameType name of
               NameVarId -> True
               NameConId -> True
               NameVarSym -> False
               NameConSym -> False
         )
  _ -> False

thTypeNameQuoteNeedsParensBeforeDot :: Type -> Bool
thTypeNameQuoteNeedsParensBeforeDot = \case
  TSourceSpan _ sub -> thTypeNameQuoteNeedsParensBeforeDot sub
  TCon name _ ->
    case nameType name of
      NameVarSym -> False
      NameConSym -> False
      _ -> True
  TTuple {} -> False
  TBuiltinCon {} -> False
  TList _ [] -> False
  _ -> True

-- | Check whether an expression's pretty-printed form starts with a block form.
startsWithBlockExpr :: Expr -> Bool
startsWithBlockExpr = \case
  ESourceSpan _ sub -> startsWithBlockExpr sub
  EInfix lhs _ _ -> startsWithBlockExpr lhs
  EApp fn _ -> startsWithBlockExpr fn
  ERecordUpd base _ -> startsWithBlockExpr base
  EGetField base _ -> startsWithBlockExpr base
  ETypeSig inner _ -> startsWithBlockExpr inner
  ETypeApp fn _ -> startsWithBlockExpr fn
  expr -> isBlockExpr expr

-- | Check whether an expression starts with a primitive (unboxed) numeric
-- literal.  This matters before record-dot syntax: @10#.field@ is tokenized
-- differently from @(10#).field@.  Negation itself prints with a separating
-- space, so @- 10#@ does not merge into a negative primitive literal token.
startsWithPrimitiveLiteral :: Expr -> Bool
startsWithPrimitiveLiteral = go
  where
    go (ESourceSpan _ sub) = go sub
    go (EInt _ nt _) = nt /= TInteger
    go (EFloat _ ft _) = ft /= TFractional
    go (EApp fn _) = go fn
    go (ERecordUpd base _) = go base
    go (ETypeApp fn _) = go fn
    go (ETypeSig inner _) = go inner
    go _ = False

-- ---------------------------------------------------------------------------
-- Expression contexts
-- ---------------------------------------------------------------------------

data ExprCtx
  = CtxInfixRhs Bool
  | CtxInfixLhs
  | CtxAppFun
  | CtxAppArg
  | CtxAppArgNoParens
  | CtxAppArgGreedy
  | CtxSectionRhs
  | CtxTypeSigBody
  | CtxGuarded

needsExprParens :: ExprCtx -> Expr -> Bool
needsExprParens ctx (ESourceSpan _ sub) = needsExprParens ctx sub
needsExprParens ctx expr =
  case ctx of
    CtxInfixRhs protectOpenEnded ->
      case expr of
        -- The expression parser builds left-associated chains, so a nested
        -- infix expression on the RHS only appears when the source had
        -- explicit parentheses.
        EInfix {} -> True
        ETypeSig {} -> True
        _ | protectOpenEnded && absorbsFollowingInfix expr -> True
        -- ENegate does NOT need parenthesization in infix RHS position.
        -- GHC already rejects `x + - 1` (precedence >= 6) at parse time,
        -- so any ENegate appearing as the RHS of an infix operator in a
        -- successfully parsed module is guaranteed to be valid without
        -- parentheses. Wrapping in EParen would introduce a spurious HsPar
        -- in the GHC AST, causing roundtrip fingerprint mismatches.
        _ -> False
    CtxInfixLhs ->
      case expr of
        ETypeSig {} -> True
        -- A pragma at the start applies to the full expression, and not only
        -- to the first operand.
        EPragma {} -> True
        EMultiWayIf {} -> False
        -- ENegate needs parenthesization when its inner expression is
        -- open-ended (e.g. ends with a `let` body).  Without parens, the
        -- parser re-reads `- f let {} in x \`op\` y` as
        -- `-(f (let {} in (x \`op\` y)))` because the `let` body greedily
        -- consumes the infix.  For non-greedy inner expressions (plain
        -- variables, literals, etc.) no parens are needed: `-x + 1` is
        -- correctly re-parsed as `(-x) + 1`.
        ENegate inner -> isOpenEnded inner
        ECase {} -> False
        _ -> isOpenEnded expr
    CtxAppFun ->
      case expr of
        ENegate {} -> True
        EPragma {} -> True
        _ -> False
    CtxAppArg ->
      case expr of
        _ | endsWithTypeSig expr -> True
        _ | isBlockExpr expr -> False
        -- A pragma as a function argument needs parens: `fn {-# P #-} x` is
        -- ambiguous; `fn ({-# P #-} x)` is unambiguous.
        EPragma {} -> True
        _ -> False
    CtxAppArgNoParens ->
      False
    CtxAppArgGreedy ->
      case expr of
        ECase {} -> False
        EPragma {} -> True
        _ -> isGreedyExpr expr
    CtxSectionRhs ->
      case expr of
        ETypeSig {} -> True
        EPragma {} -> True
        _ -> False
    CtxTypeSigBody ->
      case expr of
        ETypeSig {} -> True
        EPragma {} -> True
        ENegate inner -> isGreedyExpr inner || isOpenEnded inner || endsWithTypeSig inner
        ELambdaPats {} -> True
        ECase {} -> False
        EMultiWayIf {} -> False
        EDo {} -> False
        ELambdaCase {} -> False
        ELambdaCases {} -> False
        _ -> isOpenEnded expr
    CtxGuarded -> isGreedyExpr expr

exprCtxPrec :: ExprCtx -> Expr -> Int
exprCtxPrec ctx expr =
  case ctx of
    CtxInfixRhs _
      | isGreedyExpr expr -> 0
      | otherwise -> 1
    CtxInfixLhs
      | isBlockExpr expr -> 0
      | EPragma {} <- peelExprSourceSpan expr -> 0
      | otherwise -> 1
    CtxAppFun -> 2
    CtxAppArg
      | isBlockExpr expr -> 0
      | otherwise -> 3
    CtxAppArgNoParens -> 0
    CtxAppArgGreedy
      | isBlockExpr expr -> 0
      | otherwise -> 3
    CtxSectionRhs -> 0
    CtxTypeSigBody
      | ECase {} <- peelExprSourceSpan expr -> 0
      | EMultiWayIf {} <- peelExprSourceSpan expr -> 0
      | EDo {} <- peelExprSourceSpan expr -> 0
      | EPragma {} <- peelExprSourceSpan expr -> 0
      | otherwise -> 1
    CtxGuarded -> 0

-- | Parenthesize a left section operand while protecting any rightmost infix
-- RHS from reassociating with the section operator.
addSectionLhsParens :: Expr -> Expr
addSectionLhsParens expr =
  case peelExprSourceSpan expr of
    EInfix lhs op rhs ->
      EInfix
        (addExprParensIn CtxInfixLhs lhs)
        op
        (addSectionInfixRhsParens rhs)
    ENegate inner
      | isGreedyExpr inner || isOpenEnded inner ->
          wrapExpr True (addExprParens expr)
    EPragma {} -> wrapExpr True (addExprParens expr)
    _ -> addExprParensPrec 1 expr
  where
    addSectionInfixRhsParens rhs =
      case peelExprSourceSpan rhs of
        EInfix {} -> wrapExpr True (addSectionLhsParens rhs)
        _ | isOpenEnded rhs -> wrapExpr True (addExprParens rhs)
        _ -> addExprParensIn (CtxInfixRhs False) rhs

-- ---------------------------------------------------------------------------
-- Type contexts
-- ---------------------------------------------------------------------------

data TypeCtx
  = CtxTypeFunArg
  | CtxTypeInfixRhs
  | CtxTypeDelimitedInfixRhs
  | CtxTypeAppFun
  | CtxTypeAppArg
  | CtxTypeDelimitedAppArg
  | CtxTypeAppVisibleArg
  | CtxTypeDelimitedAppVisibleArg
  | CtxTypeFamilyOperand
  | CtxTypeAtom
  | CtxKindSig

needsTypeParens :: TypeCtx -> Type -> Bool
needsTypeParens ctx (TSourceSpan _ sub) = needsTypeParens ctx sub
needsTypeParens ctx ty =
  case ctx of
    CtxTypeFunArg ->
      case ty of
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        -- TImplicitParam parses greedily: ?x :: T -> U absorbs -> U into the
        -- implicit param type, so TFun (TImplicitParam ..) .. needs parens.
        TImplicitParam {} -> True
        _ -> False
    CtxTypeInfixRhs ->
      case ty of
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TImplicitParam {} -> True
        _ -> False
    CtxTypeDelimitedInfixRhs ->
      case ty of
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TImplicitParam {} -> True
        _ -> False
    CtxTypeAppFun ->
      case ty of
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        TImplicitParam {} -> True
        _ -> False
    CtxTypeAppArg ->
      case ty of
        TQuasiQuote {} -> False
        TApp {} -> True
        TTypeApp {} -> True
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        TImplicitParam {} -> True
        TSplice {} -> False
        _ -> False
    CtxTypeDelimitedAppArg ->
      case ty of
        TQuasiQuote {} -> False
        TApp {} -> True
        TTypeApp {} -> True
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        TImplicitParam {} -> True
        TSplice {} -> False
        _ -> False
    CtxTypeAppVisibleArg ->
      case ty of
        TQuasiQuote {} -> False
        TApp {} -> True
        TTypeApp {} -> True
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        -- TStar renders as @*@, which merges with the preceding @\@@ in
        -- visible type application to form a single operator token @\@*@.
        TStar {} -> True
        -- TSplice renders with a leading '$', which merges with the preceding
        -- visible type-application '@' into an operator token.
        TSplice {} -> True
        -- TImplicitParam parses greedily: as a TApp argument ?x :: T -> U absorbs
        -- the surrounding -> U into the implicit param type.
        TImplicitParam {} -> True
        _ -> False
    CtxTypeDelimitedAppVisibleArg ->
      case ty of
        TQuasiQuote {} -> False
        TApp {} -> True
        TTypeApp {} -> True
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        TStar {} -> True
        TSplice {} -> True
        TImplicitParam {} -> True
        _ -> False
    CtxTypeFamilyOperand ->
      case ty of
        TForall {} -> True
        TExists {} -> True
        TFun {} -> True
        TContext {} -> True
        TInfix {} -> True
        TImplicitParam {} -> True
        TKindSig {} -> True
        _ -> False
    CtxTypeAtom ->
      case ty of
        TVar {} -> False
        TCon {} -> False
        TBuiltinCon {} -> False
        TImplicitParam {} -> False
        TTypeLit {} -> False
        TStar {} -> False
        TQuasiQuote {} -> False
        TList {} -> False
        TTuple {} -> False
        TUnboxedSum {} -> False
        TParen {} -> False
        TKindSig {} -> False
        TWildcard {} -> False
        TInfix {} -> True
        _ -> True
    CtxKindSig ->
      case ty of
        TKindSig {} -> False
        _ -> True

-- ---------------------------------------------------------------------------
-- Guard contexts
-- ---------------------------------------------------------------------------

data GuardArrow = GuardArrow | GuardEquals

guardExprNeedsParensWith :: (Type -> Bool) -> GuardArrow -> Expr -> Bool
guardExprNeedsParensWith typeSigNeedsParens arrow = \case
  ESourceSpan _ sub -> guardExprNeedsParensWith typeSigNeedsParens arrow sub
  ETypeSig _ ty ->
    case arrow of
      GuardArrow -> typeSigNeedsParens ty
      GuardEquals -> False
  EApp _ arg | isBlockExpr arg -> guardExprNeedsParensWith typeSigNeedsParens arrow arg
  EStatic arg | isBlockExpr arg -> guardExprNeedsParensWith typeSigNeedsParens arrow arg
  expr ->
    case arrow of
      GuardArrow -> trailingTypeSigNeedsParens typeSigNeedsParens expr
      GuardEquals -> False

trailingTypeSigNeedsParens :: (Type -> Bool) -> Expr -> Bool
trailingTypeSigNeedsParens typeSigNeedsParens expr =
  case expr of
    ESourceSpan _ sub -> trailingTypeSigNeedsParens typeSigNeedsParens sub
    ETypeSig _ ty -> typeSigNeedsParens ty
    ELetDecls _ body -> trailingTypeSigNeedsParens typeSigNeedsParens body
    ELambdaPats _ body -> trailingTypeSigNeedsParens typeSigNeedsParens body
    EInfix _ _ rhs -> trailingTypeSigNeedsParens typeSigNeedsParens rhs
    EApp _ arg -> trailingTypeSigNeedsParens typeSigNeedsParens arg
    EStatic arg -> trailingTypeSigNeedsParens typeSigNeedsParens arg
    EIf _ _ no -> trailingTypeSigNeedsParens typeSigNeedsParens no
    _ -> False

typeHasFunctionArrow :: Type -> Bool
typeHasFunctionArrow ty =
  case ty of
    TSourceSpan _ sub -> typeHasFunctionArrow sub
    TParen sub -> typeHasFunctionArrow sub
    TForall _ inner -> typeHasFunctionArrow inner
    TExists _ inner -> typeHasFunctionArrow inner
    TContext _ inner -> typeHasFunctionArrow inner
    TKindSig lhs rhs -> typeHasFunctionArrow lhs || typeHasFunctionArrow rhs
    TFun {} -> True
    _ -> False

-- ---------------------------------------------------------------------------
-- Module
-- ---------------------------------------------------------------------------

-- | Parenthesise an entire module.
--
-- >>> shorthand $ addModuleParens (Module noSourceSpan Nothing [] [] [DeclTypeSig ["f"] (TKindSig TWildcard TWildcard)])
-- Module {[DeclTypeSig ["f"] (TParen (TKindSig (TWildcard) (TWildcard)))]}
--
-- >>> shorthand $ addModuleParens (Module noSourceSpan Nothing [] [] [DeclTypeSig ["f"] (TCon "Int" Unpromoted)])
-- Module {[DeclTypeSig ["f"] (TCon "Int")]}
addModuleParens :: Module -> Module
addModuleParens modu =
  modu
    { moduleDecls = map addDeclParens (moduleDecls modu)
    }

-- ---------------------------------------------------------------------------
-- Declarations
-- ---------------------------------------------------------------------------

-- | Parenthesise a declaration.
--
-- >>> shorthand $ addDeclParens (DeclTypeSig ["f"] (TKindSig TWildcard TWildcard))
-- DeclTypeSig ["f"] (TParen (TKindSig (TWildcard) (TWildcard)))
--
-- >>> shorthand $ addDeclParens (DeclTypeSig ["f"] (TCon "Int" Unpromoted))
-- DeclTypeSig ["f"] (TCon "Int")
addDeclParens :: Decl -> Decl
addDeclParens decl =
  case decl of
    DeclSourceSpan ann sub -> DeclSourceSpan ann (addDeclParens sub)
    DeclValue vdecl -> DeclValue (addValueDeclParens vdecl)
    DeclImplicitParam name body whereDecls ->
      DeclImplicitParam name (addExprParens body) (fmap (map addDeclParens) whereDecls)
    DeclTypeSig names ty -> DeclTypeSig names (addSignatureTypeParens ty)
    DeclPatSyn ps -> DeclPatSyn (addPatSynDeclParens ps)
    DeclPatSynSig names ty -> DeclPatSynSig names (addSignatureTypeParens ty)
    DeclStandaloneKindSig name kind -> DeclStandaloneKindSig name (addStandaloneKindSigParens kind)
    DeclFixity {} -> decl
    DeclRoleAnnotation {} -> decl
    DeclTypeSyn synDecl ->
      DeclTypeSyn (synDecl {typeSynHead = addBinderHeadParens (typeSynHead synDecl), typeSynBody = addTypeParens (typeSynBody synDecl)})
    DeclData dataDecl -> DeclData (addDataDeclParens dataDecl)
    DeclTypeData dataDecl -> DeclTypeData (addDataDeclParens dataDecl)
    DeclNewtype newtypeDecl -> DeclNewtype (addNewtypeDeclParens newtypeDecl)
    DeclClass classDecl -> DeclClass (addClassDeclParens classDecl)
    DeclInstance instanceDecl -> DeclInstance (addInstanceDeclParens instanceDecl)
    DeclStandaloneDeriving derivingDecl -> DeclStandaloneDeriving (addStandaloneDerivingParens derivingDecl)
    DeclDefault tys -> DeclDefault (map addSignatureTypeParens tys)
    DeclForeign foreignDecl -> DeclForeign (addForeignDeclParens foreignDecl)
    DeclSplice body -> DeclSplice (addDeclSpliceParens body)
    DeclTypeFamilyDecl tf -> DeclTypeFamilyDecl (addTypeFamilyDeclParens tf)
    DeclDataFamilyDecl df -> DeclDataFamilyDecl (addDataFamilyDeclParens df)
    DeclTypeFamilyInst tfi -> DeclTypeFamilyInst (addTypeFamilyInstParens tfi)
    DeclDataFamilyInst dfi -> DeclDataFamilyInst (addDataFamilyInstParens dfi)
    DeclPragma {} -> decl
    DeclRules rules -> DeclRules (map addRuleDeclParens rules)

-- | Parenthesize the sides and binder types of a rewrite rule. The
-- left-hand side is followed by @=@ on the same line, so a side whose
-- rightmost part would take the @=@ into itself is wrapped.
addRuleDeclParens :: RuleDecl -> RuleDecl
addRuleDeclParens rule =
  rule
    { ruleTypeBinders = map addTyVarBinderParens (ruleTypeBinders rule),
      ruleBinders = map addRuleBinderParens (ruleBinders rule),
      ruleLhs = wrapExpr (lhsNeedsParens (ruleLhs rule)) (addExprParens (ruleLhs rule)),
      ruleRhs = addExprParens (ruleRhs rule)
    }
  where
    lhsNeedsParens expr = isGreedyExpr expr || isOpenEnded expr || endsWithTypeSig expr
    addRuleBinderParens binder =
      binder {ruleBinderType = fmap addSignatureTypeParens (ruleBinderType binder)}

addDeclSpliceParens :: Expr -> Expr
addDeclSpliceParens = addExprParens

addValueDeclParens :: ValueDecl -> ValueDecl
addValueDeclParens vdecl =
  case vdecl of
    PatternBind multTag pat rhs -> PatternBind multTag (addPatternBindLhsParens pat rhs) (addRhsParens rhs)
    FunctionBind name matches -> FunctionBind name (map (addMatchParens name) matches)

addPatternBindLhsParens :: Pattern -> Rhs Expr -> Pattern
addPatternBindLhsParens pat rhs =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addPatternBindLhsParens sub rhs)
    PTypeSig inner ty ->
      wrapPat
        (typedPatternBindLhsNeedsParens inner)
        (PTypeSig (addPatternInfixOperandParens inner) (addSignatureTypeParens ty))
    -- A bare @n + 1 = e@ defines @(+)@.  Keep the parentheses so that the
    -- declaration stays a pattern binding.  With a type signature, as in
    -- @n + 1 :: Int = e@, the declaration is always a pattern binding.
    _ -> wrapLeadingNPlusK (addPatternParens pat)

typedPatternBindLhsNeedsParens :: Pattern -> Bool
typedPatternBindLhsNeedsParens (PSourceSpan _ sub) = typedPatternBindLhsNeedsParens sub
typedPatternBindLhsNeedsParens (PCon _ typeArgs args) =
  not (null typeArgs) || not (null args)
-- An unapplied built-in constructor already carries its own delimiters, so
-- @let (,) :: ty = e@ parses without more parentheses.
typedPatternBindLhsNeedsParens (PBuiltinCon _ typeArgs args) =
  not (null typeArgs) || not (null args)
typedPatternBindLhsNeedsParens _ = False

addMatchParens :: UnqualifiedName -> Match -> Match
addMatchParens name match =
  match
    { matchPats = addFunctionHeadPats name (matchHeadForm match) (matchPats match),
      matchRhs = addRhsParens (matchRhs match)
    }

addFunctionHeadPats :: UnqualifiedName -> MatchHeadForm -> [Pattern] -> [Pattern]
addFunctionHeadPats _name headForm pats =
  case headForm of
    MatchHeadPrefix -> map addFunctionHeadPatternAtomParens pats
    MatchHeadInfix ->
      case pats of
        lhs : rhs : tailPats ->
          let lhs' = addInfixFunctionHeadPatternAtomParens lhs
              rhs' = addInfixFunctionHeadPatternAtomParens rhs
           in case tailPats of
                [] -> [lhs', rhs']
                _ ->
                  -- When infix head has tail pats, the infix part is wrapped in parens
                  -- and tail pats use function head atom rules
                  lhs' : rhs' : map addFunctionHeadPatternAtomParens tailPats
        _ -> map addFunctionHeadPatternAtomParens pats

addRhsParens :: Rhs Expr -> Rhs Expr
addRhsParens rhs =
  case rhs of
    UnguardedRhs sp body whereDecls ->
      UnguardedRhs sp (addExprParens body) (fmap (map addDeclParens) whereDecls)
    GuardedRhss sp guards whereDecls ->
      GuardedRhss sp (map (addGuardedRhsParens GuardEquals) guards) (fmap (map addDeclParens) whereDecls)

addGuardedRhsParens :: GuardArrow -> GuardedRhs Expr -> GuardedRhs Expr
addGuardedRhsParens arrow grhs =
  grhs
    { guardedRhsGuards = addGuardQualifiersParens arrow (guardedRhsGuards grhs),
      guardedRhsBody = addExprParens (guardedRhsBody grhs)
    }

addGuardQualifiersParens :: GuardArrow -> [GuardQualifier] -> [GuardQualifier]
addGuardQualifiersParens arrow quals =
  case quals of
    [] -> []
    [qual] -> [addGuardQualifierParens arrow True qual]
    qual : rest -> addGuardQualifierParens arrow False qual : addGuardQualifiersParens arrow rest

addGuardQualifierParens :: GuardArrow -> Bool -> GuardQualifier -> GuardQualifier
addGuardQualifierParens arrow isLast qual =
  case qual of
    GuardSourceSpan ann inner -> GuardSourceSpan ann (addGuardQualifierParens arrow isLast inner)
    GuardExpr expr -> GuardExpr (addGuardExprParens arrow expr)
    GuardPat pat expr -> GuardPat (addPatternParens pat) (addPatternGuardExprParens arrow isLast expr)
    GuardLet decls -> GuardLet (map addDeclParens decls)

addGuardExprParens :: GuardArrow -> Expr -> Expr
addGuardExprParens arrow expr =
  wrapExpr (guardExprNeedsParensWith (const True) arrow expr) (addExprParens expr)

addPatternGuardExprParens :: GuardArrow -> Bool -> Expr -> Expr
addPatternGuardExprParens arrow isLast expr =
  let typeSigNeedsParens
        | isLast = const True
        | otherwise = typeHasFunctionArrow
   in wrapExpr (guardExprNeedsParensWith typeSigNeedsParens arrow expr) (addExprParens expr)

addPatSynDeclParens :: PatSynDecl -> PatSynDecl
addPatSynDeclParens ps =
  ps
    { patSynDeclPat = addPatternParens (patSynDeclPat ps),
      patSynDeclDir = addPatSynDirParens (patSynDeclName ps) (patSynDeclDir ps)
    }

addPatSynDirParens :: UnqualifiedName -> PatSynDir -> PatSynDir
addPatSynDirParens _ PatSynBidirectional = PatSynBidirectional
addPatSynDirParens _ PatSynUnidirectional = PatSynUnidirectional
addPatSynDirParens name (PatSynExplicitBidirectional matches) =
  PatSynExplicitBidirectional (map (addMatchParens name) matches)

addDataDeclParens :: DataDecl -> DataDecl
addDataDeclParens decl =
  decl
    { dataDeclCTypePragma = fmap stripPragmaRawText (dataDeclCTypePragma decl),
      dataDeclContext = addContextConstraints (dataDeclContext decl),
      dataDeclHead = addBinderHeadParens (dataDeclHead decl),
      dataDeclKind = fmap addSignatureTypeParens (dataDeclKind decl),
      dataDeclConstructors = map addDataConDeclParens (dataDeclConstructors decl),
      dataDeclDeriving = map addDerivingClauseParens (dataDeclDeriving decl)
    }

addNewtypeDeclParens :: NewtypeDecl -> NewtypeDecl
addNewtypeDeclParens decl =
  decl
    { newtypeDeclCTypePragma = fmap stripPragmaRawText (newtypeDeclCTypePragma decl),
      newtypeDeclContext = addContextConstraints (newtypeDeclContext decl),
      newtypeDeclHead = addBinderHeadParens (newtypeDeclHead decl),
      newtypeDeclKind = fmap addSignatureTypeParens (newtypeDeclKind decl),
      newtypeDeclConstructor = fmap addDataConDeclParens (newtypeDeclConstructor decl),
      newtypeDeclDeriving = map addDerivingClauseParens (newtypeDeclDeriving decl)
    }

stripPragmaRawText :: Pragma -> Pragma
stripPragmaRawText pragma = pragma {pragmaRawText = ""}

addDerivingClauseParens :: DerivingClause -> DerivingClause
addDerivingClauseParens dc =
  dc
    { derivingClasses =
        case derivingClasses dc of
          Left name -> Left name
          Right classes -> Right (map addSignatureTypeParens classes),
      derivingStrategy = fmap addDerivingStrategyParens (derivingStrategy dc)
    }

addDerivingStrategyParens :: DerivingStrategy -> DerivingStrategy
addDerivingStrategyParens strategy =
  case strategy of
    DerivingVia ty -> DerivingVia (addSignatureTypeParens ty)
    _ -> strategy

addDataConDeclParens :: DataConDecl -> DataConDecl
addDataConDeclParens con =
  case con of
    DataConSourceSpan ann inner -> DataConSourceSpan ann (addDataConDeclParens inner)
    PrefixCon forallVars constraints name fields ->
      PrefixCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints) name (map addPrefixConBangTypeParens fields)
    InfixCon forallVars constraints lhs op rhs ->
      InfixCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints) (addInfixConBangTypeParens lhs) op (addInfixConBangTypeParens rhs)
    RecordCon forallVars constraints name fields ->
      RecordCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints) name (map addRecordFieldDeclParens fields)
    GadtCon forallBinders constraints names body ->
      GadtCon forallBinders (addContextConstraints constraints) names (addGadtBodyParens body)
    TupleCon forallVars constraints flavor fields ->
      TupleCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints) flavor (map addPrefixConBangTypeParens fields)
    UnboxedSumCon forallVars constraints pos arity field ->
      UnboxedSumCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints) pos arity (addPrefixConBangTypeParens field)
    ListCon forallVars constraints ->
      ListCon (map addTyVarBinderParens forallVars) (addContextConstraints constraints)

addBangTypeParens :: BangType -> BangType
addBangTypeParens bt =
  bt
    { bangType =
        wrapTy
          ( (bangStrict bt || bangLazy bt)
              && bangTypeNeedsPrefixParens (bangType bt)
          )
          (addTypeIn CtxTypeAtom (bangType bt))
    }

-- | Determine whether a type, when directly following a bang (!) or lazy (~)
-- prefix, needs to be parenthesized to avoid lexer ambiguity. This happens
-- when the type's rendering starts with a symbol character that would fuse
-- with the ! or ~ to form a single operator token.
bangTypeNeedsPrefixParens :: Type -> Bool
bangTypeNeedsPrefixParens (TSourceSpan _ sub) = bangTypeNeedsPrefixParens sub
bangTypeNeedsPrefixParens (TParen _) = False
bangTypeNeedsPrefixParens TStar {} = True
bangTypeNeedsPrefixParens (TCon _ Promoted) = True
bangTypeNeedsPrefixParens (TBuiltinCon BuiltinCons Unpromoted) = True
bangTypeNeedsPrefixParens (TBuiltinCon _ Promoted) = True
bangTypeNeedsPrefixParens (TBuiltinCon _ _) = False
bangTypeNeedsPrefixParens TImplicitParam {} = True
bangTypeNeedsPrefixParens TSplice {} = True
-- Compound types: the first rendered character comes from the head/lhs.
bangTypeNeedsPrefixParens (TApp f _) = bangTypeNeedsPrefixParens f
bangTypeNeedsPrefixParens (TTypeApp f _) = bangTypeNeedsPrefixParens f
bangTypeNeedsPrefixParens (TFun _ a _) = bangTypeNeedsPrefixParens a
bangTypeNeedsPrefixParens (TKindSig ty _) = bangTypeNeedsPrefixParens ty
bangTypeNeedsPrefixParens (TContext cs _) = case cs of
  [] -> False
  (c : _) -> bangTypeNeedsPrefixParens c
bangTypeNeedsPrefixParens (TForall {}) = True
bangTypeNeedsPrefixParens (TExists {}) = True
-- Promoted tuples/lists start with a tick mark.
bangTypeNeedsPrefixParens (TTuple _ promoted _) = promoted == Promoted
bangTypeNeedsPrefixParens (TList promoted _) = promoted == Promoted
-- Infix types render lhs first.
bangTypeNeedsPrefixParens (TInfix lhs _ _ _) = bangTypeNeedsPrefixParens lhs
bangTypeNeedsPrefixParens _ = False

addPrefixConBangTypeParens :: BangType -> BangType
addPrefixConBangTypeParens bt =
  let inner = addBangTypeParens bt
   in inner
        { bangType =
            wrapTy (prefixConBangTypeNeedsParens (bangType bt)) (bangType inner)
        }

addInfixConBangTypeParens :: BangType -> BangType
addInfixConBangTypeParens bt =
  bt
    { bangType =
        wrapTy
          ( ( (bangStrict bt || bangLazy bt)
                && bangTypeNeedsPrefixParens (bangType bt)
            )
              || needsTypeParens CtxTypeFunArg (bangType bt)
              || infixConOperandNeedsParens (bangType bt)
          )
          (addTypeIn CtxTypeFunArg (bangType bt))
    }

-- | Types that would be misinterpreted as data constructor declarations
-- (unboxed sum-con or list-con) when used as an infix constructor operand.
-- Tuple operands are left bare so the raw surface syntax is preserved. The
-- data-con parsers are tried before the infix parser, so the remaining types
-- must be parenthesized to prevent ambiguity.
infixConOperandNeedsParens :: Type -> Bool
infixConOperandNeedsParens (TSourceSpan _ sub) = infixConOperandNeedsParens sub
infixConOperandNeedsParens (TParen _) = False
infixConOperandNeedsParens (TTuple Boxed _ _) = False
infixConOperandNeedsParens (TTuple Unboxed _ _) = False
infixConOperandNeedsParens (TUnboxedSum {}) = True
infixConOperandNeedsParens (TList _ []) = True
infixConOperandNeedsParens (TBuiltinCon BuiltinList _) = True
infixConOperandNeedsParens (TInfix {}) = True
-- Application head determines what the parser sees first.
infixConOperandNeedsParens (TApp f _) = infixConOperandNeedsParens f
infixConOperandNeedsParens (TTypeApp _ TSplice {}) = True
infixConOperandNeedsParens (TTypeApp f _) = infixConOperandNeedsParens f
infixConOperandNeedsParens _ = False

prefixConBangTypeNeedsParens :: Type -> Bool
prefixConBangTypeNeedsParens (TSourceSpan _ sub) = prefixConBangTypeNeedsParens sub
prefixConBangTypeNeedsParens TImplicitParam {} = True
prefixConBangTypeNeedsParens _ = False

addRecordFieldDeclParens :: FieldDecl -> FieldDecl
addRecordFieldDeclParens fd =
  fd
    { fieldMultiplicity = fmap addSignatureTypeParens (fieldMultiplicity fd),
      fieldType = addRecordFieldBangTypeParens (fieldType fd)
    }

addRecordFieldBangTypeParens :: BangType -> BangType
addRecordFieldBangTypeParens bt =
  bt
    { bangType =
        wrapTy
          ( (bangStrict bt || bangLazy bt)
              && bangTypeNeedsPrefixParens (bangType bt)
          )
          (addSignatureTypeParens (bangType bt))
    }

addGadtBodyParens :: GadtBody -> GadtBody
addGadtBodyParens body =
  case body of
    GadtPrefixBody args resultTy ->
      -- The GADT prefix body parser splits on -> arrows (using typeInfixParser
      -- per component). A result type that is itself a TFun, TForall, TContext,
      -- TImplicitParam, or TKindSig would be misinterpreted as additional
      -- constructor arguments, so we use addTypeIn CtxTypeFunArg to wrap it.
      GadtPrefixBody (map (Data.Bifunctor.bimap addGadtBangTypeParens addArrowKindParens) args) (addTypeIn CtxTypeFunArg resultTy)
    GadtRecordBody fields resultTy ->
      -- Record GADT result type uses typeParser so any type is fine here.
      GadtRecordBody (map addRecordFieldDeclParens fields) (addSignatureTypeParens resultTy)

addGadtBangTypeParens :: BangType -> BangType
addGadtBangTypeParens bt =
  bt
    { bangType =
        wrapTy
          ( (bangStrict bt || bangLazy bt)
              && bangTypeNeedsPrefixParens (bangType bt)
          )
          (addTypeIn CtxTypeFunArg (bangType bt))
    }

addClassDeclParens :: ClassDecl -> ClassDecl
addClassDeclParens decl =
  decl
    { classDeclContext = fmap addContextConstraints (classDeclContext decl),
      classDeclHead = addBinderHeadParens (classDeclHead decl),
      classDeclItems = map addClassItemParens (classDeclItems decl)
    }

addClassItemParens :: ClassDeclItem -> ClassDeclItem
addClassItemParens item =
  case item of
    ClassItemSourceSpan ann sub -> ClassItemSourceSpan ann (addClassItemParens sub)
    ClassItemTypeSig names ty -> ClassItemTypeSig names (addSignatureTypeParens ty)
    ClassItemDefaultSig name ty -> ClassItemDefaultSig name (addSignatureTypeParens ty)
    ClassItemFixity {} -> item
    ClassItemDefault vdecl -> ClassItemDefault (addValueDeclParens vdecl)
    ClassItemTypeFamilyDecl tf -> ClassItemTypeFamilyDecl (addTypeFamilyDeclParens tf)
    ClassItemDataFamilyDecl df -> ClassItemDataFamilyDecl (addDataFamilyDeclParens df)
    ClassItemDefaultTypeInst tfi -> ClassItemDefaultTypeInst (addTypeFamilyInstParens tfi)
    ClassItemPragma {} -> item

addInstanceDeclParens :: InstanceDecl -> InstanceDecl
addInstanceDeclParens decl =
  decl
    { instanceDeclForall = map addTyVarBinderParens (instanceDeclForall decl),
      instanceDeclContext = addContextConstraints (instanceDeclContext decl),
      instanceDeclHead = addSignatureTypeParens (instanceDeclHead decl),
      instanceDeclItems = map addInstanceItemParens (instanceDeclItems decl)
    }

addInstanceItemParens :: InstanceDeclItem -> InstanceDeclItem
addInstanceItemParens item =
  case item of
    InstanceItemSourceSpan ann inner -> InstanceItemSourceSpan ann (addInstanceItemParens inner)
    InstanceItemBind vdecl -> InstanceItemBind (addValueDeclParens vdecl)
    InstanceItemTypeSig names ty -> InstanceItemTypeSig names (addSignatureTypeParens ty)
    InstanceItemFixity {} -> item
    InstanceItemTypeFamilyInst tfi -> InstanceItemTypeFamilyInst (addTypeFamilyInstParens tfi)
    InstanceItemDataFamilyInst dfi -> InstanceItemDataFamilyInst (addDataFamilyInstParens dfi)
    InstanceItemPragma {} -> item

addStandaloneDerivingParens :: StandaloneDerivingDecl -> StandaloneDerivingDecl
addStandaloneDerivingParens decl =
  decl
    { standaloneDerivingStrategy = fmap addDerivingStrategyParens (standaloneDerivingStrategy decl),
      standaloneDerivingForall = map addTyVarBinderParens (standaloneDerivingForall decl),
      standaloneDerivingContext = addContextConstraints (standaloneDerivingContext decl),
      standaloneDerivingHead = addSignatureTypeParens (standaloneDerivingHead decl)
    }

addForeignDeclParens :: ForeignDecl -> ForeignDecl
addForeignDeclParens decl =
  decl
    { foreignType = addSignatureTypeParens (foreignType decl)
    }

addTypeFamilyDeclParens :: TypeFamilyDecl -> TypeFamilyDecl
addTypeFamilyDeclParens tf =
  tf
    { typeFamilyDeclExplicitFamilyKeyword = typeFamilyDeclExplicitFamilyKeyword tf,
      typeFamilyDeclHead = addSignatureTypeParens (typeFamilyDeclHead tf),
      typeFamilyDeclParams = map addTyVarBinderParens (typeFamilyDeclParams tf),
      typeFamilyDeclResultSig = fmap addTypeFamilyResultSigParens (typeFamilyDeclResultSig tf),
      typeFamilyDeclEquations = fmap (map addTypeFamilyEqParens) (typeFamilyDeclEquations tf)
    }

addTypeFamilyResultSigParens :: TypeFamilyResultSig -> TypeFamilyResultSig
addTypeFamilyResultSigParens sig =
  case sig of
    TypeFamilyKindSig kind -> TypeFamilyKindSig (addSignatureTypeParens kind)
    TypeFamilyTyVarSig result -> TypeFamilyTyVarSig (addTyVarBinderParens result)
    TypeFamilyInjectiveSig result injectivity -> TypeFamilyInjectiveSig (addTyVarBinderParens result) injectivity

addTypeFamilyEqParens :: TypeFamilyEq -> TypeFamilyEq
addTypeFamilyEqParens eq =
  eq
    { typeFamilyEqForall = map addTyVarBinderParens (typeFamilyEqForall eq),
      typeFamilyEqLhs = addTypeFamilyLhsParens (typeFamilyEqHeadForm eq) (typeFamilyEqLhs eq),
      typeFamilyEqRhs = addTypeFamilyRhsParens (typeFamilyEqRhs eq)
    }

addDataFamilyDeclParens :: DataFamilyDecl -> DataFamilyDecl
addDataFamilyDeclParens df =
  df
    { dataFamilyDeclHead = addBinderHeadParens (dataFamilyDeclHead df),
      dataFamilyDeclKind = fmap addSignatureTypeParens (dataFamilyDeclKind df)
    }

addTypeFamilyInstParens :: TypeFamilyInst -> TypeFamilyInst
addTypeFamilyInstParens tfi =
  tfi
    { typeFamilyInstForall = map addTyVarBinderParens (typeFamilyInstForall tfi),
      typeFamilyInstLhs = addTypeFamilyLhsParens (typeFamilyInstHeadForm tfi) (typeFamilyInstLhs tfi),
      typeFamilyInstRhs = addTypeFamilyRhsParens (typeFamilyInstRhs tfi)
    }

addTypeFamilyLhsParens :: TypeHeadForm -> Type -> Type
addTypeFamilyLhsParens headForm ty =
  case headForm of
    TypeHeadPrefix -> addSignatureTypeParens ty
    TypeHeadInfix ->
      case peelTypeSourceSpan ty of
        TApp l r ->
          case peelTypeSourceSpan l of
            TApp op lhs ->
              TApp
                (TApp (addSignatureTypeParens op) (addTypeIn CtxTypeFamilyOperand lhs))
                (addTypeIn CtxTypeFamilyOperand r)
            _ -> addSignatureTypeParens ty
        _ -> addSignatureTypeParens ty

addTypeFamilyRhsParens :: Type -> Type
addTypeFamilyRhsParens = addTypeParens

addDataFamilyInstParens :: DataFamilyInst -> DataFamilyInst
addDataFamilyInstParens dfi =
  dfi
    { dataFamilyInstForall = map addTyVarBinderParens (dataFamilyInstForall dfi),
      dataFamilyInstHead = addDataFamilyInstHeadParens (isJust (dataFamilyInstKind dfi)) (dataFamilyInstHead dfi),
      dataFamilyInstKind = fmap addSignatureTypeParens (dataFamilyInstKind dfi),
      dataFamilyInstConstructors = map addDataConDeclParens (dataFamilyInstConstructors dfi),
      dataFamilyInstDeriving = map addDerivingClauseParens (dataFamilyInstDeriving dfi)
    }

addDataFamilyInstHeadParens :: Bool -> Type -> Type
addDataFamilyInstHeadParens followedByKindSig ty =
  case (followedByKindSig, peelTypeSourceSpan ty) of
    (True, TImplicitParam {}) -> wrapTy True (addSignatureTypeParens ty)
    _ -> addSignatureTypeParens ty

-- ---------------------------------------------------------------------------
-- Expressions
-- ---------------------------------------------------------------------------

-- | Add parentheses to an expression at all required positions.
--
-- >>> shorthand $ addExprParens (EApp (EVar "f") (EInfix (EVar "x") "+" (EVar "y")))
-- EApp (EVar "f") (EParen (EInfix (EVar "x") "+" (EVar "y")))
--
-- >>> shorthand $ addExprParens (EApp (EVar "f") (EVar "x"))
-- EApp (EVar "f") (EVar "x")
addExprParens :: Expr -> Expr
addExprParens = addExprParensPrec 0

addExprParensIn :: ExprCtx -> Expr -> Expr
addExprParensIn ctx@(CtxInfixRhs protectOpenEnded) expr@EInfix {} =
  wrapExpr (needsExprParens ctx expr) (addInfixRhsParens protectOpenEnded expr)
addExprParensIn ctx expr =
  wrapExpr (needsExprParens ctx expr) (addExprParensPrec (exprCtxPrec ctx expr) expr)

-- | Flatten a left-nested application chain.
flattenApps :: Expr -> (Expr, [Expr])
flattenApps = go []
  where
    go args (ESourceSpan _ x) = go args x
    go args (EApp fn arg) = go (arg : args) fn
    go args root = (root, args)

addExprParensPrec :: Int -> Expr -> Expr
addExprParensPrec prec expr =
  case expr of
    EApp {} -> addAppsChainPrec prec expr
    ETypeApp fn ty ->
      let fn' = wrapExpr (isGreedyExpr fn && not (blockFunCanStayBare fn)) (addAppFunParens fn)
       in wrapExpr (prec > 2) (ETypeApp fn' (addTypeIn CtxTypeAppVisibleArg ty))
    ETypeSyntax form ty -> wrapExpr (prec > 2) (ETypeSyntax form (addSignatureTypeParens ty))
    EVar {} -> expr
    EImplicitParam {} -> expr
    EInt {} -> expr
    EFloat {} -> expr
    EChar {} -> expr
    ECharHash {} -> expr
    EString {} -> expr
    EStringHash {} -> expr
    EOverloadedLabel {} -> expr
    EQuasiQuote {} -> expr
    ETHExpQuote body -> ETHExpQuote (addExprParens body)
    ETHTypedQuote body -> ETHTypedQuote (addExprParens body)
    ETHDeclQuote decls -> ETHDeclQuote (map addDeclParens decls)
    ETHTypeQuote ty -> ETHTypeQuote (addTypeParens ty)
    ETHPatQuote pat -> ETHPatQuote (addTHPatQuoteParens pat)
    ETHNameQuote body -> ETHNameQuote (addExprParens body)
    ETHTypeNameQuote ty -> ETHTypeNameQuote (addSignatureTypeParens ty)
    ETHSplice body -> ETHSplice (addSpliceBodyParens body)
    ETHTypedSplice body -> ETHTypedSplice (addSpliceBodyParens body)
    EIf cond yes no ->
      wrapExpr
        (prec > 0)
        (EIf (addExprParens cond) (addExprParens yes) (addExprParens no))
    EMultiWayIf rhss ->
      wrapExpr (prec > 0) (EMultiWayIf (map (addGuardedRhsParens GuardArrow) rhss))
    ELambdaPats pats body ->
      wrapExpr (prec > 0) (ELambdaPats (map addArrowBndrPatternParens pats) (addExprParens body))
    ELambdaCase alts ->
      wrapExpr (prec > 0) (ELambdaCase (map addCaseAltParens alts))
    ELambdaCases alts ->
      wrapExpr (prec > 0) (ELambdaCases (map addLambdaCaseAltParens alts))
    EInfix lhs op rhs ->
      wrapExpr
        (prec > 1)
        ( EInfix
            (addTopLevelInfixLhsParens prec lhs)
            op
            (addExprParensIn (CtxInfixRhs (prec == 1)) rhs)
        )
    EViewPat viewExpr rhs ->
      -- The view-pattern arrow only parses directly inside parentheses.
      wrapExpr (prec > 0) (EViewPat (addExprParens viewExpr) (addExprParens rhs))
    ENegate inner ->
      wrapExpr (prec > 2) (ENegate (addNegateParens inner))
    ESectionL lhs op ->
      -- Sections always require surrounding parens in source syntax.
      -- Wrap in EParen so the AST matches what the parser produces.
      let lhs' =
            if isGreedyExpr lhs || isTypeSig lhs
              then wrapExpr True (addExprParens lhs)
              else addSectionLhsParens lhs
       in EParen (ESectionL lhs' op)
    ESectionR op rhs ->
      -- Right sections accept ordinary expressions as operands. Only explicit
      -- type signatures need extra grouping to avoid @(`op` x :: T)@.
      EParen (ESectionR op (addExprParensIn CtxSectionRhs rhs))
    ELetDecls decls body ->
      wrapExpr (prec > 0) (ELetDecls (map addDeclParens decls) (addExprParens body))
    ECase scrutinee alts ->
      wrapExpr (prec > 0) (ECase (addExprParens scrutinee) (map addCaseAltParens alts))
    EDo stmts flavor ->
      wrapExpr (prec > 0) (EDo (map addDoStmtParens stmts) flavor)
    EListComp body quals ->
      EListComp (addExprParens body) (map addCompStmtParens quals)
    EListCompParallel body qualifierGroups ->
      EListCompParallel (addExprParens body) (map (map addCompStmtParens) qualifierGroups)
    EArithSeq seqInfo -> EArithSeq (addArithSeqParens seqInfo)
    ERecordCon name fields hasWildcard ->
      ERecordCon name [field {recordFieldValue = addExprParens (recordFieldValue field)} | field <- fields] hasWildcard
    ERecordUpd base fields ->
      ERecordUpd (addExprParensPrec 3 base) [field {recordFieldValue = addExprParens (recordFieldValue field)} | field <- fields]
    EGetField base field ->
      -- Qualified constructors (A.B) must be parenthesized because A.B.field
      -- is the qualified name A.B.field rather than field access on A.B.
      let base' = addExprParensPrec 3 base
       in EGetField (wrapExpr (needsParensBeforeDotField base' field) base') field
    EGetFieldProjection {} -> EParen expr
    ETypeSig inner ty ->
      wrapExpr (prec > 1) (ETypeSig (addTypeSigBodyParens inner) (addSignatureTypeParens ty))
    EParen inner ->
      -- If inner is a section or projection, addExprParens(inner) already produces EParen(section/projection).
      -- Delegating avoids double-wrapping and maintains idempotency.
      case peelExprSourceSpan inner of
        ESectionL {} -> addExprParens inner
        ESectionR {} -> addExprParens inner
        EGetFieldProjection {} -> addExprParens inner
        _ -> EParen (addExprParens inner)
    EList values -> EList (map addDelimitedExprParens values)
    ETuple tupleFlavor values -> ETuple tupleFlavor (map (fmap addDelimitedExprParens) values)
    EUnboxedSum altIdx arity inner -> EUnboxedSum altIdx arity (addDelimitedExprParens inner)
    EProc pat body ->
      wrapExpr (prec > 0) (EProc (addArrowBndrPatternParens pat) (addCmdParensIn CtxCmdTop body))
    -- GHC parses @static@ at the application level (@fexp -> 'static' aexp@).
    -- Thus @static f x@ is @(static f) x@, and the operand obeys the rules of
    -- the first argument of an application.
    EStatic {} -> addAppsChainPrec prec expr
    EPragma pragma inner ->
      -- After an operator (precedence 1), a pragma applies to one operand.
      -- At the start of an expression, it applies to the full expression.
      case prec of
        0 -> EPragma pragma (addExprParens inner)
        1 -> EPragma pragma (addExprParensIn (CtxInfixRhs False) inner)
        _ -> wrapExpr True (EPragma pragma (addExprParens inner))
    ESourceSpan ann sub -> ESourceSpan ann (addExprParensPrec prec sub)
  where
    isTypeSig :: Expr -> Bool
    isTypeSig (ESourceSpan _ sub) = isTypeSig sub
    isTypeSig (ETypeSig {}) = True
    isTypeSig _ = False

-- | Handle application chains, preserving original EApp spans.
addAppsChainPrec :: Int -> Expr -> Expr
addAppsChainPrec prec expr =
  let (root, args) = flattenApps expr
      rebuilt = withStaticRoot root args addAppFunParens addArgs
   in wrapExpr (prec > 2) rebuilt
  where
    addArgs args =
      let nArgs = length args
       in [ let isLast = i == nArgs - 1
                canStayBare = isBlockExpr a && not (endsWithTypeSig a) && (isLast || not (isOpenEnded a))
                ctx
                  | canStayBare = CtxAppArgNoParens
                  | isLast = CtxAppArg
                  | isGreedyExpr a = CtxAppArgGreedy
                  | otherwise = CtxAppArg
             in addExprParensIn ctx a
          | (i, a) <- Prelude.zip [0 :: Int ..] args
          ]

-- | Add parentheses to the function of an application.
addAppFunParens :: Expr -> Expr
addAppFunParens fn
  | blockFunCanStayBare fn = addExprParensIn CtxAppArgNoParens fn
  | otherwise = addExprParensIn CtxAppFun fn

-- | 'True' for a block form that ends before the next argument. With
-- BlockArguments, such a form can be a function without parentheses.
blockFunCanStayBare :: Expr -> Bool
blockFunCanStayBare fn =
  case peelExprSourceSpan fn of
    ECase {} -> True
    EDo {} -> True
    ELambdaCase {} -> True
    ELambdaCases {} -> True
    EMultiWayIf {} -> not (endsWithTypeSig fn)
    _ -> False

-- | Rebuild an application chain from its root and its arguments.
--
-- A @static e@ root is like an application: its operand @e@ is the first
-- argument of the chain. Thus @static e@ and the arguments that follow it get
-- the same parentheses as the arguments of a function.
withStaticRoot :: Expr -> [Expr] -> (Expr -> Expr) -> ([Expr] -> [Expr]) -> Expr
withStaticRoot root args addRoot addArgs =
  case splitStaticRoot root of
    Just (rebuildRoot, body) ->
      case addArgs (body : args) of
        body' : args' -> foldl EApp (rebuildRoot body') args'
        [] -> foldl EApp (rebuildRoot body) args
    Nothing -> foldl EApp (addRoot root) (addArgs args)
  where
    splitStaticRoot = \case
      ESourceSpan ann sub -> first (ESourceSpan ann .) <$> splitStaticRoot sub
      EStatic body -> Just (EStatic, body)
      _ -> Nothing

addSpliceBodyParens :: Expr -> Expr
addSpliceBodyParens body =
  case body of
    ESourceSpan ann sub -> ESourceSpan ann (addSpliceBodyParens sub)
    -- Bare variable names, including qualified names like $A.a, use the
    -- compact splice syntax. Symbolic names still render with their own
    -- operator parentheses, e.g. $(A.+).
    EVar {} -> body
    -- Tuple and unboxed-sum syntax is already delimited, so the splice marker
    -- can attach directly: $(), $$(1, 2), $(# | x #).
    ETuple tupleFlavor values -> ETuple tupleFlavor (map (fmap addExprParens) values)
    EUnboxedSum altIdx arity inner -> EUnboxedSum altIdx arity (addExprParens inner)
    -- For everything else (including sections, which addExprParens now wraps
    -- in EParen): wrap in one outer EParen so the body prints as $(expr).
    -- A body that was already parenthesized keeps exactly one wrapper for
    -- sections/projections, whose addExprParens result is itself an EParen.
    EParen inner ->
      case peelExprSourceSpan inner of
        ESectionL {} -> addExprParens inner
        ESectionR {} -> addExprParens inner
        EGetFieldProjection {} -> addExprParens inner
        _ -> EParen (addExprParens inner)
    _ -> EParen (addExprParens body)

needsParensBeforeDotField :: Expr -> Name -> Bool
needsParensBeforeDotField base field =
  needsParensBeforeDot base || hexIntegerLiteralDotNeedsParens base field

-- @0x5e.a@ is tokenized by GHC as a hexadecimal fractional literal, not as
-- record-dot access. Other integer bases, and non-hex field initials, are safe.
hexIntegerLiteralDotNeedsParens :: Expr -> Name -> Bool
hexIntegerLiteralDotNeedsParens expr field =
  case expr of
    ESourceSpan _ sub -> hexIntegerLiteralDotNeedsParens sub field
    EInt _ TInteger repr -> isHexIntegerLiteral repr && fieldStartsWithHexDigit field
    _ -> False
  where
    isHexIntegerLiteral repr =
      "0x" `T.isPrefixOf` repr || "0X" `T.isPrefixOf` repr
    fieldStartsWithHexDigit name =
      case T.uncons (nameText name) of
        Just (c, _) -> isHexDigit c
        Nothing -> False

addNegateParens :: Expr -> Expr
addNegateParens inner =
  case peelExprSourceSpan inner of
    -- `-(518# {}).a` and similar forms must keep the field access grouped;
    -- otherwise `-518# {}.a` is lexed as a negative primitive literal record update.
    EGetField base _ | startsWithPrimitiveLiteral base -> wrapExpr True (addExprParens inner)
    -- "- - x" is invalid. Tested by `test_parenthesesInsertion`
    ENegate {} -> wrapExpr True (addExprParens inner)
    -- Prefix negation accepts block-shaped operands directly, including
    -- `proc`, so `- \x -> x`, `- do ...`, and `- proc ...` do not need an
    -- extra HsPar around the operand.
    _ | isBareNegateOperand inner -> addExprParens inner
    -- Application and type-application bind tighter than negation, so `-f x`
    -- does not need parens around `f x`.
    _ -> addExprParensPrec 2 inner

isBareNegateOperand :: Expr -> Bool
isBareNegateOperand = \case
  ESourceSpan _ sub -> isBareNegateOperand sub
  EProc {} -> True
  expr -> isBlockExpr expr

addTypeSigBodyParens :: Expr -> Expr
addTypeSigBodyParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addTypeSigBodyParens sub)
    ELambdaCase alts -> ELambdaCase (map addCaseAltParens alts)
    ELambdaCases alts -> ELambdaCases (map addLambdaCaseAltParens alts)
    _ -> addExprParensIn CtxTypeSigBody expr

addDelimitedExprParens :: Expr -> Expr
addDelimitedExprParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addDelimitedExprParens sub)
    ETypeSig inner ty -> ETypeSig (addDelimitedTypeSigBodyParens inner) (addSignatureTypeParens ty)
    _ -> addExprParens expr

addDelimitedTypeSigBodyParens :: Expr -> Expr
addDelimitedTypeSigBodyParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addDelimitedTypeSigBodyParens sub)
    _ -> addTypeSigBodyParens expr

addDoTypeSigBodyParens :: Expr -> Expr
addDoTypeSigBodyParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addDoTypeSigBodyParens sub)
    EMultiWayIf {} -> wrapExpr True (addExprParens expr)
    _ -> addTypeSigBodyParens expr

addCaseAltParens :: CaseAlt Expr -> CaseAlt Expr
addCaseAltParens (CaseAlt sp pat rhs) =
  CaseAlt sp (addCaseAltPatternParens rhs pat) (addCaseAltRhsParens rhs)

-- | Add parentheses to the pattern of a case alternative.
--
-- A type signature before an arrow needs parentheses, because the type takes
-- the arrow. A type signature before a guard needs none, as in @case x of { y
-- :: Int | y > 0 -> y }@.
addCaseAltPatternParens :: Rhs body -> Pattern -> Pattern
addCaseAltPatternParens rhs = go beforeArrow
  where
    beforeArrow =
      case rhs of
        UnguardedRhs {} -> True
        GuardedRhss {} -> False
    go isBeforeArrow pat =
      case pat of
        PTypeSig {} -> wrapPat isBeforeArrow (addPatternParens pat)
        -- The alternatives of an or-pattern need no parentheses around them,
        -- but an or-pattern in an or-pattern needs them. A semicolon comes
        -- after each alternative but the last.
        POr (alt : alts) -> POr (addAlternatives isBeforeArrow alt alts)
        PSourceSpan ann sub -> PSourceSpan ann (go isBeforeArrow sub)
        _ -> addPatternParens pat
    addAlternatives isBeforeArrow alt alts =
      case alts of
        [] -> [addAlternativeParens isBeforeArrow alt]
        next : rest -> addAlternativeParens False alt : addAlternatives isBeforeArrow next rest
    addAlternativeParens isBeforeArrow alt =
      case peelPatternSourceSpan alt of
        POr {} -> addPatternParens alt
        _ -> go isBeforeArrow alt

addLambdaCaseAltParens :: LambdaCaseAlt -> LambdaCaseAlt
addLambdaCaseAltParens (LambdaCaseAlt sp pats rhs) =
  let pats' = case pats of
        [] -> []
        [_] -> map addFunctionHeadPatternAtomParens pats
        _ -> map addPatternAtomParens pats
   in LambdaCaseAlt sp pats' (addCaseAltRhsParens rhs)

addCaseAltRhsParens :: Rhs Expr -> Rhs Expr
addCaseAltRhsParens rhs =
  case rhs of
    UnguardedRhs sp body whereDecls ->
      UnguardedRhs sp (addExprParens body) (fmap (map addDeclParens) whereDecls)
    GuardedRhss sp guards whereDecls ->
      GuardedRhss sp (map (addGuardedRhsParens GuardArrow) guards) (fmap (map addDeclParens) whereDecls)

addDoStmtParens :: DoStmt Expr -> DoStmt Expr
addDoStmtParens stmt =
  case stmt of
    DoSourceSpan ann inner -> DoSourceSpan ann (addDoStmtParens inner)
    DoBind pat e -> DoBind (addPatternParens pat) (addDoExprParens e)
    DoLetDecls decls -> DoLetDecls (map addDeclParens decls)
    DoExpr e -> DoExpr (addDoExprParens e)
    DoRecStmt stmts -> DoRecStmt (map addDoStmtParens stmts)

addDoExprParens :: Expr -> Expr
addDoExprParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addDoExprParens sub)
    ETypeSig inner ty -> ETypeSig (addDoTypeSigBodyParens inner) (addSignatureTypeParens ty)
    _ -> addExprParens expr

addCompStmtParens :: CompStmt -> CompStmt
addCompStmtParens stmt =
  case stmt of
    CompSourceSpan ann inner -> CompSourceSpan ann (addCompStmtParens inner)
    CompGen pat e -> CompGen (addPatternParens pat) (addExprParens e)
    CompGuard e -> CompGuard (addExprParens e)
    CompLetDecls decls -> CompLetDecls (map addDeclParens decls)
    CompThen f -> CompThen (addExprParens f)
    -- In 'then f by e', the expression 'f' must not be greedy (let/if/lambda/etc.)
    -- because the parser's compTransformExprParser dispatches let/if/lambda to their
    -- standard parsers which consume 'by' as part of the body. Parenthesize greedy
    -- expressions to prevent 'by' from being swallowed.
    CompThenBy f e -> CompThenBy (addCompTransformExprParens f) (addExprParens e)
    CompGroupUsing f -> CompGroupUsing (addExprParens f)
    -- Same issue: 'then group by e using f' — 'e' must not swallow 'using'.
    CompGroupByUsing e f -> CompGroupByUsing (addCompTransformExprParens e) (addExprParens f)

-- | Parenthesize an expression for use in TransformListComp positions where
-- a trailing keyword ('by'/'using') must not be consumed by the expression.
-- The parser's compTransformExprParser has its own infix parser, so ordinary
-- infix expressions can stay bare.  We only need to protect transform
-- expressions whose right edge can consume the following keyword.
addCompTransformExprParens :: Expr -> Expr
addCompTransformExprParens expr =
  let parenthesized = addExprParens expr
   in if needsCompTransformParens parenthesized
        then wrapExpr True parenthesized
        else parenthesized

-- | Check if an expression needs parenthesization in a TransformListComp
-- position before 'by' or 'using'. The boundary is safe when the expression
-- has a closed right edge. Parentheses are only required when that right edge
-- can consume the trailing keyword as part of a body, application, or type.
needsCompTransformParens :: Expr -> Bool
needsCompTransformParens = \case
  ESourceSpan _ sub -> needsCompTransformParens sub
  -- Transform-list contextual parsers terminate an if-expression before the
  -- following @by@ or @using@ keyword. Parenthesizing it is not only
  -- unnecessary: GHC preserves the grouping in its parsed fingerprint.
  EIf {} -> False
  -- With TransformListComp, @by@ and @using@ are keywords.  The keyword
  -- closes the implicit layout block of the case alternatives, so a case
  -- expression needs no parentheses here.
  ECase {} -> False
  -- A multi-way if also opens an implicit layout block, and the keyword
  -- closes it.
  EMultiWayIf {} -> False
  ETypeSig {} -> True
  EParen {} -> False
  EInfix _ _ rhs -> needsCompTransformInfixRhsParens rhs
  EApp _ arg -> needsCompTransformParens arg
  EStatic arg -> needsCompTransformParens arg
  ETypeApp fn _ -> needsCompTransformParens fn
  ENegate inner -> needsCompTransformParens inner
  EPragma _ inner -> needsCompTransformParens inner
  expr -> isGreedyExpr expr

needsCompTransformInfixRhsParens :: Expr -> Bool
needsCompTransformInfixRhsParens = \case
  ESourceSpan _ sub -> needsCompTransformInfixRhsParens sub
  EPragma _ inner -> needsCompTransformInfixRhsParens inner
  -- TransformListComp has a contextual lambda-case parser whose alternatives
  -- stop before the following transform keyword.
  ELambdaCase {} -> False
  ELambdaCases {} -> False
  expr -> needsCompTransformParens expr

addArithSeqParens :: ArithSeq -> ArithSeq
addArithSeqParens seqInfo =
  case seqInfo of
    ArithSeqSourceSpan ann inner -> ArithSeqSourceSpan ann (addArithSeqParens inner)
    ArithSeqFrom fromE -> ArithSeqFrom (addExprParens fromE)
    ArithSeqFromThen fromE thenE -> ArithSeqFromThen (addExprParens fromE) (addExprParens thenE)
    ArithSeqFromTo fromE toE -> ArithSeqFromTo (addExprParens fromE) (addExprParens toE)
    ArithSeqFromThenTo fromE thenE toE -> ArithSeqFromThenTo (addExprParens fromE) (addExprParens thenE) (addExprParens toE)

-- | Parenthesize the left operand of a top-level infix expression.
addTopLevelInfixLhsParens :: Int -> Expr -> Expr
addTopLevelInfixLhsParens _prec = addInfixLhsParens

addInfixLhsParens :: Expr -> Expr
addInfixLhsParens expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addInfixLhsParens sub)
    EInfix lhs op rhs ->
      EInfix
        (addInfixLhsParens lhs)
        op
        (addExprParensIn (CtxInfixRhs True) rhs)
    _ -> addExprParensIn CtxInfixLhs expr

addInfixRhsParens :: Bool -> Expr -> Expr
addInfixRhsParens protectOpenEnded expr =
  case expr of
    ESourceSpan ann sub -> ESourceSpan ann (addInfixRhsParens protectOpenEnded sub)
    EInfix lhs op rhs ->
      EInfix
        (addInfixLhsParens lhs)
        op
        (addExprParensIn (CtxInfixRhs protectOpenEnded) rhs)
    _ -> addExprParensPrec (exprCtxPrec (CtxInfixRhs protectOpenEnded) expr) expr

absorbsFollowingInfix :: Expr -> Bool
absorbsFollowingInfix = \case
  ESourceSpan _ sub -> absorbsFollowingInfix sub
  EIf {} -> True
  ELambdaPats {} -> True
  ELetDecls {} -> True
  EProc {} -> True
  ENegate inner -> absorbsFollowingInfix inner
  EApp _ arg | isBlockExpr arg -> absorbsFollowingInfix arg
  EStatic arg | isBlockExpr arg -> absorbsFollowingInfix arg
  EInfix _ _ rhs -> absorbsFollowingInfix rhs
  EPragma _ inner -> absorbsFollowingInfix inner
  _ -> False

-- ---------------------------------------------------------------------------
-- Types
-- ---------------------------------------------------------------------------

-- | Add parentheses to a signature type at all required positions.
--
-- >>> shorthand $ addSignatureTypeParens (TKindSig TWildcard TWildcard)
-- TParen (TKindSig (TWildcard) (TWildcard))
--
-- >>> shorthand $ addSignatureTypeParens (TFun ArrowUnrestricted (TCon "A" Unpromoted) (TCon "B" Unpromoted))
-- TFun (TCon "A") (TCon "B")
addSignatureTypeParens :: Type -> Type
addSignatureTypeParens = addSignatureTypeParensShared CtxTypeAtom 0

-- | Add parentheses to a plain type at all required positions.
--
-- >>> shorthand $ addTypeParens (TApp (TCon "Proxy" Unpromoted) (TFun ArrowUnrestricted (TCon "A" Unpromoted) (TCon "B" Unpromoted)))
-- TApp (TCon "Proxy") (TParen (TFun (TCon "A") (TCon "B")))
--
-- >>> shorthand $ addTypeParens (TApp (TCon "Proxy" Unpromoted) (TCon "A" Unpromoted))
-- TApp (TCon "Proxy") (TCon "A")
addTypeParens :: Type -> Type
addTypeParens = addTypeTopLevelParens

addTypeTopLevelParens :: Type -> Type
addTypeTopLevelParens (TSourceSpan ann sub) = TSourceSpan ann (addTypeTopLevelParens sub)
addTypeTopLevelParens (TImplicitParam name inner) =
  TImplicitParam name (addImplicitParamBodyParens inner)
addTypeTopLevelParens (TKindSig ty kind) = TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty) (addTypeTopLevelParens kind)
addTypeTopLevelParens (TForall telescope inner) =
  TForall
    (telescope {forallTelescopeBinders = map addTyVarBinderParens (forallTelescopeBinders telescope)})
    (addForallBodyParens inner)
addTypeTopLevelParens (TExists binders inner) =
  TExists (map addTyVarBinderParens binders) (addForallBodyParens inner)
addTypeTopLevelParens (TContext constraints inner) =
  TContext (map addContextConstraintDelimitedParens constraints) (addContextBodyParens inner)
addTypeTopLevelParens (TParen inner) =
  TParen (addTypeTopLevelParens inner)
addTypeTopLevelParens ty = addSignatureTypeParens ty

addStandaloneKindSigParens :: Type -> Type
addStandaloneKindSigParens (TSourceSpan ann sub) = TSourceSpan ann (addStandaloneKindSigParens sub)
addStandaloneKindSigParens (TForall telescope inner) =
  TForall
    (telescope {forallTelescopeBinders = map addTyVarBinderParens (forallTelescopeBinders telescope)})
    (addForallBodyParens inner)
addStandaloneKindSigParens ty = addTypeTopLevelParens ty

addTypeIn :: TypeCtx -> Type -> Type
addTypeIn ctx ty =
  wrapTy (needsTypeParens ctx ty) (addSignatureTypeParensShared ctx 0 ty)

addSignatureTypeParensShared :: TypeCtx -> Int -> Type -> Type
addSignatureTypeParensShared ctx prec ty =
  let atom = addSignatureTypeParensShared CtxTypeAtom
   in case ty of
        TSourceSpan ann sub -> TSourceSpan ann (addSignatureTypeParensShared ctx prec sub)
        TVar {} -> ty
        TCon name promoted -> TCon name promoted
        TBuiltinCon {} -> ty
        TImplicitParam name inner -> TImplicitParam name (addImplicitParamBodyParens inner)
        TTypeLit {} -> ty
        TStar {} -> ty
        TQuasiQuote {} -> ty
        TForall telescope inner ->
          -- forallTypeParser uses contextOrFunTypeParser (not typeParser) for its
          -- body, so a bare nested TForall would fail to parse. Wrap it in TParen.
          wrapTy
            (prec > 0)
            ( TForall
                (telescope {forallTelescopeBinders = map addTyVarBinderParens (forallTelescopeBinders telescope)})
                (addForallBodyParens inner)
            )
        TExists binders inner ->
          -- The parser reads @exists@ as it reads @forall@.
          wrapTy
            (prec > 0)
            (TExists (map addTyVarBinderParens binders) (addForallBodyParens inner))
        TInfix lhs op promoted rhs ->
          -- Type operators are right-associative in GHC, so the RHS can contain
          -- nested TInfix without parens (a `op1` b `op2` c = a `op1` (b `op2` c)).
          -- The LHS needs parens for nested TInfix to prevent left-association.
          wrapTy (prec > 0) (TInfix (addTypeIn CtxTypeAppFun lhs) op promoted (addTypeIn CtxTypeInfixRhs rhs))
        TApp f x ->
          wrapTy (prec > 2) (TApp (addTypeIn CtxTypeAppFun f) (addTypeIn CtxTypeAppArg x))
        TTypeApp f x ->
          wrapTy (prec > 2) (TTypeApp (addTypeIn CtxTypeAppFun f) (addTypeIn CtxTypeAppVisibleArg x))
        TFun arrowKind a b ->
          wrapTy (prec > 0) (TFun (addArrowKindParens arrowKind) (addTypeIn CtxTypeFunArg a) (atom 0 b))
        TTuple tupleFlavor promoted elems ->
          TTuple tupleFlavor promoted (map addSignatureTypeParensInner elems)
        TUnboxedSum elems -> TUnboxedSum (map addSignatureTypeParensInner elems)
        TList promoted elems -> TList promoted (map addSignatureTypeParensInner elems)
        -- Inside an explicit TParen, TKindSig does not need an additional
        -- TParen wrapper since the enclosing delimiter already provides it.
        TParen inner -> TParen (addTypeInExplicitParenParens inner)
        -- TKindSig always needs parens in most contexts. The parser absorbs
        -- (ty :: kind) as TKindSig directly, so the TParen is not preserved
        -- through roundtrips. The pretty-printer relies on the TParen wrapper
        -- to produce the required parentheses.
        TKindSig ty' kind ->
          wrapTy True (TKindSig (atom 0 ty') (atom 0 kind))
        TContext constraints inner ->
          wrapTy (prec > 0) (TContext (addContextConstraints constraints) (atom 0 inner))
        TSplice body -> TSplice (addSpliceBodyParens body)
        TWildcard {} -> ty

addArrowKindParens :: ArrowKind -> ArrowKind
addArrowKindParens ArrowUnrestricted = ArrowUnrestricted
addArrowKindParens ArrowLinear = ArrowLinear
addArrowKindParens (ArrowExplicit ty) = ArrowExplicit (addSignatureTypeParens ty)

addTyVarBinderParens :: TyVarBinder -> TyVarBinder
addTyVarBinderParens tvb =
  tvb {tyVarBinderKind = fmap addSignatureTypeParens (tyVarBinderKind tvb)}

-- | Add parentheses to the kinds of the binders in the head of a declaration.
addBinderHeadParens :: BinderHead name -> BinderHead name
addBinderHeadParens head' =
  case head' of
    PrefixBinderHead name params -> PrefixBinderHead name (map addTyVarBinderParens params)
    InfixBinderHead lhs name rhs params ->
      InfixBinderHead (addTyVarBinderParens lhs) name (addTyVarBinderParens rhs) (map addTyVarBinderParens params)

-- | Process the body of a TForall. The forall body is parsed by
-- 'typeParser'. A bare kind signature usually changes attachment:
-- @forall a. t :: k@ parses as @(forall a. t) :: k@, not
-- @forall a. (t :: k)@. When the kind-signature subject is itself a forall,
-- however, @forall a. forall b. t :: k@ preserves the nested forall body and
-- does not need an extra TParen.
addForallBodyParens :: Type -> Type
addForallBodyParens (TSourceSpan ann sub) = TSourceSpan ann (addForallBodyParens sub)
addForallBodyParens (TKindSig ty kind)
  | typeStartsWithForall ty =
      TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty) (addSignatureTypeParensShared CtxTypeAtom 0 kind)
addForallBodyParens ty@(TForall {}) = addSignatureTypeParensShared CtxTypeAtom 0 ty
addForallBodyParens ty = addSignatureTypeParensShared CtxTypeAtom 0 ty

typeStartsWithForall :: Type -> Bool
typeStartsWithForall (TSourceSpan _ sub) = typeStartsWithForall sub
typeStartsWithForall TForall {} = True
typeStartsWithForall TExists {} = True
typeStartsWithForall _ = False

-- | Process the body of a TImplicitParam.
addImplicitParamBodyParens :: Type -> Type
addImplicitParamBodyParens (TSourceSpan ann sub) = TSourceSpan ann (addImplicitParamBodyParens sub)
addImplicitParamBodyParens ty = addSignatureTypeParensShared CtxTypeAtom 0 ty

-- | Process the body to the right of a constraint arrow in a top-level type
-- RHS. A bare kind signature there applies to the whole constrained type:
-- @type X = C => T :: K@ parses like @type X = (C => T) :: K@.
-- Parenthesize inner kind signatures to preserve @C => (T :: K)@.
addContextBodyParens :: Type -> Type
addContextBodyParens (TSourceSpan ann sub) = TSourceSpan ann (addContextBodyParens sub)
addContextBodyParens ty =
  case ty of
    TForall telescope inner ->
      TForall
        (telescope {forallTelescopeBinders = map addTyVarBinderParens (forallTelescopeBinders telescope)})
        (addContextBodyParens inner)
    TExists binders inner ->
      TExists (map addTyVarBinderParens binders) (addContextBodyParens inner)
    TKindSig ty' kind ->
      wrapTy
        True
        (TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty') (addSignatureTypeParensShared CtxTypeAtom 0 kind))
    TContext constraints inner ->
      TContext (map addContextConstraintDelimitedParens constraints) (addContextBodyParens inner)
    _ -> addSignatureTypeParensShared CtxTypeAtom 0 ty

-- | Process a type inside explicit delimiters (TParen, TTuple, etc.).
-- TKindSig does not need wrapping here because the enclosing delimiter
-- already provides the necessary parenthesization.
addSignatureTypeParensInner :: Type -> Type
addSignatureTypeParensInner = addTypeDelimitedParens

addTypeDelimitedParens :: Type -> Type
addTypeDelimitedParens (TSourceSpan ann sub) = TSourceSpan ann (addTypeDelimitedParens sub)
addTypeDelimitedParens (TImplicitParam name inner) =
  TImplicitParam name (addImplicitParamBodyParens inner)
addTypeDelimitedParens (TKindSig ty kind) =
  TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty) (addSignatureTypeParensShared CtxTypeAtom 0 kind)
addTypeDelimitedParens (TForall telescope inner) =
  TForall
    (telescope {forallTelescopeBinders = map addTyVarBinderParens (forallTelescopeBinders telescope)})
    (addForallBodyParens inner)
addTypeDelimitedParens (TExists binders inner) =
  TExists (map addTyVarBinderParens binders) (addForallBodyParens inner)
addTypeDelimitedParens (TContext constraints inner) =
  TContext (map addContextConstraintDelimitedParens constraints) (addContextBodyParens inner)
addTypeDelimitedParens (TInfix lhs op promoted rhs) =
  TInfix (addTypeIn CtxTypeAppFun lhs) op promoted (addTypeIn CtxTypeDelimitedInfixRhs rhs)
addTypeDelimitedParens (TApp f x) =
  TApp (addTypeIn CtxTypeAppFun f) (addTypeIn CtxTypeDelimitedAppArg x)
addTypeDelimitedParens (TTypeApp f x) =
  TTypeApp (addTypeIn CtxTypeAppFun f) (addTypeIn CtxTypeDelimitedAppVisibleArg x)
addTypeDelimitedParens (TFun arrowKind a b) =
  TFun (addArrowKindParens arrowKind) (addTypeIn CtxTypeFunArg a) (addSignatureTypeParensShared CtxTypeAtom 0 b)
addTypeDelimitedParens (TTuple tupleFlavor promoted elems) =
  TTuple tupleFlavor promoted (map addTypeDelimitedParens elems)
addTypeDelimitedParens (TUnboxedSum elems) =
  TUnboxedSum (map addTypeDelimitedParens elems)
addTypeDelimitedParens (TList promoted elems) =
  TList promoted (map addTypeDelimitedParens elems)
addTypeDelimitedParens (TParen inner) =
  TParen (addTypeInExplicitParenParens inner)
addTypeDelimitedParens ty = addSignatureTypeParensShared CtxTypeAtom 0 ty

addTypeInExplicitParenParens :: Type -> Type
addTypeInExplicitParenParens (TSourceSpan ann sub) = TSourceSpan ann (addTypeInExplicitParenParens sub)
addTypeInExplicitParenParens (TKindSig ty kind) =
  TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty) (addSignatureTypeParensShared CtxTypeAtom 0 kind)
addTypeInExplicitParenParens ty = addSignatureTypeParensShared CtxTypeAtom 0 ty

addContextConstraintDelimitedParens :: Type -> Type
addContextConstraintDelimitedParens (TSourceSpan ann sub) = TSourceSpan ann (addContextConstraintDelimitedParens sub)
addContextConstraintDelimitedParens (TImplicitParam name inner) =
  TImplicitParam name (addImplicitParamBodyParens inner)
addContextConstraintDelimitedParens (TInfix lhs op promoted rhs) =
  TInfix (addTypeIn CtxTypeAppFun lhs) op promoted (addContextConstraintDelimitedParens rhs)
addContextConstraintDelimitedParens (TApp f x) =
  TApp (addTypeIn CtxTypeAppFun f) (addContextConstraintDelimitedParens x)
addContextConstraintDelimitedParens (TTypeApp f x) =
  TTypeApp (addTypeIn CtxTypeAppFun f) (addTypeIn CtxTypeDelimitedAppVisibleArg x)
addContextConstraintDelimitedParens ty = addTypeDelimitedParens ty

-- | Process constraint types in a TContext.
-- In multi-constraint contexts, TKindSig doesn't need individual parens
-- (commas delimit). In single-constraint contexts, TKindSig needs parens.
addContextConstraints :: [Type] -> [Type]
addContextConstraints constraints =
  case constraints of
    [single] -> [addContextConstraintSingle single]
    _ -> map addContextConstraintMulti constraints

-- | Add parens to a single constraint in a context.
-- TKindSig needs wrapping here because there's no comma delimiter.
addContextConstraintSingle :: Type -> Type
addContextConstraintSingle = addSignatureTypeParens

-- | Add parens to a constraint in a multi-constraint context.
-- TKindSig doesn't need extra wrapping because commas delimit.
-- Strip TParen around TKindSig since it's unnecessary here.
addContextConstraintMulti :: Type -> Type
addContextConstraintMulti ty =
  case ty of
    TSourceSpan ann sub ->
      TSourceSpan ann (addContextConstraintMulti sub)
    TKindSig ty' kind ->
      -- In multi-constraint context, TKindSig doesn't need wrapping
      TKindSig (addSignatureTypeParensShared CtxTypeAtom 0 ty') (addSignatureTypeParensShared CtxTypeAtom 0 kind)
    TParen inner@(TKindSig {}) ->
      -- Strip TParen around TKindSig in multi-constraint context
      addContextConstraintMulti inner
    _ -> addSignatureTypeParens ty

-- ---------------------------------------------------------------------------
-- Patterns
-- ---------------------------------------------------------------------------

-- | Add parentheses to a pattern at all required positions.
--
-- >>> shorthand $ addPatternParens (PAs "xs" (PNegLit (LitInt 1 TInteger "1")))
-- PAs UnqualifiedName {"xs"} (PParen (PNegLit (LitInt 1 TInteger)))
--
-- >>> shorthand $ addPatternParens (PAs "xs" (PVar "x"))
-- PAs UnqualifiedName {"xs"} (PVar "x")
addPatternParens :: Pattern -> Pattern
addPatternParens pat =
  case pat of
    PSourceSpan sp sub -> PSourceSpan sp (addPatternParens sub)
    PVar {} -> pat
    PTypeBinder binder -> PTypeBinder (addTyVarBinderParens binder)
    PTypeSyntax form ty -> PTypeSyntax form (addSignatureTypeParens ty)
    PWildcard {} -> pat
    PLit lit -> PLit lit
    PQuasiQuote {} -> pat
    PTuple tupleFlavor elems -> PTuple tupleFlavor (map addPatternInDelimited elems)
    PUnboxedSum altIdx arity inner -> PUnboxedSum altIdx arity (addPatternInUnboxedSum altIdx inner)
    PList elems -> PList (map addPatternInDelimited elems)
    PCon con typeArgs args -> PCon con (map (addTypeIn CtxTypeAtom) typeArgs) (map addPatternAtomParens args)
    PBuiltinCon con typeArgs args ->
      PBuiltinCon con (map (addTypeIn CtxTypeAtom) typeArgs) (map addPatternAtomParens args)
    PInfix lhs op rhs -> PInfix (addPatternInfixOperandParens lhs) op (addPatternInfixRhsOperandParens rhs)
    PView viewExpr inner ->
      wrapPat True (PView (addViewExprParens viewExpr) (addPatternViewInnerParens inner))
    POr alts -> PParen (POr (map addPatternInDelimited alts))
    PAs name inner -> PAs name (addApatParens inner)
    PStrict inner -> PStrict (addApatParens inner)
    PIrrefutable inner -> PIrrefutable (addApatParens inner)
    PNegLit lit -> PNegLit lit
    PNPlusK name lit -> PNPlusK name lit
    PParen inner
      | POr alts <- peelPatternSourceSpan inner -> PParen (POr (map addPatternInDelimited alts))
      | otherwise -> PParen (addPatternInDelimited inner)
    PRecord con fields hasWildcard ->
      PRecord con [field {recordFieldValue = addPatternInRecordField (recordFieldValue field)} | field <- fields] hasWildcard
    PTypeSig inner ty -> PTypeSig (addPatternInfixOperandParens inner) (addSignatureTypeParens ty)
    PSplice body -> PSplice (addSpliceBodyParens body)

-- | Put parens around an n+k pattern at the start of a pattern.
-- An n+k pattern can be the left operand of an infix pattern, as in
-- @n + 1 : xs@.  At the start of a declaration, @n + 1@ starts a
-- definition of @(+)@, so the n+k pattern needs parens there.
wrapLeadingNPlusK :: Pattern -> Pattern
wrapLeadingNPlusK pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (wrapLeadingNPlusK sub)
    PNPlusK {} -> wrapPat True pat
    PInfix lhs op rhs -> PInfix (wrapLeadingNPlusK lhs) op rhs
    _ -> pat

-- | Add parens for a pattern inside a delimited context (tuples, lists, etc.).
-- View patterns don't need extra parens there.
addPatternInDelimited :: Pattern -> Pattern
addPatternInDelimited = addPatternInDelimitedWith True

addPatternInDelimitedWith :: Bool -> Pattern -> Pattern
addPatternInDelimitedWith allowLayoutTypeSig pat =
  case peelPatternSourceSpan pat of
    PView viewExpr inner ->
      PView
        ((if allowLayoutTypeSig then addViewExprParensAllowLayoutTypeSig else addViewExprParens) viewExpr)
        (addPatternViewInnerParens inner)
    PAs name inner -> PAs name (addApatParens inner)
    PStrict inner -> PStrict (addApatParens inner)
    PIrrefutable inner -> PIrrefutable (addApatParens inner)
    _ -> addPatternParens pat

addPatternInUnboxedSum :: Int -> Pattern -> Pattern
addPatternInUnboxedSum altIdx = addPatternInDelimitedWith (altIdx > 0)

addPatternInRecordField :: Pattern -> Pattern
addPatternInRecordField = addPatternInDelimitedWith True

-- | Template Haskell pattern quotes accept typed patterns only when they are
-- parenthesized: @[p| (a :: T) |]@ parses, but @[p| a :: T |]@ does not.
addTHPatQuoteParens :: Pattern -> Pattern
addTHPatQuoteParens pat =
  let pat' = addPatternParens pat
   in case peelPatternSourceSpan pat' of
        PTypeSig {} -> wrapPat True pat'
        _ -> pat'

-- | Add parens for a pattern nested inside a view pattern.
-- Nested view patterns do not need extra parens.
addPatternViewInnerParens :: Pattern -> Pattern
addPatternViewInnerParens pat =
  case pat of
    PSourceSpan sp sub -> PSourceSpan sp (addPatternViewInnerParens sub)
    PView viewExpr inner ->
      PView (addViewExprParens viewExpr) (addPatternViewInnerParens inner)
    _ -> addPatternParens pat

addViewExprParens :: Expr -> Expr
addViewExprParens = addViewExprParensWith False

addViewExprParensAllowLayoutTypeSig :: Expr -> Expr
addViewExprParensAllowLayoutTypeSig = addViewExprParensWith True

addViewExprParensWith :: Bool -> Expr -> Expr
addViewExprParensWith allowLayoutTypeSig expr =
  wrapExpr (viewExprNeedsOuterParens expr) (addViewExprBodyParens expr)
  where
    -- View-pattern expressions are followed by @-> pat@ inside a pattern, and
    -- that arrow gives the expression parser a hard boundary.  That lets block
    -- arguments stay bare in application chains where ordinary expression
    -- printing would add parens to protect the following syntax.
    --
    -- With MultiWayIf, UnboxedSums, ViewPatterns, and BlockArguments enabled,
    -- this is valid in a pattern context:
    --
    --   f (# [] if | let {} -> [] [] -> _ | #) = ()
    --
    -- and parses like:
    --
    --   f (# ([] (if | let {} -> []) [] -> _) | #) = ()
    --
    -- The same unboxed-sum spelling is not valid as an expression RHS; GHC is
    -- the source of truth, so this exception only applies while printing view
    -- patterns.
    --
    -- Type signatures remain different.  A block argument ending in @:: T@
    -- can still capture the following arrow or change the parsed shape, so it
    -- stays parenthesized:
    --
    --   f (([] (if | [] -> [] :: T)) -> p) = ()
    addViewExprBodyParens e =
      case e of
        ESourceSpan ann sub -> ESourceSpan ann (addViewExprBodyParens sub)
        EInfix {} -> addViewExprInfixParens e
        EApp {} -> addViewExprAppChainParens e
        EStatic {} -> addViewExprAppChainParens e
        _ -> addExprParens e

    addViewExprInfixParens e =
      case e of
        ESourceSpan ann sub -> ESourceSpan ann (addViewExprInfixParens sub)
        EInfix lhs op rhs ->
          EInfix
            (addViewExprInfixLhsParens lhs)
            op
            (addExprParensIn (CtxInfixRhs False) rhs)
        _ -> addExprParens e

    addViewExprInfixLhsParens e =
      case e of
        ESourceSpan ann sub -> ESourceSpan ann (addViewExprInfixLhsParens sub)
        EInfix lhs op rhs ->
          EInfix
            (addViewExprInfixLhsParens lhs)
            op
            (addExprParensIn (CtxInfixRhs True) rhs)
        _
          | viewExprInfixLhsCanStayBare e ->
              addViewExprAppChainParens e
          | otherwise ->
              addExprParensIn CtxInfixLhs e

    addViewExprAppChainParens e =
      let (root, args) = flattenApps e
          addArgs = map (\(isLast, arg) -> addExprParensIn (viewExprAppArgCtx isLast arg) arg) . markLast
       in withStaticRoot root args addAppFunParens addArgs

    viewExprAppArgCtx isLast arg
      | viewExprAppArgCanStayBare isLast arg = CtxAppArgNoParens
      | isLast = CtxAppArg
      | isGreedyExpr arg = CtxAppArgGreedy
      | otherwise = CtxAppArg

    viewExprAppArgCanStayBare isLast arg =
      isBlockExpr arg
        && not (endsWithTypeSig arg)
        && (isLast || not (viewExprBlockArgAbsorbsFollowingAppArg arg))

    viewExprBlockArgAbsorbsFollowingAppArg arg =
      case peelExprSourceSpan arg of
        EIf {} -> True
        ELambdaPats {} -> True
        ELetDecls {} -> True
        EProc {} -> True
        _ -> False

    viewExprInfixLhsCanStayBare e =
      case peelExprSourceSpan e of
        EApp {} ->
          case reverse (snd (flattenApps e)) of
            arg : _ -> viewExprBlockArgCanPrecedeInfixOp arg
            [] -> False
        _ -> False

    viewExprBlockArgCanPrecedeInfixOp arg =
      case peelExprSourceSpan arg of
        EMultiWayIf {} -> not (endsWithTypeSig arg)
        _ -> False

    markLast [] = []
    markLast [x] = [(True, x)]
    markLast (x : xs) = (False, x) : markLast xs

    viewExprNeedsOuterParens e =
      isTypeSyntaxExpr e || (endsWithTypeSig e && not (viewExprTypeSigCanStayBare e))

    viewExprTypeSigCanStayBare e =
      allowLayoutTypeSig && isBareViewExprBlock e && not (classicIfTypeSigNeedsParens e)

    isTypeSyntaxExpr e =
      case peelExprSourceSpan e of
        ETypeSyntax {} -> True
        _ -> False

    isBareViewExprBlock e =
      case peelExprSourceSpan e of
        ECase {} -> True
        EIf {} -> True
        EMultiWayIf {} -> True
        ELambdaCase {} -> True
        ELambdaCases {} -> True
        _ -> False

    classicIfTypeSigNeedsParens e =
      case peelExprSourceSpan e of
        EIf _ _ no -> elseBranchHasDirectTypeSig no
        _ -> False

    elseBranchHasDirectTypeSig branch =
      case peelExprSourceSpan branch of
        ETypeSig {} -> True
        _ -> False

addPatternAtomParens :: Pattern -> Pattern
addPatternAtomParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addPatternAtomParens sub)
    PVar {} -> addPatternParens pat
    PTypeBinder {} -> addPatternParens pat
    PTypeSyntax {} -> addPatternParens pat
    PWildcard {} -> addPatternParens pat
    PLit {} -> addPatternParens pat
    PQuasiQuote {} -> addPatternParens pat
    PNegLit {} -> wrapPat True (addPatternParens pat)
    -- An n+k pattern is a top-level pattern form, so each atom position
    -- needs parentheses.
    PNPlusK {} -> wrapPat True (addPatternParens pat)
    PList {} -> addPatternParens pat
    PTuple {} -> addPatternParens pat
    PUnboxedSum {} -> addPatternParens pat
    PParen {} -> addPatternParens pat
    PStrict {} -> addPatternParens pat
    PIrrefutable {} -> addPatternParens pat
    PView {} -> addPatternParens pat
    POr {} -> addPatternParens pat
    PAs {} -> addPatternParens pat
    PSplice {} -> addPatternParens pat
    PRecord {} -> addPatternParens pat
    PCon _ [] [] -> addPatternParens pat
    PBuiltinCon _ [] [] -> addPatternParens pat
    PInfix {} -> wrapPat True (addPatternParens pat)
    _ -> wrapPat True (addPatternParens pat)

-- | Add parens for a pattern in infix-pattern operand position.
-- In Haskell's grammar, infix patterns have the form @pat10 conop pat10@,
-- where @pat10@ allows constructor application patterns. Non-nullary 'PCon'
-- does not need wrapping here because constructor application binds tighter
-- than infix operators.
addPatternInfixOperandParens :: Pattern -> Pattern
addPatternInfixOperandParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addPatternInfixOperandParens sub)
    PNegLit _ -> addPatternParens pat
    -- The left operand of an infix pattern can be an n+k pattern, as in
    -- @n + 1 : xs@.
    PNPlusK {} -> addPatternParens pat
    PCon {} -> addPatternParens pat
    PBuiltinCon {} -> addPatternParens pat
    PInfix {} -> addPatternParens pat
    _ -> addPatternAtomParens pat

-- | Add parens for the right operand of a 'PInfix' pattern.
-- The parser builds left-associated chains, so a nested 'PInfix' on the RHS
-- needs explicit grouping.
addPatternInfixRhsOperandParens :: Pattern -> Pattern
addPatternInfixRhsOperandParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addPatternInfixRhsOperandParens sub)
    -- Negative literal patterns are pat10/lpat forms, so they can appear
    -- directly as either operand of an infix pattern.
    PNegLit {} -> addPatternParens pat
    PCon {} -> addPatternParens pat
    PBuiltinCon {} -> addPatternParens pat
    PInfix {} -> wrapPat True (addPatternParens pat)
    _ -> addPatternAtomParens pat

-- | Add parens for a pattern in arrow binder position (lambda/proc).
-- Type-signatured, negated literal, infix, and non-nullary constructor patterns
-- must be parenthesized to avoid ambiguity.
addArrowBndrPatternParens :: Pattern -> Pattern
addArrowBndrPatternParens p@(PTypeSig {}) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PNegLit {}) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PNPlusK {}) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PInfix {}) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PCon _ (_ : _) _) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PCon _ [] (_ : _)) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PBuiltinCon _ (_ : _) _) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens p@(PBuiltinCon _ [] (_ : _)) = wrapPat True (addPatternParens p)
addArrowBndrPatternParens pat = addPatternParens pat

-- | Add parens for a pattern in function-head argument position.
addFunctionHeadPatternAtomParens :: Pattern -> Pattern
addFunctionHeadPatternAtomParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addFunctionHeadPatternAtomParens sub)
    PParen (PTypeSig inner@(PVar {}) ty) ->
      PParen (PTypeSig (addPatternInfixOperandParens inner) (addSignatureTypeParens ty))
    PNegLit {} -> wrapPat True (addPatternParens pat)
    PTypeSyntax {} -> wrapPat True (addPatternParens pat)
    PCon _ typeArgs args
      | not (null typeArgs) || not (null args) -> wrapPat True (addPatternParens pat)
    PBuiltinCon _ typeArgs args
      | not (null typeArgs) || not (null args) -> wrapPat True (addPatternParens pat)
    PTypeSig inner@(PVar {}) ty ->
      wrapPat True (PTypeSig (addPatternInfixOperandParens inner) (addSignatureTypeParens ty))
    PTypeSig {} -> wrapPat True (addPatternParens pat)
    PAs {} -> addPatternParens pat
    PRecord {} -> addPatternParens pat
    _ -> addPatternAtomParens pat

-- | Add parens for infix function-head operands.
addInfixFunctionHeadPatternAtomParens :: Pattern -> Pattern
addInfixFunctionHeadPatternAtomParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addInfixFunctionHeadPatternAtomParens sub)
    -- Infix function heads use infix-pattern operand grammar, where negative
    -- literal patterns do not require apat parentheses.
    PNegLit {} -> addPatternParens pat
    -- In a function head, @n + 1 `op` x@ does not parse as an n+k operand.
    PNPlusK {} -> wrapPat True (addPatternParens pat)
    PAs {} -> addPatternParens pat
    PTypeSig {} -> wrapPat True (addPatternParens pat)
    PInfix {} -> wrapLeadingNPlusK (addPatternParens pat)
    _ -> addPatternParens pat

-- | Add parens for the inner pattern of @, !, ~.
--
-- A nullary constructor without type arguments (e.g., @EQ@) is an atom and
-- needs no wrapping: @!EQ@, @~EQ@, @y\@EQ@ are all valid Haskell. However,
-- a constructor with type arguments (e.g., @Nothing \@Int@) must be wrapped
-- because @!Nothing \@Int@ is a parse error in GHC — it needs @!(Nothing \@Int)@.
addPatternAtomStrictParens :: Pattern -> Pattern
addPatternAtomStrictParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addPatternAtomStrictParens sub)
    PNegLit {} -> wrapPat True (addPatternParens pat)
    PTypeSyntax {} -> wrapPat True (addPatternParens pat)
    PCon _ (_ : _) [] -> wrapPat True (addPatternParens pat)
    PBuiltinCon _ (_ : _) [] -> wrapPat True (addPatternParens pat)
    PAs {} -> addPatternParens pat
    PStrict {} -> wrapPat True (addPatternParens pat)
    PIrrefutable {} -> wrapPat True (addPatternParens pat)
    PRecord {} -> addPatternParens pat
    PSplice {} -> wrapPat True (addPatternParens pat)
    _ -> addPatternAtomParens pat

-- | Add parens for an atomic pattern (@apat@) context.
--
-- As-patterns and the @!@ / @~@ prefixes accept another @apat@ as their body,
-- including symbolic binders such as @(+)\@C@.
addApatParens :: Pattern -> Pattern
addApatParens pat =
  case pat of
    PSourceSpan ann sub -> PSourceSpan ann (addApatParens sub)
    PAs name inner -> PAs name (addApatParens inner)
    _ -> addPatternAtomStrictParens pat

-- ---------------------------------------------------------------------------
-- Arrow commands
-- ---------------------------------------------------------------------------

data CmdCtx
  = CtxCmdTop
  | CtxCmdDoStmt

addCmdParens :: Cmd -> Cmd
addCmdParens = addCmdParensIn CtxCmdTop

addCmdParensIn :: CmdCtx -> Cmd -> Cmd
addCmdParensIn ctx cmd =
  case cmd of
    CmdSourceSpan ann inner -> CmdSourceSpan ann (addCmdParensIn ctx inner)
    CmdArrApp lhs appTy rhs ->
      CmdArrApp (addCmdArrAppLhsParens lhs) appTy (addCmdArrAppRhsParens ctx rhs)
    CmdInfix l op r ->
      CmdInfix (addCmdInfixLhsParens l) op (addCmdInfixRhsParens False r)
    CmdDo stmts ->
      CmdDo (map addCmdDoStmtParens stmts)
    CmdIf cond yes no ->
      CmdIf (addExprParens cond) (addCmdParens yes) (addCmdParens no)
    CmdCase scrut alts ->
      CmdCase (addExprParens scrut) (map addCmdCaseAltParens alts)
    CmdLet decls body ->
      CmdLet (map addDeclParens decls) (addCmdParens body)
    CmdLam pats body ->
      CmdLam (map addPatternAtomParens pats) (addCmdParens body)
    CmdApp c e ->
      CmdApp (addCmdParens c) (addExprParensPrec 3 e)
    CmdPar c ->
      CmdPar (addCmdParens c)
    CmdArrForm op args ->
      CmdArrForm (addExprParensPrec 3 op) (map addCmdAtomParens args)
  where
    addCmdInfixLhsParens inner =
      case inner of
        CmdSourceSpan ann sub -> CmdSourceSpan ann (addCmdInfixLhsParens sub)
        CmdInfix l op r ->
          CmdInfix
            (addCmdInfixLhsParens l)
            op
            (addCmdInfixRhsParens True r)
        _ -> wrapCmdInfixLhs (addCmdParens inner)

    addCmdInfixRhsParens protectFollowingInfix inner =
      let inner' = addCmdParens inner
       in wrapCmd
            ( case peelCmdSourceSpan inner' of
                CmdArrApp {} -> True
                CmdInfix {} -> True
                _ -> protectFollowingInfix && cmdAbsorbsFollowingInfix inner'
            )
            inner'

    wrapCmdInfixLhs inner =
      case peelCmdSourceSpan inner of
        CmdArrApp {} -> CmdPar inner
        CmdIf {} -> CmdPar inner
        CmdLet {} -> CmdPar inner
        CmdLam {} -> CmdPar inner
        _ -> inner

    cmdAbsorbsFollowingInfix inner =
      case peelCmdSourceSpan inner of
        CmdLam {} -> True
        CmdLet {} -> True
        CmdIf {} -> True
        CmdCase {} -> True
        CmdDo {} -> True
        CmdInfix _ _ rhs -> cmdAbsorbsFollowingInfix rhs
        _ -> False

-- | Add parens for an atomic command (@acmd@) context: the command
-- arguments of a control operator form.
addCmdAtomParens :: Cmd -> Cmd
addCmdAtomParens cmd =
  let cmd' = addCmdParens cmd
   in wrapCmd (not (isCmdAtom (peelCmdSourceSpan cmd'))) cmd'
  where
    isCmdAtom CmdPar {} = True
    isCmdAtom CmdArrForm {} = True
    isCmdAtom _ = False

addCmdArrAppLhsParens :: Expr -> Expr
addCmdArrAppLhsParens lhs =
  wrapExpr (cmdArrAppLhsNeedsParens lhs) (addExprParensPrec 1 lhs)

cmdArrAppLhsNeedsParens :: Expr -> Bool
cmdArrAppLhsNeedsParens expr =
  startsWithBlockExpr expr
    || isOpenEnded expr
    || endsWithTypeSig expr
    || endsWithCmdLayoutTail expr

-- | Arrow tails are parsed outside the expression grammar, so a command lhs that
-- ends in a layout block needs explicit grouping even when the same expression
-- can stay bare before ordinary expression suffixes like @::@ or @\@-type apps.
endsWithCmdLayoutTail :: Expr -> Bool
endsWithCmdLayoutTail = \case
  ESourceSpan _ sub -> endsWithCmdLayoutTail sub
  expr | endsWithCmdLayoutBlock expr -> True
  EInfix _ _ rhs -> endsWithCmdLayoutTail rhs
  ENegate inner -> endsWithCmdLayoutTail inner
  EPragma _ inner -> endsWithCmdLayoutTail inner
  EApp _ arg -> endsWithCmdLayoutBlock arg
  EStatic arg -> endsWithCmdLayoutBlock arg
  _ -> False

endsWithCmdLayoutBlock :: Expr -> Bool
endsWithCmdLayoutBlock = \case
  ESourceSpan _ sub -> endsWithCmdLayoutBlock sub
  EDo {} -> True
  ELambdaCase {} -> True
  ELambdaCases {} -> True
  EApp _ arg -> endsWithCmdLayoutBlock arg
  EStatic arg -> endsWithCmdLayoutBlock arg
  _ -> False

addCmdArrAppRhsParens :: CmdCtx -> Expr -> Expr
addCmdArrAppRhsParens ctx rhs =
  wrapExpr (cmdTopNeedsRhsParens && endsWithTypeSig rhs) (addExprParens rhs)
  where
    cmdTopNeedsRhsParens =
      case ctx of
        CtxCmdTop -> True
        CtxCmdDoStmt -> False

addCmdDoStmtParens :: DoStmt Cmd -> DoStmt Cmd
addCmdDoStmtParens stmt =
  case stmt of
    DoSourceSpan ann inner -> DoSourceSpan ann (addCmdDoStmtParens inner)
    DoBind pat cmd' -> DoBind (addPatternParens pat) (addCmdParensIn CtxCmdDoStmt cmd')
    DoLetDecls decls -> DoLetDecls (map addDeclParens decls)
    DoExpr cmd' -> DoExpr (wrapCmd (isLetCmd cmd') (addCmdParensIn CtxCmdDoStmt cmd'))
    DoRecStmt stmts -> DoRecStmt (map addCmdDoStmtParens stmts)
  where
    isLetCmd CmdLet {} = True
    isLetCmd (CmdSourceSpan _ sub) = isLetCmd sub
    isLetCmd _ = False

addCmdCaseAltParens :: CaseAlt Cmd -> CaseAlt Cmd
addCmdCaseAltParens (CaseAlt anns pat rhs) =
  CaseAlt anns (addCaseAltPatternParens rhs pat) (addCmdCaseAltRhsParens rhs)

addCmdCaseAltRhsParens :: Rhs Cmd -> Rhs Cmd
addCmdCaseAltRhsParens rhs =
  case rhs of
    UnguardedRhs sp body whereDecls ->
      UnguardedRhs sp (addCmdParens body) (fmap (map addDeclParens) whereDecls)
    GuardedRhss sp guards whereDecls ->
      GuardedRhss sp (map addCmdGuardedRhsParens guards) (fmap (map addDeclParens) whereDecls)

addCmdGuardedRhsParens :: GuardedRhs Cmd -> GuardedRhs Cmd
addCmdGuardedRhsParens grhs =
  grhs
    { guardedRhsGuards = addGuardQualifiersParens GuardArrow (guardedRhsGuards grhs),
      guardedRhsBody = addCmdParens (guardedRhsBody grhs)
    }
