{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Module      : Aihc.Parser.Instances.NFData
-- Description : NFData instances
-- License     : Unlicense
--
-- This module defines the 'NFData' instances for the syntax tree, the
-- lexer tokens, and the parser types. It is part of the public sublibrary
-- @aihc-parser:nfdata@. Import it to bring the instances into scope:
--
-- > import Aihc.Parser.Instances.NFData ()
--
-- Most instances use the 'GHC.Generics.Generic' instances from
-- "Aihc.Parser.Instances.Generic" in the sublibrary @aihc-parser:generic@.
module Aihc.Parser.Instances.NFData () where

import Aihc.Parser.Instances.Generic ()
import Aihc.Parser.Internal.Types
  ( FoundToken,
    LexToken,
    LexTokenKind,
    ParseResult (..),
    ParserConfig,
    TokStream (..),
    TokenOrigin,
    Trace,
    TraceEntry,
  )
import Aihc.Parser.Syntax
import Control.DeepSeq (NFData (..))

instance NFData Extension

instance NFData ExtensionSet

instance NFData ExtensionSetting

instance NFData LanguageEdition

instance NFData ModuleHeaderPragmas

instance NFData Name

instance NFData UnqualifiedName

instance NFData NameType

instance NFData PragmaUnpackKind

instance NFData PragmaType

instance NFData Pragma

instance NFData Module

instance NFData ModuleHead

instance NFData IEEntityNamespace

instance NFData IEBundledNamespace

instance NFData IEBundledMember

instance NFData ExportSpec

instance NFData ImportDecl

instance NFData ImportLevel

instance NFData ImportSpec

instance NFData ImportItem

instance NFData Decl

instance NFData RuleDecl

instance NFData RuleActivation

instance NFData RuleBinder

instance NFData MultiplicityTag

instance NFData ValueDecl

instance NFData Match

instance NFData MatchHeadForm

instance NFData PatSynDir

instance NFData PatSynArgs

instance NFData PatSynDecl

instance (NFData body) => NFData (Rhs body)

instance (NFData body) => NFData (GuardedRhs body)

instance NFData GuardQualifier

instance NFData Literal

instance NFData TupleFlavor

instance (NFData a) => NFData (RecordField a)

instance NFData Pattern

instance NFData TypeSyntaxForm

instance NFData ForallVis

instance NFData ForallTelescope

instance NFData ArrowKind

instance NFData Type

instance NFData BuiltinCon

instance NFData TypeLiteral

instance NFData NumericType

instance NFData FloatBase

instance NFData FloatType

instance NFData FloatValue

instance NFData TypePromotion

instance NFData TyVarBSpecificity

instance NFData TyVarBVisibility

instance NFData TyVarBinder

instance NFData TypeHeadForm

instance (NFData name) => NFData (BinderHead name)

instance NFData Role

instance NFData RoleAnnotation

instance NFData TypeSynDecl

instance NFData TypeFamilyDecl

instance NFData TypeFamilyResultSig

instance NFData TypeFamilyInjectivity

instance NFData TypeFamilyEq

instance NFData DataFamilyDecl

instance NFData TypeFamilyInst

instance NFData DataFamilyInst

instance NFData DataDecl

instance NFData NewtypeDecl

instance NFData DataConDecl

instance NFData GadtBody

instance NFData BangType

instance NFData FieldDecl

instance NFData DerivingClause

instance NFData DerivingStrategy

instance NFData StandaloneDerivingDecl

instance NFData ClassDecl

instance NFData FunctionalDependency

instance NFData ClassDeclItem

instance NFData InstanceDecl

instance NFData InstanceOverlapPragma

instance NFData InstanceDeclItem

instance NFData FixityAssoc

instance NFData ForeignDecl

instance NFData ForeignEntitySpec

instance NFData ForeignDirection

instance NFData CallConv

instance NFData ForeignSafety

instance NFData Expr

instance (NFData body) => NFData (CaseAlt body)

instance NFData LambdaCaseAlt

instance NFData DoFlavor

instance (NFData body) => NFData (DoStmt body)

instance NFData Cmd

instance NFData ArrAppType

instance NFData CompStmt

instance NFData ArithSeq

instance NFData LexTokenKind

instance NFData TokenOrigin

instance NFData LexToken

instance NFData FoundToken

instance NFData TraceEntry

instance NFData Trace

instance NFData ParserConfig

-- | Every field is strict and none of them holds a thunk once the span is in
-- weak head normal form, so forcing the span is all there is to do.
instance NFData SourceSpan where
  rnf span' = span' `seq` ()

-- | Do not force the lazy raw token list.
instance NFData TokStream where
  rnf ts =
    rnf (tokStreamPendingPragmas ts) `seq`
      rnf (tokStreamPrevToken ts) `seq`
        rnf (tokStreamExtensionSet ts) `seq`
          rnf (tokStreamEOFEmitted ts)

instance (NFData a) => NFData (ParseResult a) where
  rnf parseResult =
    case parseResult of
      ParseOk parsed -> rnf parsed
      ParseErr errs -> rnf errs
