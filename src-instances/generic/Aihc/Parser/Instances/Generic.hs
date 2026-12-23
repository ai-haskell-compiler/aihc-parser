{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Module      : Aihc.Parser.Instances.Generic
-- Description : Generic instances
-- License     : Unlicense
--
-- This module defines the 'Generic' instances for the syntax tree, the
-- lexer tokens, and the parser types. It is part of the public sublibrary
-- @aihc-parser:generic@. Import it to bring the instances into scope:
--
-- > import Aihc.Parser.Instances.Generic ()
module Aihc.Parser.Instances.Generic () where

import Aihc.Parser.Internal.Types
  ( ExtensionSet (..),
    FoundToken (..),
    LexToken (..),
    LexTokenKind (..),
    ParserConfig (..),
    ParserErrorComponent (..),
    SourceSpan (..),
    TokenOrigin (..),
    Trace (..),
    TraceEntry (..),
  )
import Aihc.Parser.Syntax
import GHC.Generics (Generic)

deriving instance Generic Extension

deriving instance Generic ExtensionSet

deriving instance Generic ExtensionSetting

deriving instance Generic LanguageEdition

deriving instance Generic ModuleHeaderPragmas

deriving instance Generic SourceSpan

deriving instance Generic Name

deriving instance Generic UnqualifiedName

deriving instance Generic NameType

deriving instance Generic PragmaUnpackKind

deriving instance Generic PragmaType

deriving instance Generic Pragma

deriving instance Generic Module

deriving instance Generic ModuleHead

deriving instance Generic IEEntityNamespace

deriving instance Generic IEBundledNamespace

deriving instance Generic IEBundledMember

deriving instance Generic ExportSpec

deriving instance Generic ImportDecl

deriving instance Generic ImportLevel

deriving instance Generic ImportSpec

deriving instance Generic ImportItem

deriving instance Generic Decl

deriving instance Generic RuleDecl

deriving instance Generic RuleActivation

deriving instance Generic RuleBinder

deriving instance Generic MultiplicityTag

deriving instance Generic ValueDecl

deriving instance Generic Match

deriving instance Generic MatchHeadForm

deriving instance Generic PatSynDir

deriving instance Generic PatSynArgs

deriving instance Generic PatSynDecl

deriving instance Generic (Rhs body)

deriving instance Generic (GuardedRhs body)

deriving instance Generic GuardQualifier

deriving instance Generic Literal

deriving instance Generic TupleFlavor

deriving instance Generic (RecordField a)

deriving instance Generic Pattern

deriving instance Generic TypeSyntaxForm

deriving instance Generic ForallVis

deriving instance Generic ForallTelescope

deriving instance Generic ArrowKind

deriving instance Generic Type

deriving instance Generic BuiltinCon

deriving instance Generic TypeLiteral

deriving instance Generic NumericType

deriving instance Generic FloatBase

deriving instance Generic FloatType

deriving instance Generic FloatValue

deriving instance Generic TypePromotion

deriving instance Generic TyVarBSpecificity

deriving instance Generic TyVarBVisibility

deriving instance Generic TyVarBinder

deriving instance Generic TypeHeadForm

deriving instance Generic (BinderHead name)

deriving instance Generic Role

deriving instance Generic RoleAnnotation

deriving instance Generic TypeSynDecl

deriving instance Generic TypeFamilyDecl

deriving instance Generic TypeFamilyResultSig

deriving instance Generic TypeFamilyInjectivity

deriving instance Generic TypeFamilyEq

deriving instance Generic DataFamilyDecl

deriving instance Generic TypeFamilyInst

deriving instance Generic DataFamilyInst

deriving instance Generic DataDecl

deriving instance Generic NewtypeDecl

deriving instance Generic DataConDecl

deriving instance Generic GadtBody

deriving instance Generic BangType

deriving instance Generic FieldDecl

deriving instance Generic DerivingClause

deriving instance Generic DerivingStrategy

deriving instance Generic StandaloneDerivingDecl

deriving instance Generic ClassDecl

deriving instance Generic FunctionalDependency

deriving instance Generic ClassDeclItem

deriving instance Generic InstanceDecl

deriving instance Generic InstanceOverlapPragma

deriving instance Generic InstanceDeclItem

deriving instance Generic FixityAssoc

deriving instance Generic ForeignDecl

deriving instance Generic ForeignEntitySpec

deriving instance Generic ForeignDirection

deriving instance Generic CallConv

deriving instance Generic ForeignSafety

deriving instance Generic Expr

deriving instance Generic (CaseAlt body)

deriving instance Generic LambdaCaseAlt

deriving instance Generic DoFlavor

deriving instance Generic (DoStmt body)

deriving instance Generic Cmd

deriving instance Generic ArrAppType

deriving instance Generic CompStmt

deriving instance Generic ArithSeq

deriving instance Generic LexTokenKind

deriving instance Generic TokenOrigin

deriving instance Generic LexToken

deriving instance Generic FoundToken

deriving instance Generic ParserErrorComponent

deriving instance Generic TraceEntry

deriving instance Generic Trace

deriving instance Generic ParserConfig
