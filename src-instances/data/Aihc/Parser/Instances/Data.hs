{-# LANGUAGE StandaloneDeriving #-}
{-# OPTIONS_GHC -Wno-orphans #-}

-- |
-- Module      : Aihc.Parser.Instances.Data
-- Description : Data instances
-- License     : Unlicense
--
-- This module defines the 'Data' instances for the syntax tree and the
-- lexer token kinds. It is part of the public sublibrary
-- @aihc-parser:data@. Import it to bring the instances into scope:
--
-- > import Aihc.Parser.Instances.Data ()
module Aihc.Parser.Instances.Data () where

import Aihc.Parser.Internal.Types (LexTokenKind (..), SourceSpan (..))
import Aihc.Parser.Syntax
import Data.Data (Data)

deriving instance Data Extension

deriving instance Data ExtensionSetting

deriving instance Data SourceSpan

deriving instance Data Name

deriving instance Data UnqualifiedName

deriving instance Data NameType

deriving instance Data PragmaUnpackKind

deriving instance Data PragmaType

deriving instance Data Pragma

deriving instance Data Module

deriving instance Data ModuleHead

deriving instance Data IEEntityNamespace

deriving instance Data IEBundledNamespace

deriving instance Data IEBundledMember

deriving instance Data ExportSpec

deriving instance Data ImportDecl

deriving instance Data ImportLevel

deriving instance Data ImportSpec

deriving instance Data ImportItem

deriving instance Data Decl

deriving instance Data RuleDecl

deriving instance Data RuleActivation

deriving instance Data RuleBinder

deriving instance Data MultiplicityTag

deriving instance Data ValueDecl

deriving instance Data Match

deriving instance Data MatchHeadForm

deriving instance Data PatSynDir

deriving instance Data PatSynArgs

deriving instance Data PatSynDecl

deriving instance (Data body) => Data (Rhs body)

deriving instance (Data body) => Data (GuardedRhs body)

deriving instance Data GuardQualifier

deriving instance Data Literal

deriving instance Data TupleFlavor

deriving instance (Data a) => Data (RecordField a)

deriving instance Data Pattern

deriving instance Data TypeSyntaxForm

deriving instance Data ForallVis

deriving instance Data ForallTelescope

deriving instance Data ArrowKind

deriving instance Data Type

deriving instance Data BuiltinCon

deriving instance Data TypeLiteral

deriving instance Data NumericType

deriving instance Data FloatBase

deriving instance Data FloatType

deriving instance Data FloatValue

deriving instance Data TypePromotion

deriving instance Data TyVarBSpecificity

deriving instance Data TyVarBVisibility

deriving instance Data TyVarBinder

deriving instance Data TypeHeadForm

deriving instance (Data name) => Data (BinderHead name)

deriving instance Data Role

deriving instance Data RoleAnnotation

deriving instance Data TypeSynDecl

deriving instance Data TypeFamilyDecl

deriving instance Data TypeFamilyResultSig

deriving instance Data TypeFamilyInjectivity

deriving instance Data TypeFamilyEq

deriving instance Data DataFamilyDecl

deriving instance Data TypeFamilyInst

deriving instance Data DataFamilyInst

deriving instance Data DataDecl

deriving instance Data NewtypeDecl

deriving instance Data DataConDecl

deriving instance Data GadtBody

deriving instance Data BangType

deriving instance Data FieldDecl

deriving instance Data DerivingClause

deriving instance Data DerivingStrategy

deriving instance Data StandaloneDerivingDecl

deriving instance Data ClassDecl

deriving instance Data FunctionalDependency

deriving instance Data ClassDeclItem

deriving instance Data InstanceDecl

deriving instance Data InstanceOverlapPragma

deriving instance Data InstanceDeclItem

deriving instance Data FixityAssoc

deriving instance Data ForeignDecl

deriving instance Data ForeignEntitySpec

deriving instance Data ForeignDirection

deriving instance Data CallConv

deriving instance Data ForeignSafety

deriving instance Data Expr

deriving instance (Data body) => Data (CaseAlt body)

deriving instance Data LambdaCaseAlt

deriving instance Data DoFlavor

deriving instance (Data body) => Data (DoStmt body)

deriving instance Data Cmd

deriving instance Data ArrAppType

deriving instance Data CompStmt

deriving instance Data ArithSeq

deriving instance Data LexTokenKind
