{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DerivingStrategies #-}
{-# LANGUAGE OverloadedStrings #-}
{-# LANGUAGE PatternSynonyms #-}
{-# LANGUAGE StrictData #-}
{-# LANGUAGE ViewPatterns #-}

-- |
--
-- Module      : Aihc.Parser.Syntax.Core
-- Description : Abstract Syntax Tree definitions
-- License     : Unlicense
--
-- This internal module defines the Abstract Syntax Tree (AST). It also
-- exports the constructors of the abstract types 'ExtensionSet' and
-- 'SourceSpan'. "Aihc.Parser.Internal.Types" re-exports these constructors
-- for the instance sublibraries. Use "Aihc.Parser.Syntax" in other code.
module Aihc.Parser.Syntax.Core
  ( ArithSeq (..),
    ArrowKind (..),
    ArrAppType (..),
    BangType (..),
    BinderName,
    BuiltinCon (..),
    BinderHead (..),
    CallConv (..),
    CaseAlt (..),
    ClassDecl (..),
    ClassDeclItem (..),
    Cmd (..),
    CompStmt (..),
    FunctionalDependency (..),
    TypeFamilyResultSig (..),
    TypeFamilyInjectivity (..),
    TypeHeadForm (..),
    DataConDecl (..),
    DataDecl (..),
    Decl (..),
    DerivingClause (..),
    DerivingStrategy (..),
    DoFlavor (..),
    DoStmt (..),
    Expr (..),
    Extension (..),
    ExtensionSet (..),
    ExtensionSetting (..),
    ExportSpec (..),
    IEEntityNamespace (..),
    IEBundledNamespace (..),
    IEBundledMember (..),
    FieldDecl (..),
    FixityAssoc (..),
    ForeignDecl (..),
    ForeignDirection (..),
    ForeignEntitySpec (..),
    ForeignSafety (..),
    GadtBody (..),
    GuardQualifier (..),
    GuardedRhs (..),
    ImportDecl (..),
    ImportLevel (..),
    ImportItem (..),
    ImportSpec (..),
    InstanceDecl (..),
    InstanceDeclItem (..),
    InstanceOverlapPragma (..),
    LanguageEdition (..),
    LambdaCaseAlt (..),
    Literal (..),
    Match (..),
    MatchHeadForm (..),
    MultiplicityTag (..),
    Module (..),
    ModuleHead (..),
    ModuleHeaderPragmas (..),
    Name (..),
    NameType (..),
    UnqualifiedName (..),
    InstanceHeadType,
    NewtypeDecl (..),
    OperatorName,
    PatSynArgs (..),
    PatSynDecl (..),
    PatSynDir (..),
    Pattern (..),
    RecordField (..),
    Pragma (..),
    PragmaType (..),
    PragmaUnpackKind (..),
    Role (..),
    RoleAnnotation (..),
    Rhs (..),
    RuleActivation (..),
    RuleBinder (..),
    RuleDecl (..),
    SourceSpan (PackedSourceSpan),
    pattern SourceSpan,
    sourceSpanStartOffset,
    sourceSpanEndOffset,
    StandaloneDerivingDecl (..),
    Type (..),
    TupleFlavor (..),
    TypeSyntaxForm (..),
    FloatBase (..),
    FloatType (..),
    FloatValue (..),
    floatValueToRational,
    negateFloatValue,
    NumericType (..),
    TypeLiteral (..),
    TypePromotion (..),
    ForallVis (..),
    ForallTelescope (..),
    TyVarBSpecificity (..),
    TyVarBVisibility (..),
    TyVarBinder (..),
    TypeSynDecl (..),
    TypeFamilyDecl (..),
    TypeFamilyEq (..),
    DataFamilyDecl (..),
    TypeFamilyInst (..),
    DataFamilyInst (..),
    ValueDecl (..),
    allKnownExtensions,
    applyExtensionSetting,
    applyExtensionSettings,
    applyImpliedExtensions,
    binderHeadForm,
    binderHeadName,
    binderHeadParams,
    effectiveExtensions,
    extensionName,
    memberExtension,
    mkExtensionSet,
    extensionSettingName,
    gadtBodyResultType,
    languageEditionExtensions,
    editionFromExtensionSettings,
    mergeSourceSpans,
    noSourceSpan,
    mkName,
    mkUnqualifiedName,
    nameFromText,
    parseExtensionName,
    parseExtensionSettingName,
    parseLanguageEdition,
    qualifyName,
    renderName,
    renderUnqualifiedName,
    unqualifiedNameFromText,
    moduleName,
    moduleWarningPragma,
    moduleExports,
    instanceHeadName,
    instanceHeadTypes,
    peelArithSeqSourceSpan,
    peelClassDeclItemSourceSpan,
    peelCmdSourceSpan,
    peelCompStmtSourceSpan,
    peelDataConSourceSpan,
    peelDeclSourceSpan,
    peelDoStmtSourceSpan,
    peelExprSourceSpan,
    peelGuardQualifierSourceSpan,
    peelInstanceDeclItemSourceSpan,
    peelPatternSourceSpan,
    peelTypeSourceSpan,
    peelTypeHead,
    peelLiteralSourceSpan,
  )
where

import Data.Bits (clearBit, countLeadingZeros, setBit, shiftL, shiftR, testBit, (.&.), (.|.))
import Data.Char (GeneralCategory (..), generalCategory)
import Data.List qualified as List
import Data.Map qualified as Map
import Data.Ratio (denominator, numerator, (%))
import Data.String (IsString (..))
import Data.Text (Text)
import Data.Text qualified as T
import Data.Word (Word64)

-- | A @LANGUAGE@ pragma name.
-- Examples: @OverloadedStrings@ in @{-# LANGUAGE OverloadedStrings #-}@ and
-- @LambdaCase@ in @{-# LANGUAGE LambdaCase #-}@.
data Extension
  = AllowAmbiguousTypes
  | AlternativeLayoutRule
  | AlternativeLayoutRuleTransitional
  | ApplicativeDo
  | Arrows
  | AutoDeriveTypeable
  | BangPatterns
  | BinaryLiterals
  | BlockArguments
  | CApiFFI
  | ConstrainedClassMethods
  | ConstraintKinds
  | CPP
  | CUSKs
  | DataKinds
  | DatatypeContexts
  | DeepSubsumption
  | DefaultSignatures
  | -- | The erased forms of GHC proposal 378. @ExistentialTypes@ is a second
    -- name of this extension.
    DependentTypes
  | DeriveAnyClass
  | DeriveDataTypeable
  | DeriveFoldable
  | DeriveFunctor
  | DeriveGeneric
  | DeriveLift
  | DeriveTraversable
  | DerivingStrategies
  | DerivingViaExtension
  | DisambiguateRecordFields
  | DoAndIfThenElse
  | DoRec
  | DuplicateRecordFields
  | EmptyCase
  | EmptyDataDecls
  | EmptyDataDeriving
  | ExistentialQuantification
  | ExplicitForAll
  | ExplicitLevelImports
  | ExplicitNamespaces
  | ExtensibleRecords
  | ExtendedDefaultRules
  | ExtendedLiterals
  | FieldSelectors
  | FlexibleContexts
  | FlexibleInstances
  | ForeignFunctionInterface
  | FunctionalDependencies
  | GADTs
  | GADTSyntax
  | Generics
  | GeneralizedNewtypeDeriving
  | GHC2021
  | GHC2024
  | GHCForeignImportPrim
  | Haskell2010
  | Haskell98
  | HereDocuments
  | HexFloatLiterals
  | ImplicitParams
  | ImplicitPrelude
  | ImplicitStagePersistence
  | ImportQualifiedPost
  | ImpredicativeTypes
  | IncoherentInstances
  | InstanceSigs
  | InterruptibleFFI
  | JavaScriptFFI
  | KindSignatures
  | LambdaCase
  | LexicalNegation
  | LiberalTypeSynonyms
  | LinearTypes
  | ListTuplePuns
  | MagicHash
  | MonadComprehensions
  | MonadFailDesugaring
  | MonoLocalBinds
  | MonoPatBinds
  | MonomorphismRestriction
  | MultilineStrings
  | MultiParamTypeClasses
  | MultiWayIf
  | NamedDefaults
  | NamedFieldPuns
  | NamedWildCards
  | NewQualifiedOperators
  | NegativeLiterals
  | NondecreasingIndentation
  | NPlusKPatterns
  | NullaryTypeClasses
  | NumDecimals
  | NumericUnderscores
  | OrPatterns
  | OverlappingInstances
  | OverloadedLabels
  | OverloadedLists
  | OverloadedRecordDot
  | OverloadedRecordUpdate
  | OverloadedStrings
  | PackageImports
  | ParallelArrays
  | ParallelListComp
  | PartialTypeSignatures
  | PatternSignatures
  | PatternGuards
  | PatternSynonyms
  | PolymorphicComponents
  | PolyKinds
  | PostfixOperators
  | QualifiedDo
  | QualifiedStrings
  | QuantifiedConstraints
  | QuasiQuotes
  | Rank2Types
  | RankNTypes
  | RebindableSyntax
  | RecordPuns
  | RecordWildCards
  | RecursiveDo
  | RegularPatterns
  | RelaxedLayout
  | RelaxedPolyRec
  | RestrictedTypeSynonyms
  | RequiredTypeArguments
  | RoleAnnotations
  | SafeImports
  | SafeHaskell
  | ScopedTypeVariables
  | StandaloneDeriving
  | StandaloneKindSignatures
  | StarIsType
  | StaticPointers
  | Strict
  | StrictData
  | TemplateHaskell
  | TemplateHaskellQuotes
  | TraditionalRecordSyntax
  | TransformListComp
  | Trustworthy
  | TupleSections
  | TypeAbstractions
  | TypeApplications
  | TypeData
  | TypeFamilies
  | TypeFamilyDependencies
  | TypeInType
  | TypeOperators
  | TypeSynonymInstances
  | UnboxedSums
  | UnboxedTuples
  | UndecidableInstances
  | UndecidableSuperClasses
  | UnicodeSyntax
  | UnliftedDatatypes
  | UnliftedFFITypes
  | UnliftedNewtypes
  | UnsafeHaskell
  | ViewPatterns
  | XmlSyntax
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

data ExtensionSet = ExtensionSet !Word64 !Word64 !Word64
  deriving stock (Eq, Show)

mkExtensionSet :: [Extension] -> ExtensionSet
mkExtensionSet = List.foldl' (flip insertExtension) emptyExtensionSet

emptyExtensionSet :: ExtensionSet
emptyExtensionSet = ExtensionSet 0 0 0

insertExtension :: Extension -> ExtensionSet -> ExtensionSet
insertExtension ext (ExtensionSet low middle high) =
  case fromEnum ext `quotRem` 64 of
    (0, bit) -> ExtensionSet (setBit low bit) middle high
    (1, bit) -> ExtensionSet low (setBit middle bit) high
    (2, bit) -> ExtensionSet low middle (setBit high bit)
    _ -> error "insertExtension: extension enum exceeds bitset capacity"

deleteExtension :: Extension -> ExtensionSet -> ExtensionSet
deleteExtension ext (ExtensionSet low middle high) =
  case fromEnum ext `quotRem` 64 of
    (0, bit) -> ExtensionSet (clearBit low bit) middle high
    (1, bit) -> ExtensionSet low (clearBit middle bit) high
    (2, bit) -> ExtensionSet low middle (clearBit high bit)
    _ -> error "deleteExtension: extension enum exceeds bitset capacity"

-- | The members of the set, in 'Extension' constructor order.
extensionSetToList :: ExtensionSet -> [Extension]
extensionSetToList = foldrExtensionSet (:) []

-- | A right fold over the members, in 'Extension' constructor order. The
-- function uses the members from the last to the first, and it does not make
-- a list of them.
foldrExtensionSet :: (Extension -> b -> b) -> b -> ExtensionSet -> b
foldrExtensionSet f initial (ExtensionSet low middle high) =
  go 0 low (go 64 middle (go 128 high initial))
  where
    go !base !word !acc
      | word == 0 = acc
      | otherwise =
          let bit = 63 - countLeadingZeros word
              !ext = toEnum (base + bit)
           in go base (clearBit word bit) (f ext acc)
{-# INLINE foldrExtensionSet #-}

memberExtension :: Extension -> ExtensionSet -> Bool
memberExtension ext (ExtensionSet low middle high) =
  case fromEnum ext `quotRem` 64 of
    (0, bit) -> testBit low bit
    (1, bit) -> testBit middle bit
    (2, bit) -> testBit high bit
    _ -> False
{-# INLINE memberExtension #-}

-- | A single @LANGUAGE@ pragma entry.
-- Examples: @EnableExtension LambdaCase@ for @{-# LANGUAGE LambdaCase #-}@ and
-- @DisableExtension ImplicitPrelude@ for @{-# LANGUAGE NoImplicitPrelude #-}@.
data ExtensionSetting
  = -- | @{-# LANGUAGE LambdaCase #-}@
    EnableExtension Extension
  | -- | @{-# LANGUAGE NoImplicitPrelude #-}@
    DisableExtension Extension
  deriving (Eq, Ord, Show, Read)

-- | The Haskell language edition/standard.
-- Each edition implies a set of language extensions.
-- Examples: @{-# LANGUAGE Haskell2010 #-}@ and @{-# LANGUAGE GHC2021 #-}@.
data LanguageEdition
  = Haskell98Edition
  | Haskell2010Edition
  | GHC2021Edition
  | GHC2024Edition
  deriving (Eq, Ord, Show, Read, Enum, Bounded)

-- | Pragmas extracted from a module header.
-- Contains the last language edition pragma (if any) and all extension settings.
-- Example: @{-# LANGUAGE Haskell2010, LambdaCase, NoImplicitPrelude #-}@.
data ModuleHeaderPragmas = ModuleHeaderPragmas
  { headerLanguageEdition :: Maybe LanguageEdition,
    headerExtensionSettings :: [ExtensionSetting]
  }
  deriving (Eq, Show)

allKnownExtensions :: [Extension]
allKnownExtensions = [minBound .. maxBound]

extensionName :: Extension -> Text
extensionName ext =
  case ext of
    DerivingViaExtension -> T.pack "DerivingVia"
    SafeHaskell -> T.pack "Safe"
    UnsafeHaskell -> T.pack "Unsafe"
    _ -> T.pack (show ext)

extensionSettingName :: ExtensionSetting -> Text
extensionSettingName setting =
  case setting of
    EnableExtension ext -> extensionName ext
    DisableExtension ext -> T.pack "No" <> extensionName ext

parseExtensionName :: Text -> Maybe Extension
parseExtensionName raw =
  Map.lookup trimmed extensionMap
  where
    extensionMap :: Map.Map Text Extension
    extensionMap = Map.fromList $ aliases ++ [(T.pack (show ext), ext) | ext <- [minBound .. maxBound]]
    trimmed = T.strip raw
    aliases =
      [ ("Cpp", CPP),
        ("DerivingVia", DerivingViaExtension),
        ("ExistentialTypes", DependentTypes),
        ("GeneralisedNewtypeDeriving", GeneralizedNewtypeDeriving),
        ("Safe", SafeHaskell),
        ("Unsafe", UnsafeHaskell)
      ]

parseExtensionSettingName :: Text -> Maybe ExtensionSetting
parseExtensionSettingName raw =
  case T.stripPrefix (T.pack "No") trimmed of
    Just rest
      | not (T.null rest) ->
          case parseExtensionName rest of
            Just ext -> Just (DisableExtension ext)
            Nothing -> EnableExtension <$> parseExtensionName trimmed
    _ -> EnableExtension <$> parseExtensionName trimmed
  where
    trimmed = T.strip raw

-- | Parse a language edition name (e.g., "Haskell2010", "GHC2021").
parseLanguageEdition :: Text -> Maybe LanguageEdition
parseLanguageEdition raw
  | trimmed == T.pack "Haskell98" = Just Haskell98Edition
  | trimmed == T.pack "Haskell2010" = Just Haskell2010Edition
  | trimmed == T.pack "GHC2021" = Just GHC2021Edition
  | trimmed == T.pack "GHC2024" = Just GHC2024Edition
  | otherwise = Nothing
  where
    trimmed = T.strip raw

editionFromExtensionSettings :: [ExtensionSetting] -> Maybe LanguageEdition
editionFromExtensionSettings = worker Nothing
  where
    worker acc [] = acc
    worker _ (EnableExtension Haskell98 : rest) = worker (Just Haskell98Edition) rest
    worker _ (EnableExtension Haskell2010 : rest) = worker (Just Haskell2010Edition) rest
    worker _ (EnableExtension GHC2021 : rest) = worker (Just GHC2021Edition) rest
    worker _ (EnableExtension GHC2024 : rest) = worker (Just GHC2024Edition) rest
    worker acc (_ : rest) = worker acc rest

-- | Get the set of extensions enabled by a language edition.
-- These lists are derived from GHC's DynFlags.languageExtensions.
-- IMPORTANT: Keep these in sync with GHC. The test suite validates this.
languageEditionExtensions :: LanguageEdition -> [Extension]
languageEditionExtensions edition =
  case edition of
    Haskell98Edition ->
      -- Haskell98 has minimal extensions, mostly implicitly enabled features
      [ CUSKs,
        DeepSubsumption,
        DatatypeContexts,
        FieldSelectors,
        ImplicitPrelude,
        ImplicitStagePersistence,
        ListTuplePuns,
        MonomorphismRestriction,
        NondecreasingIndentation,
        NPlusKPatterns,
        StarIsType,
        TraditionalRecordSyntax
      ]
    Haskell2010Edition ->
      -- Haskell2010 adds a few more extensions over Haskell98
      [ CUSKs,
        DeepSubsumption,
        DatatypeContexts,
        DoAndIfThenElse,
        EmptyDataDecls,
        FieldSelectors,
        ForeignFunctionInterface,
        ImplicitPrelude,
        ImplicitStagePersistence,
        ListTuplePuns,
        MonomorphismRestriction,
        PatternGuards,
        RelaxedPolyRec,
        StarIsType,
        TraditionalRecordSyntax
      ]
    GHC2021Edition ->
      -- GHC2021 enables many modern convenience extensions
      [ BangPatterns,
        BinaryLiterals,
        ConstrainedClassMethods,
        ConstraintKinds,
        DeriveDataTypeable,
        DeriveFoldable,
        DeriveFunctor,
        DeriveGeneric,
        DeriveLift,
        DeriveTraversable,
        DoAndIfThenElse,
        EmptyCase,
        EmptyDataDecls,
        EmptyDataDeriving,
        ExistentialQuantification,
        ExplicitForAll,
        FieldSelectors,
        FlexibleContexts,
        FlexibleInstances,
        ForeignFunctionInterface,
        GADTSyntax,
        GeneralizedNewtypeDeriving,
        HexFloatLiterals,
        ImplicitPrelude,
        ImplicitStagePersistence,
        ImportQualifiedPost,
        InstanceSigs,
        KindSignatures,
        ListTuplePuns,
        MonomorphismRestriction,
        MultiParamTypeClasses,
        NamedFieldPuns,
        NamedWildCards,
        NumericUnderscores,
        PatternGuards,
        PolyKinds,
        PostfixOperators,
        RankNTypes,
        RelaxedPolyRec,
        ScopedTypeVariables,
        StandaloneDeriving,
        StandaloneKindSignatures,
        StarIsType,
        TraditionalRecordSyntax,
        TupleSections,
        TypeApplications,
        TypeOperators,
        TypeSynonymInstances
      ]
    GHC2024Edition ->
      -- GHC2024 adds more extensions on top of GHC2021
      [ BangPatterns,
        BinaryLiterals,
        ConstrainedClassMethods,
        ConstraintKinds,
        DataKinds,
        DeriveDataTypeable,
        DeriveFoldable,
        DeriveFunctor,
        DeriveGeneric,
        DeriveLift,
        DeriveTraversable,
        DerivingStrategies,
        DisambiguateRecordFields,
        DoAndIfThenElse,
        EmptyCase,
        EmptyDataDecls,
        EmptyDataDeriving,
        ExistentialQuantification,
        ExplicitForAll,
        ExplicitNamespaces,
        FieldSelectors,
        FlexibleContexts,
        FlexibleInstances,
        ForeignFunctionInterface,
        GADTs,
        GADTSyntax,
        GeneralizedNewtypeDeriving,
        HexFloatLiterals,
        ImplicitPrelude,
        ImplicitStagePersistence,
        ImportQualifiedPost,
        InstanceSigs,
        KindSignatures,
        LambdaCase,
        ListTuplePuns,
        MonoLocalBinds,
        MonomorphismRestriction,
        MultiParamTypeClasses,
        NamedFieldPuns,
        NamedWildCards,
        NumericUnderscores,
        PatternGuards,
        PolyKinds,
        PostfixOperators,
        RankNTypes,
        RelaxedPolyRec,
        RoleAnnotations,
        ScopedTypeVariables,
        StandaloneDeriving,
        StandaloneKindSignatures,
        StarIsType,
        TraditionalRecordSyntax,
        TupleSections,
        TypeApplications,
        TypeOperators,
        TypeSynonymInstances
      ]

-- FIXME: Verify against GHC's impliedXFlags
impliedExtensions :: [(Extension, [ExtensionSetting])]
impliedExtensions =
  [ ( DependentTypes,
      [ EnableExtension GADTs,
        EnableExtension DataKinds,
        EnableExtension PolyKinds,
        EnableExtension TypeOperators,
        EnableExtension RankNTypes,
        EnableExtension ScopedTypeVariables,
        EnableExtension TypeApplications,
        EnableExtension TypeAbstractions,
        EnableExtension StandaloneKindSignatures,
        EnableExtension EmptyCase,
        EnableExtension RequiredTypeArguments,
        EnableExtension ExplicitNamespaces
      ]
    ),
    (DeriveTraversable, [EnableExtension DeriveFunctor, EnableExtension DeriveFoldable]),
    (DerivingViaExtension, [EnableExtension DerivingStrategies]),
    (DuplicateRecordFields, [EnableExtension DisambiguateRecordFields]),
    (ExistentialQuantification, [EnableExtension ExplicitForAll]),
    (ExplicitLevelImports, [DisableExtension ImplicitStagePersistence]),
    (FlexibleInstances, [EnableExtension TypeSynonymInstances]),
    (FunctionalDependencies, [EnableExtension MultiParamTypeClasses]),
    (GADTs, [EnableExtension GADTSyntax, EnableExtension MonoLocalBinds]),
    (ImpredicativeTypes, [EnableExtension RankNTypes]),
    (IncoherentInstances, [EnableExtension OverlappingInstances]),
    (LiberalTypeSynonyms, [EnableExtension ExplicitForAll]),
    (LinearTypes, [EnableExtension MonoLocalBinds]),
    (MonadComprehensions, [EnableExtension ParallelListComp]),
    (MultiParamTypeClasses, [EnableExtension ConstrainedClassMethods]),
    (PolymorphicComponents, [EnableExtension RankNTypes]),
    (PolyKinds, [EnableExtension KindSignatures]),
    (QuantifiedConstraints, [EnableExtension ExplicitForAll]),
    (Rank2Types, [EnableExtension RankNTypes]),
    (RankNTypes, [EnableExtension ExplicitForAll]),
    (RebindableSyntax, [DisableExtension ImplicitPrelude]),
    (RecordWildCards, [EnableExtension DisambiguateRecordFields]),
    (ScopedTypeVariables, [EnableExtension ExplicitForAll]),
    (StandaloneKindSignatures, [DisableExtension CUSKs]),
    (Strict, [EnableExtension StrictData]),
    (TemplateHaskell, [EnableExtension TemplateHaskellQuotes]),
    (TypeFamilies, [EnableExtension ExplicitNamespaces, EnableExtension KindSignatures, EnableExtension MonoLocalBinds]),
    (TypeAbstractions, [EnableExtension TypeApplications]),
    (TypeFamilyDependencies, [EnableExtension TypeFamilies]),
    (TypeInType, [EnableExtension PolyKinds, EnableExtension DataKinds, EnableExtension KindSignatures]),
    (TypeOperators, [EnableExtension ExplicitNamespaces]),
    (RequiredTypeArguments, [EnableExtension TypeApplications]),
    (UnboxedTuples, [EnableExtension UnboxedSums]),
    (UnliftedDatatypes, [EnableExtension DataKinds, EnableExtension StandaloneKindSignatures])
  ]

applyExtensionSetting :: ExtensionSetting -> [Extension] -> [Extension]
applyExtensionSetting setting extensions =
  case setting of
    EnableExtension ext -> ext : filter (/= ext) extensions
    DisableExtension ext -> filter (/= ext) extensions

-- | 'impliedExtensions' as a map.  The fixpoint below looks up every enabled
-- extension on every iteration, which is too many linear scans of the table.
impliedExtensionMap :: Map.Map Extension [ExtensionSetting]
impliedExtensionMap = Map.fromList impliedExtensions

-- | Close a set of extensions under 'impliedExtensions'.
--
-- The fixpoint runs on the 'ExtensionSet' bitset rather than on the list:
-- enabling or disabling one extension is then a word operation instead of a
-- filter over every extension already enabled, and comparing two rounds is a
-- comparison of three words instead of sorting two lists.  The result is
-- returned in 'Extension' constructor order; only membership is meaningful,
-- and the caller's own list is handed back untouched when it is already
-- closed.
applyImpliedExtensions :: [Extension] -> [Extension]
applyImpliedExtensions extensions
  | closure == initial = extensions
  | otherwise = extensionSetToList closure
  where
    initial = mkExtensionSet extensions
    closure = go initial
    go current =
      let next = foldrExtensionSet applyImplications current current
       in if next == current then current else go next
    applyImplications ext set =
      foldr applySettingToSet set (Map.findWithDefault [] ext impliedExtensionMap)

applySettingToSet :: ExtensionSetting -> ExtensionSet -> ExtensionSet
applySettingToSet (EnableExtension ext) = insertExtension ext
applySettingToSet (DisableExtension ext) = deleteExtension ext

-- | Apply 'LANGUAGE' settings left to right, the order GHC applies them in,
-- so that a later setting overrides an earlier one. Implications are applied
-- immediately after each enable, so a later explicit disable can override an
-- implication instead of having it resurrected by a final implication pass.
effectiveExtensions :: LanguageEdition -> [ExtensionSetting] -> [Extension]
effectiveExtensions edition = applyExtensionSettings (languageEditionExtensions edition)

-- | Apply extension settings left to right to a set of extensions, as GHC
-- does. To enable an extension also applies the implications of that
-- extension, and the implications of each extension that they enable. It
-- does not apply the implications of the other extensions in the set. Thus,
-- with @TypeFamilies@, @NoMonoLocalBinds@, and then @ViewPatterns@,
-- @MonoLocalBinds@ stays off. To disable an extension does not change its
-- implications.
applyExtensionSettings :: [Extension] -> [ExtensionSetting] -> [Extension]
applyExtensionSettings = List.foldl' (flip applyWithImplications)

-- | Apply one extension setting and, for an enable, the implications of the
-- extension that it enables.
applyWithImplications :: ExtensionSetting -> [Extension] -> [Extension]
applyWithImplications setting extensions =
  case setting of
    EnableExtension ext ->
      List.foldl' (flip applyWithImplications) (applyExtensionSetting setting extensions) (Map.findWithDefault [] ext impliedExtensionMap)
    DisableExtension _ -> applyExtensionSetting setting extensions

-- | The part of the input that a piece of syntax comes from, such as the
-- token range for @map@ in @map f xs@.
--
-- A span holds only the start and end byte offsets in the UTF-8 input. It has
-- no lines, columns or file name. "Aihc.Parser.SourceMap" finds these from
-- the span and the input when a program needs them, for example to show an
-- error.
--
-- Syntax that does not come from a source file has the span
-- 'noSourceSpan', or it has no span wrapper constructor such as 'ESourceSpan'.
--
-- The two offsets are in one word, so a constructor with a strict span field
-- holds the span itself and not a pointer to it. This matters because the
-- span is the most frequent item in a syntax tree. The packing is an
-- implementation detail: use the 'SourceSpan' pattern synonym. Each offset
-- must be less than @2^32 - 1@.
newtype SourceSpan
  = -- | Start byte offset in the high half, end byte offset in the low half.
    PackedSourceSpan Word64
  deriving (Eq, Ord)

-- | A span with a start and an end byte offset. The end offset is the offset
-- after the last byte.
pattern SourceSpan :: Int -> Int -> SourceSpan
pattern SourceSpan {sourceSpanStartOffset, sourceSpanEndOffset} <-
  PackedSourceSpan (unpackPositions -> (sourceSpanStartOffset, sourceSpanEndOffset))
  where
    SourceSpan startOffset endOffset = PackedSourceSpan (packPositions startOffset endOffset)

{-# COMPLETE SourceSpan #-}

packPositions :: Int -> Int -> Word64
packPositions high low =
  (fromIntegral high `shiftL` 32) .|. (fromIntegral low .&. 0xffffffff)
{-# INLINE packPositions #-}

unpackPositions :: Word64 -> (Int, Int)
unpackPositions word = (fromIntegral (word `shiftR` 32), fromIntegral (word .&. 0xffffffff))
{-# INLINE unpackPositions #-}

instance Show SourceSpan where
  showsPrec prec span'
    | span' == noSourceSpan = showString "noSourceSpan"
    | SourceSpan start end <- span' =
        showParen (prec > 10) (showString "SourceSpan " . shows start . showChar ' ' . shows end)

-- | The span of syntax that does not come from a source file, for example
-- syntax that a program makes. It is different from each span of an input,
-- also from the empty span at the start of the input.
noSourceSpan :: SourceSpan
noSourceSpan = PackedSourceSpan maxBound

-- | The span from the start of the first span to the end of the second. If
-- one of them is 'noSourceSpan', the result is the other span.
mergeSourceSpans :: SourceSpan -> SourceSpan -> SourceSpan
mergeSourceSpans first'@(PackedSourceSpan start) second'@(PackedSourceSpan end)
  | first' == noSourceSpan = second'
  | second' == noSourceSpan = first'
  | otherwise = PackedSourceSpan ((start .&. 0xffffffff00000000) .|. (end .&. 0xffffffff))
{-# INLINE mergeSourceSpans #-}

-- | A qualified or unqualified name with type information.
--
-- The 'nameQualifier' is the module path (e.g., \"Data.List\"), and
-- 'nameText' is the local name (e.g., \"map\"). For unqualified names,
-- 'nameQualifier' is 'Nothing'. Example: @Data.List.map@.
data Name = Name
  { -- | Module qualifier (e.g., @\"Data.List\"@ for @Data.List.map@)
    nameQualifier :: Maybe Text,
    -- | Whether this is a variable, constructor, or operator
    nameType :: NameType,
    -- | The local name (e.g., @\"map\"@, @\".+.\"@)
    nameText :: Text,
    -- | Source span of this name occurrence.
    nameSourceSpan :: SourceSpan
  }
  deriving (Eq, Show)

-- | An unqualified identifier or operator.
-- Examples: @map@, @Just@, @:+:@.
data UnqualifiedName = UnqualifiedName
  { unqualifiedNameType :: NameType,
    unqualifiedNameText :: Text,
    unqualifiedNameSourceSpan :: SourceSpan
  }
  deriving (Eq, Show)

-- | The syntactic category of a name.
data NameType
  = -- | Variable identifier (e.g., @x@, @map@, @id@)
    NameVarId
  | -- | Constructor identifier (e.g., @Just@, @Maybe@)
    NameConId
  | -- | Variable operator (e.g., @+@, @.&.@)
    NameVarSym
  | -- | Constructor operator (e.g., @:@, @:++@)
    NameConSym
  deriving (Eq, Show, Read, Enum, Bounded)

mkName :: Maybe Text -> NameType -> Text -> Name
mkName qualifier ty txt = Name qualifier ty txt noSourceSpan

qualifyName :: Maybe Text -> UnqualifiedName -> Name
qualifyName qualifier name =
  Name qualifier (unqualifiedNameType name) (unqualifiedNameText name) (unqualifiedNameSourceSpan name)

mkUnqualifiedName :: NameType -> Text -> UnqualifiedName
mkUnqualifiedName ty txt = UnqualifiedName ty txt noSourceSpan

renderName :: Name -> Text
renderName name =
  case nameQualifier name of
    Just qualifier -> qualifier <> "." <> nameText name
    Nothing -> nameText name

renderUnqualifiedName :: UnqualifiedName -> Text
renderUnqualifiedName = unqualifiedNameText

instance IsString Name where
  fromString = nameFromText . T.pack

instance IsString UnqualifiedName where
  fromString = unqualifiedNameFromText . T.pack

nameFromText :: Text -> Name
nameFromText txt =
  let (qualifier, localName) = splitQualifiedIdentifierText txt
   in Name qualifier (inferNameType localName) localName noSourceSpan
  where
    splitQualifiedIdentifierText fullName =
      case T.splitOn "." fullName of
        [] -> (Nothing, fullName)
        [_] -> (Nothing, fullName)
        parts
          | all isModuleSegment (init parts) && isIdentifierSegment (last parts) ->
              (Just (T.intercalate "." (init parts)), last parts)
          | otherwise ->
              (Nothing, fullName)

    isModuleSegment segment =
      case T.uncons segment of
        Just (c, rest) -> isConIdentifierStartChar c && T.all isIdentChar rest
        Nothing -> False

    isIdentifierSegment segment =
      let magicHashes = T.takeWhileEnd (== '#') segment
          baseSegment = T.dropEnd (T.length magicHashes) segment
       in case T.uncons baseSegment of
            Just (c, rest) -> isIdentifierStartChar c && T.all isIdentChar rest
            Nothing -> False

unqualifiedNameFromText :: Text -> UnqualifiedName
unqualifiedNameFromText txt = UnqualifiedName (inferNameType txt) txt noSourceSpan

inferNameType :: Text -> NameType
inferNameType localName
  | isOperatorLikeText localName =
      if T.isPrefixOf ":" localName
        then NameConSym
        else NameVarSym
  | otherwise =
      case T.uncons localName of
        Just (c, _) | isConIdentifierStartChar c -> NameConId
        Just (c, _) | isIdentifierStartChar c -> NameVarId
        _ -> NameConId

isIdentChar :: Char -> Bool
isIdentChar c = isIdentifierStartChar c || isIdentifierContinueChar c || c == '\''

isIdentifierStartChar :: Char -> Bool
isIdentifierStartChar c = c == '_' || generalCategory c == LowercaseLetter || isConIdentifierStartChar c

isConIdentifierStartChar :: Char -> Bool
isConIdentifierStartChar c = generalCategory c `elem` [UppercaseLetter, TitlecaseLetter]

isIdentifierNumberChar :: Char -> Bool
isIdentifierNumberChar c =
  case generalCategory c of
    DecimalNumber -> True
    OtherNumber -> True
    _ -> False

isIdentifierContinueChar :: Char -> Bool
isIdentifierContinueChar c =
  case generalCategory c of
    LetterNumber -> True
    ModifierLetter -> True
    NonSpacingMark -> True
    _ -> isIdentifierNumberChar c

isOperatorLikeText :: Text -> Bool
isOperatorLikeText op =
  not (T.null op) && T.all isOperatorChar op

isOperatorChar :: Char -> Bool
isOperatorChar c = c `elem` (":!#$%&*+./<=>?@\\^|-~" :: String) || isUnicodeOperatorChar c

isUnicodeOperatorChar :: Char -> Bool
isUnicodeOperatorChar c =
  case generalCategory c of
    MathSymbol -> True
    CurrencySymbol -> True
    ModifierSymbol -> True
    OtherSymbol -> True
    ConnectorPunctuation -> c > '\x7f'
    DashPunctuation -> c > '\x7f'
    OtherPunctuation -> c > '\x7f'
    _ -> False

type BinderName = UnqualifiedName

type OperatorName = UnqualifiedName

-- | Strictness field pragmas.
-- Examples: @{-# UNPACK #-}@ and @{-# NOUNPACK #-}@.
data PragmaUnpackKind
  = -- | @{-# UNPACK #-}@
    UnpackPragma
  | -- | @{-# NOUNPACK #-}@
    NoUnpackPragma
  deriving (Eq, Ord, Show, Read)

-- | Parsed pragma payload.
-- Examples include @{-# LANGUAGE LambdaCase #-}@, @{-# WARNING "use g" #-}@,
-- @{-# INLINE [1] f #-}@, and @{-# SCC loop #-}@.
data PragmaType
  = -- | @{-# LANGUAGE LambdaCase, NoImplicitPrelude #-}@
    PragmaLanguage [ExtensionSetting]
  | -- | @{-# OVERLAPPING #-}@ on an instance declaration.
    PragmaInstanceOverlap InstanceOverlapPragma
  | -- | @{-# WARNING "use g" #-}@
    PragmaWarning Text
  | -- | @{-# DEPRECATED "use g" #-}@
    PragmaDeprecated Text
  | -- | @{-# INLINE [1] f #-}@ or @{-# NOINLINE f #-}@.
    PragmaInline Text Text
  | -- | @{-# UNPACK #-}@ or @{-# NOUNPACK #-}@.
    PragmaUnpack PragmaUnpackKind
  | -- | @{-# SOURCE #-}@ or @{-# SOURCE "phase" #-}@.
    PragmaSource Text Text
  | -- | @{-# SCC loop #-}@
    PragmaSCC Text
  | -- | Any pragma preserved as raw text but not otherwise classified.
    PragmaUnknown Text
  deriving (Eq, Ord, Show, Read)

-- | A full pragma, including its original source text.
-- Example: @{-# INLINE map #-}@.
data Pragma = Pragma
  { pragmaType :: PragmaType,
    pragmaRawText :: Text
  }
  deriving (Eq, Ord, Show, Read)

-- | A whole Haskell module.
-- Example: @module M (x) where import Data.List; x = 1@.
--
-- The span and the declarations are lazy, and all other fields are strict.
-- 'Aihc.Parser.parseModule' parses the declarations only when a caller
-- demands one of these two fields. Thus a caller can read the header and the
-- imports quickly.
data Module = Module
  { moduleSourceSpan :: ~SourceSpan,
    moduleHead :: Maybe ModuleHead,
    moduleLanguagePragmas :: [ExtensionSetting],
    moduleImports :: [ImportDecl],
    moduleDecls :: ~[Decl]
  }
  deriving (Eq, Show)

-- | The optional @module ... where@ header.
-- Example: @module M (x, type T) where@.
data ModuleHead = ModuleHead
  { moduleHeadSourceSpan :: SourceSpan,
    moduleHeadName :: Text,
    moduleHeadWarningPragma :: Maybe Pragma,
    moduleHeadExports :: Maybe [ExportSpec]
  }
  deriving (Eq, Show)

moduleName :: Module -> Maybe Text
moduleName modu = moduleHeadName <$> moduleHead modu

moduleWarningPragma :: Module -> Maybe Pragma
moduleWarningPragma modu = moduleHeadWarningPragma =<< moduleHead modu

moduleExports :: Module -> Maybe [ExportSpec]
moduleExports modu = moduleHeadExports =<< moduleHead modu

-- | Optional namespace qualifiers on import or export items.
-- Examples: @type T@, @pattern P@, @data T@.
data IEEntityNamespace
  = -- | @type T@
    IEEntityNamespaceType
  | -- | @pattern P@
    IEEntityNamespacePattern
  | -- | @data T@
    IEEntityNamespaceData
  deriving (Eq, Show)

-- | Namespace qualifiers for bundled members in import and export lists.
-- Examples: @T(type (+))@ and @T(data MkT)@.
data IEBundledNamespace
  = -- | @T(type (+))@
    IEBundledNamespaceType
  | -- | @T(data MkT)@
    IEBundledNamespaceData
  deriving (Eq, Show)

-- | A member bundled with a parent import or export.
-- Example: @Just@ in @Maybe(Just, Nothing)@.
data IEBundledMember = IEBundledMember
  { ieBundledMemberNamespace :: Maybe IEBundledNamespace,
    ieBundledMemberName :: Name
  }
  deriving (Eq, Show)

-- | One item in a module export list.
data ExportSpec
  = -- | @module Data.List@
    ExportModule (Maybe Pragma) Text
  | -- | @map@ or @type T@
    ExportVar (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe@
    ExportAbs (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe(..)@
    ExportAll (Maybe Pragma) (Maybe IEEntityNamespace) Name
  | -- | @Maybe(Just, Nothing)@
    ExportWith (Maybe Pragma) (Maybe IEEntityNamespace) Name [IEBundledMember]
  | -- | @Maybe(Just, .., Nothing)@
    ExportWithAll (Maybe Pragma) (Maybe IEEntityNamespace) Name Int [IEBundledMember]
  | -- | Source span of the whole export item.
    ExportSourceSpan SourceSpan ExportSpec
  deriving (Eq, Show)

-- | A module import declaration.
-- Example: @import qualified Data.Map as Map hiding (lookup)@.
data ImportDecl = ImportDecl
  { importDeclSourceSpan :: SourceSpan,
    importDeclLevel :: Maybe ImportLevel,
    importDeclPackage :: Maybe Text,
    importDeclSourcePragma :: Maybe Pragma,
    importDeclSafe :: Bool,
    importDeclQualified :: Bool,
    importDeclQualifiedPost :: Bool,
    importDeclModule :: Text,
    importDeclAs :: Maybe Text,
    importDeclSpec :: Maybe ImportSpec
  }
  deriving (Eq, Show)

-- | Explicit level imports.
-- Examples: @import quote M@ and @import splice M@.
data ImportLevel
  = -- | @import quote M@
    ImportLevelQuote
  | -- | @import splice M@
    ImportLevelSplice
  deriving (Eq, Show)

-- | An optional import list or hiding list.
-- Examples: @(map, foldr)@ and @hiding (map)@.
data ImportSpec = ImportSpec
  { importSpecSourceSpan :: SourceSpan,
    importSpecHiding :: Bool,
    importSpecItems :: [ImportItem]
  }
  deriving (Eq, Show)

-- | One item in an import list.
data ImportItem
  = -- | @map@ or @type T@
    ImportItemVar (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe@
    ImportItemAbs (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe(..)@
    ImportItemAll (Maybe IEEntityNamespace) UnqualifiedName
  | -- | @Maybe(Just, Nothing)@
    ImportItemWith (Maybe IEEntityNamespace) UnqualifiedName [IEBundledMember]
  | -- | @Maybe(Just, .., Nothing)@
    ImportItemAllWith (Maybe IEEntityNamespace) UnqualifiedName Int [IEBundledMember]
  | -- | Source span of the whole import item.
    ImportSourceSpan SourceSpan ImportItem
  deriving (Eq, Show)

-- | A top-level declaration.
data Decl
  = -- | Source span of the whole declaration.
    DeclSourceSpan SourceSpan Decl
  | -- | @f x = x@ or @x = 1@
    DeclValue ValueDecl
  | -- | @?x = e@ in a @let@ or @where@ group
    DeclImplicitParam Text Expr (Maybe [Decl])
  | -- | @f, g :: Int -> Int@
    DeclTypeSig [BinderName] Type
  | -- | @pattern P x = Just x@
    DeclPatSyn PatSynDecl
  | -- | @pattern P :: a -> Maybe a@
    DeclPatSynSig [BinderName] Type
  | -- | @type T :: Type -> Type@
    DeclStandaloneKindSig BinderName Type
  | -- | @infixr 5 :+:@
    DeclFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | @type role T nominal representational@
    DeclRoleAnnotation RoleAnnotation
  | -- | @type Pair a = (a, a)@
    DeclTypeSyn TypeSynDecl
  | -- | @type data Nat = Z | S Nat@
    DeclTypeData DataDecl
  | -- | @data Maybe a = Nothing | Just a@
    DeclData DataDecl
  | -- | @newtype Identity a = Identity a@
    DeclNewtype NewtypeDecl
  | -- | @class Functor f where fmap :: (a -> b) -> f a -> f b@
    DeclClass ClassDecl
  | -- | @instance Show a => Show [a] where ...@
    DeclInstance InstanceDecl
  | -- | @deriving stock instance Show a => Show (T a)@
    DeclStandaloneDeriving StandaloneDerivingDecl
  | -- | @default (Integer, Double)@
    DeclDefault [Type]
  | -- | @$decl@ or @$(decl)@
    DeclSplice Expr
  | -- | @foreign import ccall "puts" puts :: CString -> IO CInt@
    DeclForeign ForeignDecl
  | -- | @type family F a :: Type@
    DeclTypeFamilyDecl TypeFamilyDecl
  | -- | @data family DF a@
    DeclDataFamilyDecl DataFamilyDecl
  | -- | @type instance F Int = Bool@
    DeclTypeFamilyInst TypeFamilyInst
  | -- | @data instance DF Int = DFInt@
    DeclDataFamilyInst DataFamilyInst
  | -- | A standalone pragma declaration such as @{-# INLINE f #-}@.
    DeclPragma Pragma
  | -- | @{-# RULES "map/map" forall f g xs. map f (map g xs) = map (f . g) xs #-}@
    DeclRules [RuleDecl]
  deriving (Eq, Show)

-- | One rewrite rule of a @RULES@ pragma.
-- Example: @"map/map" [2] forall f g xs. map f (map g xs) = map (f . g) xs@.
data RuleDecl = RuleDecl
  { ruleSourceSpan :: SourceSpan,
    -- | The name in double quotes. It only identifies the rule in reports.
    ruleName :: Text,
    -- | The phase control after the name, such as @[2]@ or @[~2]@.
    ruleActivation :: Maybe RuleActivation,
    -- | The type variables of a leading @forall a b.@ that a second
    -- @forall@ follows. A rule with one @forall@ binds only term variables.
    ruleTypeBinders :: [TyVarBinder],
    -- | The pattern variables bound by @forall@.
    ruleBinders :: [RuleBinder],
    -- | The left-hand side, matched against the program.
    ruleLhs :: Expr,
    -- | The right-hand side, put in place of a match.
    ruleRhs :: Expr
  }
  deriving (Eq, Show)

-- | The phases in which a rule is active.
-- Examples: @[2]@, @[~2]@, and @[~]@.
data RuleActivation
  = -- | @[n]@: active in phase @n@ and later phases.
    RuleActiveAfter Int
  | -- | @[~n]@: active before phase @n@.
    RuleActiveBefore Int
  | -- | @[~]@: never active.
    RuleNeverActive
  deriving (Eq, Show)

-- | One pattern variable of a rule, bound by @forall@.
-- Examples: @xs@ and @(g :: forall b. (a -> b -> b) -> b -> b)@.
data RuleBinder = RuleBinder
  { ruleBinderSourceSpan :: SourceSpan,
    ruleBinderName :: UnqualifiedName,
    ruleBinderType :: Maybe Type
  }
  deriving (Eq, Show)

-- | Peel nested 'DeclSourceSpan' wrappers.
peelDeclSourceSpan :: Decl -> Decl
peelDeclSourceSpan (DeclSourceSpan _ inner) = peelDeclSourceSpan inner
peelDeclSourceSpan d = d

-- | Multiplicity tag on a let/where pattern binding.
-- Corresponds to @x = e@ (no tag), @%1 x = e@ (linear), @%m x = e@ (explicit).
data MultiplicityTag
  = -- | @x = e@
    NoMultiplicityTag
  | -- | @%1 x = e@
    LinearMultiplicityTag
  | -- | @%m x = e@
    ExplicitMultiplicityTag Type
  deriving (Eq, Show)

-- | A value binding.
data ValueDecl
  = -- | @f x y = body@
    FunctionBind BinderName [Match]
  | -- | @pat = body@ or @%1 pat = body@
    PatternBind MultiplicityTag Pattern (Rhs Expr)
  deriving (Eq, Show)

-- | One equation of a function or pattern synonym.
-- Examples: @f x = x@ and @x :+: y = z@.
data Match = Match
  { matchSourceSpan :: SourceSpan,
    matchHeadForm :: MatchHeadForm,
    matchPats :: [Pattern],
    matchRhs :: Rhs Expr
  }
  deriving (Eq, Show)

-- | Whether a binding head is prefix or infix.
-- Examples: @f x@ and @x :+: y@.
data MatchHeadForm
  = -- | @f x@
    MatchHeadPrefix
  | -- | @x :+: y@
    MatchHeadInfix
  deriving (Eq, Show)

-- | Pattern synonym declaration direction.
data PatSynDir
  = -- | @pattern P x <- pat@
    PatSynUnidirectional
  | -- | @pattern P x = pat@
    PatSynBidirectional
  | -- | @pattern P x <- pat where P x = expr@
    PatSynExplicitBidirectional [Match]
  deriving (Eq, Show)

-- | Pattern synonym argument form.
data PatSynArgs
  = -- | @pattern Name arg1 arg2 ...@
    PatSynPrefixArgs [Text]
  | -- | @pattern arg1 \`Name\` arg2@ or @pattern arg1 :+: arg2@
    PatSynInfixArgs Text Text
  | -- | @pattern Name {field1, field2}@
    PatSynRecordArgs [Text]
  deriving (Eq, Show)

-- | Pattern synonym declaration.
-- Example: @pattern JustOne x = Just [x]@.
data PatSynDecl = PatSynDecl
  { patSynDeclName :: UnqualifiedName,
    patSynDeclArgs :: PatSynArgs,
    patSynDeclPat :: Pattern,
    patSynDeclDir :: PatSynDir
  }
  deriving (Eq, Show)

-- | The right-hand side of a binding, case alternative, or lambda case.
data Rhs body
  = -- | @= body@ with an optional @where@ clause.
    UnguardedRhs SourceSpan body (Maybe [Decl])
  | -- | Guarded equations such as @| x > 0 = body@.
    GuardedRhss SourceSpan [GuardedRhs body] (Maybe [Decl])
  deriving (Eq, Show)

-- | One guarded branch.
-- Example: @| x > 0 = x@.
data GuardedRhs body = GuardedRhs
  { guardedRhsSourceSpan :: SourceSpan,
    guardedRhsGuards :: [GuardQualifier],
    guardedRhsBody :: body
  }
  deriving (Eq, Show)

-- | A single qualifier inside a guarded right-hand side.
data GuardQualifier
  = -- | Source span of the whole guard qualifier.
    GuardSourceSpan SourceSpan GuardQualifier
  | -- | @x > 0@
    GuardExpr Expr
  | -- | @Just y <- mx@
    GuardPat Pattern Expr
  | -- | @let y = f x@
    GuardLet [Decl]
  deriving (Eq, Show)

peelGuardQualifierSourceSpan :: GuardQualifier -> GuardQualifier
peelGuardQualifierSourceSpan (GuardSourceSpan _ inner) = peelGuardQualifierSourceSpan inner
peelGuardQualifierSourceSpan q = q

-- | A literal token.
data Literal
  = -- | Source span of the whole literal.
    LitSourceSpan SourceSpan Literal
  | -- | @1@, @1#@, @1#Word8@
    LitInt Integer NumericType Text
  | -- | @1.0@, @1.0#@, @1.0##@
    LitFloat FloatValue FloatType Text
  | -- | @'x'@
    LitChar Char Text
  | -- | @'x'#@
    LitCharHash Char Text
  | -- | @"hello"@
    LitString Text Text
  | -- | @"hello"#@
    LitStringHash Text Text
  deriving (Eq, Show)

peelLiteralSourceSpan :: Literal -> Literal
peelLiteralSourceSpan (LitSourceSpan _ inner) = peelLiteralSourceSpan inner
peelLiteralSourceSpan lit = lit

-- | Whether tuple syntax is boxed or unboxed.
-- Examples: @(a, b)@ and @(# a, b #)@.
data TupleFlavor
  = -- | @(a, b)@
    Boxed
  | -- | @(# a, b #)@
    Unboxed
  deriving (Eq, Show)

-- | One record field occurrence.
-- Examples: @x = 1@ in @T { x = 1 }@ and @x@ in @T { x }@.
data RecordField a = RecordField
  { recordFieldName :: Name,
    recordFieldValue :: a,
    recordFieldPun :: Bool
  }
  deriving (Eq, Show)

-- | A pattern.
data Pattern
  = -- | Source span of the whole pattern.
    PSourceSpan SourceSpan Pattern
  | -- | @x@
    PVar UnqualifiedName
  | -- | @\@a@ in a required type argument pattern.
    PTypeBinder TyVarBinder
  | -- | @type T@ in a term-level pattern position.
    PTypeSyntax TypeSyntaxForm Type
  | -- | @_@
    PWildcard
  | -- | @1@ or @'x'@
    PLit Literal
  | -- | @[p| body |]@
    PQuasiQuote Text Text
  | -- | @(p1, p2)@ or @(# p1, p2 #)@
    PTuple TupleFlavor [Pattern]
  | -- | @(# | p | #)@
    PUnboxedSum Int Int Pattern
  | -- | @[p1, p2]@
    PList [Pattern]
  | -- | @Just x@ or @Proxy \@Type@
    PCon Name [Type] [Pattern]
  | -- | @(,) x y@ or @(#,#) x y@: a built-in constructor applied to
    -- invisible type arguments and patterns.
    PBuiltinCon BuiltinCon [Type] [Pattern]
  | -- | @x :+: y@
    PInfix Pattern Name Pattern
  | -- | @(view -> pat)@
    PView Expr Pattern
  | -- | @p1; p2@, an or-pattern.  It needs the @OrPatterns@ extension.
    -- The list has two or more alternatives.  In a case alternative, the
    -- or-pattern can be without parentheses.  In all other positions, there
    -- is a 'PParen' around it.
    POr [Pattern]
  | -- | @name\@pat@
    PAs UnqualifiedName Pattern
  | -- | @!pat@
    PStrict Pattern
  | -- | @~pat@
    PIrrefutable Pattern
  | -- | @-1@
    PNegLit Literal
  | -- | @n+1@, an n+k pattern.  It needs the @NPlusKPatterns@ extension.
    -- The literal is always a non-negative integer literal.
    PNPlusK UnqualifiedName Literal
  | -- | @(pat)@
    PParen Pattern
  | -- | @T { x = p, y, .. }@
    PRecord Name [RecordField Pattern] Bool -- Bool: wildcard present
  | -- | @(pat :: ty)@
    PTypeSig Pattern Type
  | -- | @$pat@ or @$(pat)@
    PSplice Expr
  -- \$pat or $(pat) (TH pattern splice)
  deriving (Eq, Show)

-- | Peel nested 'PSourceSpan' wrappers.
peelPatternSourceSpan :: Pattern -> Pattern
peelPatternSourceSpan (PSourceSpan _ inner) = peelPatternSourceSpan inner
peelPatternSourceSpan p = p

-- | How type syntax appears in a term or pattern position.
-- Examples: @type T@ and @f (type T)@.
data TypeSyntaxForm
  = -- | The explicit @type@ namespace, as in @type T@.
    TypeSyntaxExplicitNamespace
  | -- | Type syntax embedded in term syntax, as in @f (type T)@.
    TypeSyntaxInTerm
  deriving (Eq, Show)

-- | Whether a @forall@ telescope is invisible or visible.
-- Examples: @forall a. ...@ and @forall a -> ...@.
data ForallVis
  = -- | @forall a. ...@
    ForallInvisible
  | -- | @forall a -> ...@
    ForallVisible
  deriving (Eq, Show)

-- | The binders introduced by a @forall@.
-- Example: @forall a b. a -> b -> a@.
data ForallTelescope = ForallTelescope
  { forallTelescopeVisibility :: ForallVis,
    forallTelescopeBinders :: [TyVarBinder]
  }
  deriving (Eq, Show)

-- | The kind of a function arrow.
-- @ArrowUnrestricted@ is the ordinary @->@.
-- @ArrowLinear@ is @%1 ->@ (or its Unicode equivalent @⊸@).
-- @ArrowExplicit ty@ is @%m ->@ for an arbitrary multiplicity type @m@.
data ArrowKind
  = ArrowUnrestricted
  | ArrowLinear
  | ArrowExplicit Type
  deriving (Eq, Show)

-- | A type.
data Type
  = -- | Source span of the whole type.
    TSourceSpan SourceSpan Type
  | -- | @a@
    TVar UnqualifiedName
  | -- | @Maybe@ or @'Just@
    TCon Name TypePromotion
  | -- | @(,)@, @(# , #)@, @(->)@, @[]@, @(:)@, or a promoted form such as @'[]@
    TBuiltinCon BuiltinCon TypePromotion
  | -- | @(?x :: Int) => Int@
    TImplicitParam Text Type
  | -- | @1@, @"x"@, or @'c'@ at the type level.
    TTypeLit TypeLiteral
  | -- | @*@ as written source syntax.
    TStar Text
  | -- | @[t| body |]@
    TQuasiQuote Text Text
  | -- | @forall a. ty@
    TForall ForallTelescope Type
  | -- | @exists a. ty@, the erased existential of the extension
    -- @DependentTypes@.
    TExists [TyVarBinder] Type
  | -- | @Maybe a@
    TApp Type Type
  | -- | @Proxy \@Type@
    TTypeApp Type Type
  | -- | @a :+: b@
    TInfix Type Name TypePromotion Type
  | -- | @a -> b@, @a %1 -> b@, or @a %m -> b@
    TFun ArrowKind Type Type
  | -- | @(a, b)@, @'(a, b)@, or @(# a, b #)@
    TTuple TupleFlavor TypePromotion [Type]
  | -- | @(# a | b #)@
    TUnboxedSum [Type]
  | -- | @[a]@ or @'[a, b]@
    TList TypePromotion [Type]
  | -- | @(ty)@
    TParen Type
  | -- | @(a :: Type)@
    TKindSig Type Type
  | -- | @(Show a, Eq a) => a -> String@
    TContext [Type] Type
  | -- | @$typ@ or @$(typ)@
    TSplice Expr
  | -- \$typ or $(typ) (TH type splice)
    -- \_ (wildcard type, used in type family instance patterns)
    TWildcard
  deriving (Eq, Show)

-- | A constructor that the grammar builds in.
--
-- These constructors have dedicated surface syntax and no name that a scope
-- can bind, so they get their own representation instead of a 'Name'.
-- Examples: @(,)@, @(# , #)@, @(->)@, @[]@, and @(:)@.
--
-- The same type serves the type namespace ('TBuiltinCon') and the pattern
-- namespace ('PBuiltinCon').  Patterns use 'BuiltinTuple' only; the other
-- constructors have ordinary pattern syntax (@[]@, @(:)@) or no term-level
-- form at all (@(->)@).
data BuiltinCon
  = -- | An @n@-tuple constructor such as @(,)@, @(,,)@, or @(# , #)@.
    -- The 'Int' is the arity, which is the number of commas plus one.
    BuiltinTuple TupleFlavor Int
  | -- | @(->)@
    BuiltinArrow
  | -- | @[]@
    BuiltinList
  | -- | @(:)@
    BuiltinCons
  deriving (Eq, Show)

-- | Peel nested 'TSourceSpan' wrappers.
peelTypeSourceSpan :: Type -> Type
peelTypeSourceSpan (TSourceSpan _ inner) = peelTypeSourceSpan inner
peelTypeSourceSpan t = t

-- | Peel 'TSourceSpan' then 'TParen' (used when matching on type shape under
-- source span wrappers and explicit parentheses).
peelTypeHead :: Type -> Type
peelTypeHead (TSourceSpan _ inner) = peelTypeHead inner
peelTypeHead (TParen inner) = peelTypeHead inner
peelTypeHead ty = ty

-- | A type-level literal.
-- Examples: @1@, @"name"@, and @'x'@ in types.
data TypeLiteral
  = -- | @1@
    TypeLitInteger Integer Text
  | -- | @"name"@
    TypeLitSymbol Text Text
  | -- | @'x'@
    TypeLitChar Char Text
  deriving (Eq, Show)

-- | Numeric type suffix for integer literals.
-- Corresponds to the ExtendedLiterals extension (GHC 9.8+).
-- Examples: @1@ -> TInteger, @1#@ -> TIntHash, @1#Word8@ -> TWord8Hash
data NumericType
  = TInteger
  | TIntHash
  | TWordHash
  | TInt8Hash
  | TInt16Hash
  | TInt32Hash
  | TInt64Hash
  | TWord8Hash
  | TWord16Hash
  | TWord32Hash
  | TWord64Hash
  deriving (Eq, Ord, Show, Read)

-- | Float type suffix for fractional literals.
-- Examples: @1.0@, @1.0#@, @1.0##@.
data FloatType
  = TFractional
  | TFloatHash
  | TDoubleHash
  deriving (Eq, Ord, Show, Read)

-- | The base of the exponent of a float literal.
data FloatBase
  = -- | A hexadecimal float, such as @0x1.8p3@.
    FloatBase2
  | -- | A decimal float, such as @1.5e3@.
    FloatBase10
  deriving (Eq, Ord, Show, Read)

-- | The value of a float literal.
--
-- 'FloatValue' has a significand, an exponent, and the base of the exponent.
-- The number is the significand multiplied by the base to the power of the
-- exponent. The parsers make only this constructor.
-- Examples: @1.5e3@ is @FloatValue 15 2 FloatBase10@, and @0x1.8p3@ is
-- @FloatValue 24 (-1) FloatBase2@.
--
-- 'FloatRational' has the exact number. It is for a literal that does not come
-- from source text. For example, a Template Haskell splice can make the
-- literal @RationalL (1 % 3)@, and no 'FloatValue' is equal to 1/3.
--
-- A 'FloatValue' does not contain the computed power. Thus a short literal
-- with a very large exponent, such as @1e-99999999999@, uses little time and
-- memory.
-- Use 'floatValueToRational' to compute the number.
--
-- Two values are equal if they are the same number. For example, @1.0@,
-- @1.00@, @10e-1@, @0x1p0@, and @FloatRational 1@ are equal. The comparison
-- does not compute the power. The 'Ord' instance agrees with this equality,
-- but its order is not the order of the numbers.
data FloatValue
  = -- | The significand, the exponent, and the base of the exponent.
    FloatValue Integer Integer FloatBase
  | -- | The exact number.
    FloatRational Rational
  deriving (Show, Read)

instance Eq FloatValue where
  FloatValue mantissaX expoX baseX == FloatValue mantissaY expoY baseY
    | baseX == baseY && expoX == expoY = mantissaX == mantissaY
  FloatRational x == FloatRational y = x == y
  x == y = floatNormalForm x == floatNormalForm y

instance Ord FloatValue where
  compare x y = compare (floatNormalForm x) (floatNormalForm y)

-- | The exact number. The size of the result increases with the exponent.
-- Thus a very large exponent can use all the time and the memory. If the
-- input is not trusted, examine the exponent first.
floatValueToRational :: FloatValue -> Rational
floatValueToRational (FloatRational number) = number
floatValueToRational (FloatValue mantissa expo base)
  | mantissa == 0 = 0
  | otherwise = fromInteger mantissa * (baseNumber ^^ expo)
  where
    baseNumber =
      case base of
        FloatBase2 -> 2
        FloatBase10 -> 10

-- | Change the sign of the number.
negateFloatValue :: FloatValue -> FloatValue
negateFloatValue (FloatValue mantissa expo base) = FloatValue (negate mantissa) expo base
negateFloatValue (FloatRational number) = FloatRational (negate number)

-- | The exponent of 2, the exponent of 5, and the remaining factor, which
-- keeps the sign. The numerator and the denominator of the factor do not have
-- the factors 2 and 5. Each number has only one such form.
floatNormalForm :: FloatValue -> (Integer, Integer, Rational)
floatNormalForm (FloatRational number)
  | number == 0 = (0, 0, 0)
  | otherwise = (twosN - twosD, fivesN - fivesD, restN % restD)
  where
    (twosN, fivesN, restN) = removeTwosAndFives (numerator number)
    (twosD, fivesD, restD) = removeTwosAndFives (denominator number)
floatNormalForm (FloatValue mantissa expo base)
  | mantissa == 0 = (0, 0, 0)
  | otherwise = (twos + expo, fives + fiveExpo, fromInteger rest)
  where
    (twos, fives, rest) = removeTwosAndFives mantissa
    fiveExpo =
      case base of
        FloatBase2 -> 0
        FloatBase10 -> expo

-- | The count of the factors 2, the count of the factors 5, and the remaining
-- number. The number must not be zero.
removeTwosAndFives :: Integer -> (Integer, Integer, Integer)
removeTwosAndFives n = (twos, fives, rest)
  where
    (twos, odd') = removeFactor 2 n
    (fives, rest) = removeFactor 5 odd'

-- | Divide a number by a factor as many times as possible. The number must
-- not be zero. The result is the count of the divisions and the remaining
-- number. The function squares the factor at each level, thus the count of
-- the divisions that it does is logarithmic.
removeFactor :: Integer -> Integer -> (Integer, Integer)
removeFactor factor n =
  case n `quotRem` factor of
    (q, 0) ->
      let (count, rest) = removeFactor (factor * factor) q
       in case rest `quotRem` factor of
            (q', 0) -> (2 * count + 2, q')
            _ -> (2 * count + 1, rest)
    _ -> (0, n)

-- | Whether list, tuple, and constructor syntax is promoted with a leading quote.
-- Examples: @Maybe@ versus @'Just@, @[a]@ versus @'[a]@.
data TypePromotion
  = -- | Ordinary type syntax such as @Maybe@ or @[a]@.
    Unpromoted
  | -- | Promoted syntax such as @'Just@ or @'[a]@.
    Promoted
  deriving (Eq, Show)

-- | Whether a type-variable binder was written as inferred or specified.
-- Examples: @{a}@ versus @a@.
data TyVarBSpecificity
  = -- | @{a}@ or @{a :: k}@
    TyVarBInferred
  | -- | @a@ or @(a :: k)@
    TyVarBSpecified
  deriving (Eq, Show)

-- | Whether a type-variable binder is visible or invisible.
-- Examples: @a@ versus @@a@.
data TyVarBVisibility
  = -- | @a@
    TyVarBVisible
  | -- | @@a@
    TyVarBInvisible
  deriving (Eq, Show)

-- | One type-variable binder.
-- Examples: @a@, @(a :: Type)@, @{a}@, and @@k@.
data TyVarBinder = TyVarBinder
  { tyVarBinderSourceSpan :: SourceSpan,
    tyVarBinderName :: Text,
    -- | Optional kind annotation. Examples: @(a :: Type)@ and @{a :: Type}@.
    tyVarBinderKind :: Maybe Type,
    -- | Whether the binder was written as specified (@a@, @(a :: k)@)
    -- or inferred (@{a}@, @{a :: k}@).
    tyVarBinderSpecificity :: TyVarBSpecificity,
    -- | Whether the binder was written visibly (@a@) or invisibly (@@a@).
    tyVarBinderVisibility :: TyVarBVisibility
  }
  deriving (Eq, Show)

-- | Whether a type or binder head is prefix or infix.
-- Examples: @T a@ versus @a :+: b@.
data TypeHeadForm
  = -- | @T a@
    TypeHeadPrefix
  | -- | @a :+: b@
    TypeHeadInfix
  deriving (Eq, Show)

-- | The head of a declaration that binds a type constructor or class.
data BinderHead name
  = -- | @T a b@
    PrefixBinderHead name [TyVarBinder]
  | -- | @a :+: b@
    InfixBinderHead TyVarBinder name TyVarBinder [TyVarBinder]
  deriving (Eq, Show)

binderHeadForm :: BinderHead name -> TypeHeadForm
binderHeadForm head' =
  case head' of
    PrefixBinderHead {} -> TypeHeadPrefix
    InfixBinderHead {} -> TypeHeadInfix

binderHeadName :: BinderHead name -> name
binderHeadName head' =
  case head' of
    PrefixBinderHead name _ -> name
    InfixBinderHead _ name _ _ -> name

binderHeadParams :: BinderHead name -> [TyVarBinder]
binderHeadParams head' =
  case head' of
    PrefixBinderHead _ params -> params
    InfixBinderHead lhs _ rhs tailParams -> lhs : rhs : tailParams

-- | Instance heads are stored as ordinary types.  Parenthesisation is
-- captured naturally via 'TParen' nodes, so a separate 'Bool' flag is
-- unnecessary.  The class name and type arguments can be extracted from
-- the spine when needed (see 'instanceHeadName', 'instanceHeadTypes').
type InstanceHeadType = Type

-- | Extract the class name from an instance head type by walking the
-- application spine down to the leftmost atom, peeling through 'TParen'
-- and 'TSourceSpan' nodes.
--
-- >>> fmap renderName $ instanceHeadName (TApp (TCon "C" Unpromoted) (TVar "a"))
-- Just "C"
-- >>> fmap renderName $ instanceHeadName (TInfix (TVar "a") ":=>" Unpromoted (TVar "b"))
-- Just ":=>"
instanceHeadName :: Type -> Maybe Name
instanceHeadName = go
  where
    go (TSourceSpan _ t) = go t
    go (TApp f _) = go f
    go (TTypeApp f _) = go f
    go (TParen t) = go t
    go (TCon name _) = Just name
    go (TInfix _ name _ _) = Just name
    go _ = Nothing

-- | Extract the type arguments from an instance head type.
--
-- For prefix application spines like @TApp (TApp (TCon C) a) b@, returns
-- @[a, b]@.  For infix heads like @TInfix a op b@, returns @[a, b]@.
instanceHeadTypes :: Type -> [Type]
instanceHeadTypes = go []
  where
    go acc (TSourceSpan _ t) = go acc t
    go acc (TApp f arg) = go (arg : acc) f
    go acc (TTypeApp f _) = go acc f
    go acc (TParen t) = go acc t
    go _ (TInfix lhs _ _ rhs) = [lhs, rhs]
    go acc _ = acc

-- | Roles used in @type role@ annotations.
-- Examples: @nominal@, @representational@, @phantom@, and @_@.
data Role
  = -- | @nominal@
    RoleNominal
  | -- | @representational@
    RoleRepresentational
  | -- | @phantom@
    RolePhantom
  | -- | @_@
    RoleInfer
  deriving (Eq, Show)

-- | A @type role@ declaration.
-- Example: @type role T nominal representational@.
data RoleAnnotation = RoleAnnotation
  { roleAnnotationName :: UnqualifiedName,
    roleAnnotationRoles :: [Role]
  }
  deriving (Eq, Show)

-- | A @type@ synonym declaration.
-- Example: @type Pair a = (a, a)@.
data TypeSynDecl = TypeSynDecl
  { typeSynHead :: BinderHead UnqualifiedName,
    typeSynBody :: Type
  }
  deriving (Eq, Show)

-- | Open or closed type synonym family declaration.
-- Used for top-level @type family F a@ and associated @type F a :: Kind@ in class bodies.
-- Examples: @type family F a :: Type@ and
-- @type family F a where F Int = Bool@.
data TypeFamilyDecl = TypeFamilyDecl
  { typeFamilyDeclHeadForm :: TypeHeadForm,
    typeFamilyDeclExplicitFamilyKeyword :: Bool,
    -- | Family head type. For simple families like @type family F a@, this is @TCon "F"@.
    -- For infix families like @type family l `And` r@, this is the full infix type.
    typeFamilyDeclHead :: Type,
    typeFamilyDeclParams :: [TyVarBinder],
    -- | Optional result signature, either an unnamed kind annotation (@:: Kind@)
    -- or a named result variable with injectivity annotation (@= r | r -> a@).
    typeFamilyDeclResultSig :: Maybe TypeFamilyResultSig,
    -- | @Nothing@ = open family; @Just eqs@ = closed family with equations
    typeFamilyDeclEquations :: Maybe [TypeFamilyEq]
  }
  deriving (Eq, Show)

-- | The result signature on a type family head.
data TypeFamilyResultSig
  = -- | @type family F a :: Type@
    TypeFamilyKindSig Type
  | -- | @type family F a = r@
    TypeFamilyTyVarSig TyVarBinder
  | -- | @type family F a = r | r -> a@
    TypeFamilyInjectiveSig TyVarBinder TypeFamilyInjectivity
  deriving (Eq, Show)

-- | The injectivity annotation in a type family result signature.
-- Example: @r -> a b@ in @type family F a b = r | r -> a b@.
data TypeFamilyInjectivity = TypeFamilyInjectivity
  { typeFamilyInjectivitySourceSpan :: SourceSpan,
    typeFamilyInjectivityResult :: Text,
    typeFamilyInjectivityDetermined :: [Text]
  }
  deriving (Eq, Show)

-- | One equation in a closed type family: @[forall binders.] LhsType = RhsType@
-- Example: @forall a. F [a] = Maybe a@.
data TypeFamilyEq = TypeFamilyEq
  { typeFamilyEqSourceSpan :: SourceSpan,
    typeFamilyEqForall :: [TyVarBinder],
    typeFamilyEqHeadForm :: TypeHeadForm,
    typeFamilyEqLhs :: Type,
    typeFamilyEqRhs :: Type
  }
  deriving (Eq, Show)

-- | Data family declaration (standalone or associated in a class body).
-- Example: @data family DF a :: Type@.
data DataFamilyDecl = DataFamilyDecl
  { dataFamilyDeclHead :: BinderHead UnqualifiedName,
    -- | Optional result kind annotation (@:: Kind@)
    dataFamilyDeclKind :: Maybe Type
  }
  deriving (Eq, Show)

-- | Type family instance: @type [instance] [forall binders.] LhsType = RhsType@
-- Example: @type instance F Int = Bool@.
data TypeFamilyInst = TypeFamilyInst
  { typeFamilyInstForall :: [TyVarBinder],
    typeFamilyInstHeadForm :: TypeHeadForm,
    typeFamilyInstLhs :: Type,
    typeFamilyInstRhs :: Type
  }
  deriving (Eq, Show)

-- | Data or newtype family instance (standalone or in an instance body).
-- Examples: @data instance DF Int = DFInt@ and
-- @newtype instance DF Bool = DFBool Bool@.
data DataFamilyInst = DataFamilyInst
  { -- | @True@ when declared with @newtype instance@
    dataFamilyInstIsNewtype :: Bool,
    dataFamilyInstForall :: [TyVarBinder],
    -- | The LHS type-application pattern (e.g. @GMap (Either a b) v@)
    dataFamilyInstHead :: Type,
    -- | Optional inline result kind annotation (@:: Kind@) before @=@ or @where@
    dataFamilyInstKind :: Maybe Type,
    dataFamilyInstConstructors :: [DataConDecl],
    dataFamilyInstDeriving :: [DerivingClause]
  }
  deriving (Eq, Show)

-- | A @data@ or @type data@ declaration body.
-- Examples: @data Maybe a = Nothing | Just a@ and @type data Nat = Z | S Nat@.
data DataDecl = DataDecl
  { dataDeclCTypePragma :: Maybe Pragma,
    dataDeclHead :: BinderHead UnqualifiedName,
    dataDeclContext :: [Type],
    -- | Optional inline kind annotation (@:: Kind@) before @=@ or @where@
    dataDeclKind :: Maybe Type,
    dataDeclConstructors :: [DataConDecl],
    dataDeclDeriving :: [DerivingClause]
  }
  deriving (Eq, Show)

-- | A @newtype@ declaration.
-- Example: @newtype Identity a = Identity a@.
data NewtypeDecl = NewtypeDecl
  { newtypeDeclCTypePragma :: Maybe Pragma,
    newtypeDeclHead :: BinderHead UnqualifiedName,
    newtypeDeclContext :: [Type],
    -- | Optional inline kind annotation (@:: Kind@) before @=@ or @where@
    newtypeDeclKind :: Maybe Type,
    newtypeDeclConstructor :: Maybe DataConDecl,
    newtypeDeclDeriving :: [DerivingClause]
  }
  deriving (Eq, Show)

-- | A data constructor declaration.
data DataConDecl
  = -- | Source span of the whole constructor declaration.
    DataConSourceSpan SourceSpan DataConDecl
  | -- | @Just a@
    PrefixCon [TyVarBinder] [Type] UnqualifiedName [BangType]
  | -- | @a :+: b@
    InfixCon [TyVarBinder] [Type] BangType UnqualifiedName BangType
  | -- | @MkT { x :: Int, y :: Bool }@
    RecordCon [TyVarBinder] [Type] UnqualifiedName [FieldDecl]
  | -- | GADT-style constructor: @Con :: forall a. Ctx => Type@
    -- The list of names supports multiple constructors: @T1, T2 :: Type@
    GadtCon [ForallTelescope] [Type] [UnqualifiedName] GadtBody
  | -- | Tuple-style constructor: @()@, @(a,b)@, @(# #)@, @(# a,b #)@
    TupleCon [TyVarBinder] [Type] TupleFlavor [BangType]
  | -- | Unboxed sum constructor: @(# a | #)@, @(# | b #)@
    -- Fields: forall vars, context, position (1-based), total arity, field type
    UnboxedSumCon [TyVarBinder] [Type] Int Int BangType
  | -- | List constructor: @[]@
    ListCon [TyVarBinder] [Type]
  deriving (Eq, Show)

-- | Strip nested 'DataConSourceSpan' wrappers.
peelDataConSourceSpan :: DataConDecl -> DataConDecl
peelDataConSourceSpan (DataConSourceSpan _ inner) = peelDataConSourceSpan inner
peelDataConSourceSpan d = d

-- | Body of a GADT constructor after the @::@ and optional forall/context
-- Examples: @MkT :: a -> T a@ and @MkT :: { field :: a } -> T a@.
data GadtBody
  = -- | Prefix body: each argument is paired with its outgoing arrow kind.
    -- E.g. @a -> b %1 -> T a@ gives @[(a, ArrowUnrestricted), (b, ArrowLinear)]@ with result @T a@.
    GadtPrefixBody [(BangType, ArrowKind)] Type
  | -- | Record body: @{ field :: Type } -> T a@
    GadtRecordBody [FieldDecl] Type
  deriving (Eq, Show)

-- | Get the result type from a GADT body
gadtBodyResultType :: GadtBody -> Type
gadtBodyResultType body =
  case body of
    GadtPrefixBody _ ty -> ty
    GadtRecordBody _ ty -> ty

-- | A field or constructor argument type with strictness/laziness markers.
-- Examples: @a@, @!a@, @~a@, and @{-# UNPACK #-} !Int@.
data BangType = BangType
  { bangSourceSpan :: SourceSpan,
    bangPragmas :: [Pragma],
    bangStrict :: Bool,
    bangLazy :: Bool,
    bangType :: Type
  }
  deriving (Eq, Show)

-- | A record field declaration.
-- Example: @x, y :: Int@ in @data T = MkT { x, y :: Int }@.
data FieldDecl = FieldDecl
  { fieldSourceSpan :: SourceSpan,
    fieldNames :: [UnqualifiedName],
    -- | Optional multiplicity annotation, e.g. @x %'Many :: a@.
    fieldMultiplicity :: Maybe Type,
    fieldType :: BangType
  }
  deriving (Eq, Show)

-- | One @deriving@ clause.
-- Examples: @deriving Show@ and @deriving stock (Eq, Ord)@.
data DerivingClause = DerivingClause
  { derivingStrategy :: Maybe DerivingStrategy,
    derivingClasses :: Either Name [Type]
  }
  deriving (Eq, Show)

-- | An explicit deriving strategy.
data DerivingStrategy
  = -- | @deriving stock Show@
    DerivingStock
  | -- | @deriving newtype Num@
    DerivingNewtype
  | -- | @deriving anyclass C@
    DerivingAnyclass
  | -- | @deriving via Wrapper T@
    DerivingVia Type
  deriving (Eq, Show)

-- | A standalone deriving declaration.
-- Example: @deriving stock instance Show a => Show (T a)@.
data StandaloneDerivingDecl = StandaloneDerivingDecl
  { standaloneDerivingStrategy :: Maybe DerivingStrategy,
    standaloneDerivingPragmas :: [Pragma],
    standaloneDerivingWarning :: Maybe Pragma,
    standaloneDerivingForall :: [TyVarBinder],
    standaloneDerivingContext :: [Type],
    standaloneDerivingHead :: InstanceHeadType
  }
  deriving (Eq, Show)

-- | A class declaration.
-- Example: @class (Eq a) => C a where f :: a -> Bool@.
data ClassDecl = ClassDecl
  { classDeclContext :: Maybe [Type],
    classDeclHead :: BinderHead UnqualifiedName,
    classDeclFundeps :: [FunctionalDependency],
    classDeclItems :: [ClassDeclItem]
  }
  deriving (Eq, Show)

-- | A functional dependency.
-- Example: @a -> b@ in @class C a b | a -> b@.
data FunctionalDependency = FunctionalDependency
  { functionalDependencySourceSpan :: SourceSpan,
    functionalDependencyDeterminers :: [Text],
    functionalDependencyDetermined :: [Text]
  }
  deriving (Eq, Show)

-- | An item inside a class body.
data ClassDeclItem
  = -- | Source span of the whole class item.
    ClassItemSourceSpan SourceSpan ClassDeclItem
  | -- | @f :: a -> Bool@
    ClassItemTypeSig [BinderName] Type
  | -- | @default f :: Show a => a -> String@
    ClassItemDefaultSig BinderName Type
  | -- | @infixr 5 :+:@
    ClassItemFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | A default method body such as @f x = True@.
    ClassItemDefault ValueDecl
  | -- | @type family F a@
    ClassItemTypeFamilyDecl TypeFamilyDecl
  | -- | @data family DF a@
    ClassItemDataFamilyDecl DataFamilyDecl
  | -- | @type F Int = Bool@
    ClassItemDefaultTypeInst TypeFamilyInst
  | -- | A pragma inside the class body, such as @{-# MINIMAL f #-}@.
    ClassItemPragma Pragma
  deriving (Eq, Show)

peelClassDeclItemSourceSpan :: ClassDeclItem -> ClassDeclItem
peelClassDeclItemSourceSpan (ClassItemSourceSpan _ inner) = peelClassDeclItemSourceSpan inner
peelClassDeclItemSourceSpan item = item

-- | An instance declaration.
-- Example: @instance Show a => Show [a] where show = ...@.
data InstanceDecl = InstanceDecl
  { instanceDeclPragmas :: [Pragma],
    instanceDeclWarning :: Maybe Pragma,
    instanceDeclForall :: [TyVarBinder],
    instanceDeclContext :: [Type],
    instanceDeclHead :: InstanceHeadType,
    instanceDeclItems :: [InstanceDeclItem]
  }
  deriving (Eq, Show)

-- | The pragma controlling instance overlap.
-- Examples: @{-# OVERLAPPING #-}@ and @{-# INCOHERENT #-}@.
data InstanceOverlapPragma
  = -- | @{-# OVERLAPPING #-}@
    Overlapping
  | -- | @{-# OVERLAPPABLE #-}@
    Overlappable
  | -- | @{-# OVERLAPS #-}@
    Overlaps
  | -- | @{-# INCOHERENT #-}@
    Incoherent
  deriving (Eq, Ord, Show, Read)

-- | An item inside an instance body.
data InstanceDeclItem
  = -- | Source span of the whole instance item.
    InstanceItemSourceSpan SourceSpan InstanceDeclItem
  | -- | A method body such as @show x = ...@
    InstanceItemBind ValueDecl
  | -- | @show :: T -> String@
    InstanceItemTypeSig [BinderName] Type
  | -- | @infixr 5 :+:@
    InstanceItemFixity FixityAssoc (Maybe IEEntityNamespace) (Maybe Int) [OperatorName]
  | -- | @type F Int = Bool@
    InstanceItemTypeFamilyInst TypeFamilyInst
  | -- | @data instance DF Int = DFInt@
    InstanceItemDataFamilyInst DataFamilyInst
  | -- pragma inside instance body (e.g. {-# SPECIALIZE instance ... #-})
    InstanceItemPragma Pragma
  deriving (Eq, Show)

peelInstanceDeclItemSourceSpan :: InstanceDeclItem -> InstanceDeclItem
peelInstanceDeclItemSourceSpan (InstanceItemSourceSpan _ inner) = peelInstanceDeclItemSourceSpan inner
peelInstanceDeclItemSourceSpan item = item

-- | Fixity associativity declarations.
-- Examples: @infix@, @infixl@, and @infixr@.
data FixityAssoc
  = -- | @infix@
    Infix
  | -- | @infixl@
    InfixL
  | -- | @infixr@
    InfixR
  deriving (Eq, Show, Read)

-- | A foreign import or export declaration.
-- Example: @foreign import ccall "puts" puts :: CString -> IO CInt@.
data ForeignDecl = ForeignDecl
  { foreignDirection :: ForeignDirection,
    foreignCallConv :: CallConv,
    foreignSafety :: Maybe ForeignSafety,
    foreignEntity :: ForeignEntitySpec,
    foreignName :: UnqualifiedName,
    foreignType :: Type
  }
  deriving (Eq, Show)

-- | The entity part of a foreign declaration.
data ForeignEntitySpec
  = -- | @foreign import ccall "dynamic" ...@
    ForeignEntityDynamic
  | -- | @foreign import ccall "wrapper" ...@
    ForeignEntityWrapper
  | -- | @foreign import ccall "static foo" ...@
    ForeignEntityStatic (Maybe Text)
  | -- | @foreign import ccall "&foo" ...@
    ForeignEntityAddress (Maybe Text)
  | -- | @foreign import ccall "foo" ...@
    ForeignEntityNamed Text
  | -- | No explicit entity string, as in @foreign import ccall foo :: ...@.
    ForeignEntityOmitted
  deriving (Eq, Show)

-- | Whether a foreign declaration imports or exports a symbol.
-- Examples: @foreign import@ and @foreign export@.
data ForeignDirection
  = -- | @foreign import ...@
    ForeignImport
  | -- | @foreign export ...@
    ForeignExport
  deriving (Eq, Show)

-- | The calling convention used by a foreign declaration.
-- Examples: @ccall@, @stdcall@, @capi@, @prim@, and @javascript@.
data CallConv
  = -- | @ccall@
    CCall
  | -- | @stdcall@
    StdCall
  | -- | @capi@
    CApi
  | -- | @prim@
    CPrim
  | -- | @javascript@
    JavaScript
  deriving (Eq, Show)

-- | Optional foreign-call safety annotations.
-- Examples: @safe@, @unsafe@, and @interruptible@.
data ForeignSafety
  = -- | @safe@
    Safe
  | -- | @unsafe@
    Unsafe
  | -- | @interruptible@
    Interruptible
  deriving (Eq, Show)

-- | An expression.
data Expr
  = -- | Source span of the whole expression.
    ESourceSpan SourceSpan Expr
  | -- | @x@ or @Data.List.map@
    EVar Name
  | -- | @?x@
    EImplicitParam Text
  | -- | @type T@ in a term position.
    ETypeSyntax TypeSyntaxForm Type
  | -- | @1@, @1#@, @1#Word8@
    EInt Integer NumericType Text
  | -- | @1.0@, @1.0#@, @1.0##@
    EFloat FloatValue FloatType Text
  | -- | @'x'@
    EChar Char Text
  | -- | @'x'#@
    ECharHash Char Text
  | -- | @"hello"@
    EString Text Text
  | -- | @"hello"#@
    EStringHash Text Text
  | -- | @#name@
    EOverloadedLabel Text Text
  | -- | @[qq| body |]@
    EQuasiQuote Text Text
  | -- | @if c then t else e@
    EIf Expr Expr Expr
  | -- | @if | g1 -> e1 | g2 -> e2@
    EMultiWayIf [GuardedRhs Expr]
  | -- | @\x y -> body@
    ELambdaPats [Pattern] Expr
  | -- | @\case { p -> e }@
    ELambdaCase [CaseAlt Expr]
  | -- | @\cases { p q -> e }@
    ELambdaCases [LambdaCaseAlt]
  | -- | @a + b@
    EInfix Expr Name Expr
  | -- | @f -> pat@ inside parentheses: the view-pattern arrow.
    -- The arrow is grammar, not an operator that a scope can bind, so it
    -- gets its own constructor.  'checkPattern' turns this into 'PView'.
    EViewPat Expr Expr
  | -- | @-x@
    ENegate Expr
  | -- | @(x +)@
    ESectionL Expr Name
  | -- | @(+ x)@
    ESectionR Name Expr
  | -- | @let x = 1 in x@
    ELetDecls [Decl] Expr
  | -- | @case x of { Just y -> y }@
    ECase Expr [CaseAlt Expr]
  | -- | @do { x <- mx; pure x }@, @mdo { ... }@, or @M.do { ... }@
    EDo [DoStmt Expr] DoFlavor
  | -- | @[x | x <- xs, x > 0]@
    EListComp Expr [CompStmt]
  | -- | @[x + y | x <- xs | y <- ys]@
    EListCompParallel Expr [[CompStmt]]
  | -- | @[1,3 .. 9]@
    EArithSeq ArithSeq
  | -- | @T { x = 1, y, .. }@
    ERecordCon Name [RecordField Expr] Bool -- Bool: wildcard present
  | -- | @r { x = 1 }@
    ERecordUpd Expr [RecordField Expr]
  | -- | @a.b@
    EGetField Expr Name -- a.b (OverloadedRecordDot)
  | -- | @(.b)@ or @(.b.c)@
    EGetFieldProjection [Name] -- (.b) or (.b.c) projection section (OverloadedRecordDot)
  | -- | @(expr :: ty)@
    ETypeSig Expr Type
  | -- | @(expr)@
    EParen Expr
  | -- | @[x, y]@
    EList [Expr]
  | -- | @(x, y)@, @(, y)@, or @(# x | #)@
    ETuple TupleFlavor [Maybe Expr]
  | -- | @(# | x | #)@
    EUnboxedSum Int Int Expr
  | -- | @f \@Type@
    ETypeApp Expr Type
  | -- | @f x@
    EApp Expr Expr
  | -- Template Haskell quotes

    -- | @[| expr |]@ or @[e| expr |]@
    ETHExpQuote Expr
  | -- | @[|| expr ||]@ or @[e|| expr ||]@
    ETHTypedQuote Expr
  | -- | @[d| decls |]@
    ETHDeclQuote [Decl]
  | -- | @[t| type |]@
    ETHTypeQuote Type
  | -- | @[p| pat |]@
    ETHPatQuote Pattern
  | -- | @'expr@ in the term namespace.
    ETHNameQuote Expr
  | -- | @''Type@ in the type namespace.
    ETHTypeNameQuote Type
  | -- Template Haskell splices

    -- | @$expr@ or @$(expr)@
    ETHSplice Expr
  | -- | @$$expr@ or @$$(expr)@
    ETHTypedSplice Expr
  | -- Arrow notation (Arrows extension)

    -- | @proc pat -> cmd@
    EProc Pattern Cmd
  | -- | @static e@ (StaticPointers extension)
    EStatic Expr
  | -- | @{-# SCC foo #-} expr@
    EPragma Pragma Expr
  deriving (Eq, Show)

-- | Peel nested 'ESourceSpan' layers .
peelExprSourceSpan :: Expr -> Expr
peelExprSourceSpan (ESourceSpan _ x) = peelExprSourceSpan x
peelExprSourceSpan x = x

-- | One @case@ or @\case@ alternative.
-- Example: @Just x -> x@.
data CaseAlt body = CaseAlt
  { caseAltSourceSpan :: SourceSpan,
    caseAltPattern :: Pattern,
    caseAltRhs :: Rhs body
  }
  deriving (Eq, Show)

-- | One multi-argument @\cases@ alternative.
-- Example: @Just x y -> x + y@.
data LambdaCaseAlt = LambdaCaseAlt
  { lambdaCaseAltSourceSpan :: SourceSpan,
    lambdaCaseAltPats :: [Pattern],
    lambdaCaseAltRhs :: Rhs Expr
  }
  deriving (Eq, Show)

-- | The keyword that introduces a @do@-like block.
-- Examples: @do@, @mdo@, @M.do@, and @M.mdo@.
data DoFlavor
  = -- | @do { stmts }@
    DoPlain
  | -- | @mdo { stmts }@
    DoMdo
  | -- | @M.do { stmts }@ (QualifiedDo)
    DoQualified Text
  | -- | @M.mdo { stmts }@ (QualifiedDo + RecursiveDo)
    DoQualifiedMdo Text
  deriving (Eq, Show)

-- | A statement inside a @do@ block.
data DoStmt body
  = -- | Source span of the whole do-statement.
    DoSourceSpan SourceSpan (DoStmt body)
  | -- | @pat <- expr@
    DoBind Pattern body
  | -- | @let decls@
    DoLetDecls [Decl]
  | -- | A bare expression statement such as @print x@.
    DoExpr body
  | -- | @rec { stmts }@
    DoRecStmt [DoStmt body] -- rec { stmts }
  deriving (Eq, Show)

peelDoStmtSourceSpan :: DoStmt body -> DoStmt body
peelDoStmtSourceSpan (DoSourceSpan _ inner) = peelDoStmtSourceSpan inner
peelDoStmtSourceSpan s = s

-- | Arrow command type (used inside 'proc' expressions).
-- Commands mirror expressions but live in a separate namespace so the
-- pretty-printer knows not to parenthesise @do { … }@ as an infix LHS.
data Cmd
  = -- | Source span of the whole command.
    CmdSourceSpan SourceSpan Cmd
  | -- | @exp -\< exp@ or @exp -\<\< exp@
    CmdArrApp Expr ArrAppType Expr
  | -- | Command-level infix: @cmd1 op cmd2@
    CmdInfix Cmd Name Cmd
  | -- | @do { cstmts }@
    CmdDo [DoStmt Cmd]
  | -- | @if exp then cmd else cmd@
    CmdIf Expr Cmd Cmd
  | -- | @case exp of { calts }@
    CmdCase Expr [CaseAlt Cmd]
  | -- | @let decls in cmd@
    CmdLet [Decl] Cmd
  | -- | @\\pats -> cmd@
    CmdLam [Pattern] Cmd
  | -- | Command application: @cmd exp@
    CmdApp Cmd Expr
  | -- | Parenthesised command: @(cmd)@
    CmdPar Cmd
  | -- | Control operator form (banana brackets): @(| exp cmd1 ... cmdn |)@
    CmdArrForm Expr [Cmd]
  deriving (Eq, Show)

peelCmdSourceSpan :: Cmd -> Cmd
peelCmdSourceSpan (CmdSourceSpan _ inner) = peelCmdSourceSpan inner
peelCmdSourceSpan c = c

-- | Arrow application type: first-order (@-\<@) or higher-order (@-\<\<@).
data ArrAppType
  = -- | @f -< x@
    HsFirstOrderApp
  | -- | @f -<< x@
    HsHigherOrderApp
  deriving (Eq, Show)

-- | A statement inside a list comprehension.
data CompStmt
  = -- | Source span of the whole comprehension statement.
    CompSourceSpan SourceSpan CompStmt
  | -- | @x <- xs@
    CompGen Pattern Expr
  | -- | @x > 0@
    CompGuard Expr
  | -- | @let y = f x@
    CompLetDecls [Decl]
  | -- | @then f@ (TransformListComp)
    CompThen Expr
  | -- | @then f by e@ (TransformListComp)
    CompThenBy Expr Expr
  | -- | @then group using f@ (TransformListComp)
    CompGroupUsing Expr
  | -- | @then group by e using f@ (TransformListComp)
    CompGroupByUsing Expr Expr
  deriving (Eq, Show)

peelCompStmtSourceSpan :: CompStmt -> CompStmt
peelCompStmtSourceSpan (CompSourceSpan _ inner) = peelCompStmtSourceSpan inner
peelCompStmtSourceSpan s = s

-- | An arithmetic sequence expression.
data ArithSeq
  = -- | Source span of the whole arithmetic sequence.
    ArithSeqSourceSpan SourceSpan ArithSeq
  | -- | @[expr ..]@
    ArithSeqFrom Expr
  | -- | @[start, thenExpr ..]@
    ArithSeqFromThen Expr Expr
  | -- | @[start .. end]@
    ArithSeqFromTo Expr Expr
  | -- | @[start, thenExpr .. end]@
    ArithSeqFromThenTo Expr Expr Expr
  deriving (Eq, Show)

peelArithSeqSourceSpan :: ArithSeq -> ArithSeq
peelArithSeqSourceSpan (ArithSeqSourceSpan _ inner) = peelArithSeqSourceSpan inner
peelArithSeqSourceSpan s = s
