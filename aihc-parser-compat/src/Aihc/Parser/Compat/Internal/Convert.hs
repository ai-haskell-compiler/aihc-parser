{-# LANGUAGE DataKinds #-}
{-# LANGUAGE OverloadedStrings #-}

module Aihc.Parser.Compat.Internal.Convert
  ( toGhcHsDecl,
    toGhcHsExpr,
    toGhcHsModule,
    toGhcLHsDecl,
    toGhcLHsExpr,
  )
where

import Aihc.Parser.Internal.Testing (opensModuleBlock)
import Aihc.Parser.Syntax qualified as A
import Data.ByteString.Char8 qualified as BS
import Data.Char (GeneralCategory (..), generalCategory, isSpace)
import Data.List.NonEmpty (NonEmpty (..))
import Data.Maybe (fromMaybe, isNothing, listToMaybe)
import Data.Text qualified as T
import Data.Text.Read qualified as TR
import GHC.Builtin.Types (consDataCon, listTyCon, nilDataCon, sumDataCon, tupleDataCon, tupleTyCon, unrestrictedFunTyConName)
import GHC.Data.FastString (mkFastString)
import GHC.Data.OrdList (toOL)
import GHC.Hs
import GHC.Parser.PostProcess (cvTopDecls, parseCImport)
import GHC.Types.Basic
import GHC.Types.ForeignCall
import GHC.Types.Name.Occurrence (OccName, mkDataOcc, mkTcOcc, mkVarOcc)
import GHC.Types.Name.Reader (RdrName, getRdrName, mkRdrQual, mkRdrUnqual)
import GHC.Types.PkgQual (RawPkgQual (..))
import GHC.Types.SourceText
import GHC.Types.SrcLoc (GenLocated (..), noSrcSpan, unLoc)
import GHC.Unit.Module.Warnings (LWarningTxt, WarningTxt (..))
import Language.Haskell.Syntax.Basic (FieldLabelString (..), LexicalFixity (..))
import Language.Haskell.Syntax.Basic qualified as Hs
import Language.Haskell.Syntax.Specificity (Specificity (..))

toGhcHsModule :: A.Module -> HsModule GhcPs
toGhcHsModule modu =
  HsModule
    { hsmodExt =
        XModulePs
          { hsmodAnn = noAnn,
            hsmodLayout = EpNoLayout,
            hsmodDeprecMessage = warningText =<< A.moduleWarningPragma modu,
            hsmodHaddockModHeader = Nothing
          },
      hsmodName = lA . moduleNameFromText <$> A.moduleName modu,
      hsmodExports = lA . map (lA . exportSpec) <$> A.moduleExports modu,
      hsmodImports = map (lA . importDecl) (A.moduleImports modu),
      hsmodDecls = declGroup (toGhcLHsDecls (A.moduleDecls modu))
    }

moduleNameFromText :: T.Text -> ModuleName
moduleNameFromText = mkModuleName . T.unpack

-- | Convert a @WARNING@ or a @DEPRECATED@ pragma. The aihc-parser AST has only
-- the raw text of the category and the messages.
warningText :: A.Pragma -> Maybe (LWarningTxt GhcPs)
warningText pragma =
  case A.pragmaType pragma of
    A.PragmaWarning message -> Just (lA (WarningTxt Nothing NoSourceText [warningMessage message]))
    A.PragmaDeprecated message -> Just (lA (DeprecatedTxt NoSourceText [warningMessage message]))
    _ -> Nothing
  where
    warningMessage message = lA (WithHsDocIdentifiers (stringLiteral message) [])

exportSpec :: A.ExportSpec -> IE GhcPs
exportSpec spec =
  case spec of
    A.ExportSourceSpan _ inner -> exportSpec inner
    A.ExportModule pragma name -> IEModuleContents (warningText =<< pragma, noAnn) (lA (moduleNameFromText name))
    A.ExportVar pragma namespace name -> ieItem pragma namespace name
    A.ExportAbs pragma namespace name -> ieItem pragma namespace name
    A.ExportAll pragma namespace name -> IEThingAll (warningText =<< pragma, noAnn) (wrappedName namespace name) Nothing
    A.ExportWith pragma namespace name members -> ieThingWith pragma namespace name NoIEWildcard members
    A.ExportWithAll pragma namespace name position members -> ieThingWith pragma namespace name (IEWildcard position) members

importItem :: A.ImportItem -> IE GhcPs
importItem item =
  case item of
    A.ImportSourceSpan _ inner -> importItem inner
    A.ImportItemVar namespace name -> ieItem Nothing namespace (A.qualifyName Nothing name)
    A.ImportItemAbs namespace name -> ieItem Nothing namespace (A.qualifyName Nothing name)
    A.ImportItemAll namespace name -> IEThingAll (Nothing, noAnn) (wrappedName namespace (A.qualifyName Nothing name)) Nothing
    A.ImportItemWith namespace name members -> ieThingWith Nothing namespace (A.qualifyName Nothing name) NoIEWildcard members
    A.ImportItemAllWith namespace name position members -> ieThingWith Nothing namespace (A.qualifyName Nothing name) (IEWildcard position) members

-- | Convert an item without a list of members. As in GHC, the name and the
-- namespace select the constructor.
ieItem :: Maybe A.Pragma -> Maybe A.IEEntityNamespace -> A.Name -> IE GhcPs
ieItem pragma namespace name
  | isVariable = IEVar warning (wrappedName namespace name) Nothing
  | otherwise = IEThingAbs warning (wrappedName namespace name) Nothing
  where
    warning = warningText =<< pragma
    isVariable =
      case namespace of
        Just A.IEEntityNamespacePattern -> True
        Just A.IEEntityNamespaceType -> False
        _ -> not (isConName name)

ieThingWith :: Maybe A.Pragma -> Maybe A.IEEntityNamespace -> A.Name -> IEWildcard -> [A.IEBundledMember] -> IE GhcPs
ieThingWith pragma namespace name wildcard members =
  IEThingWith (warningText =<< pragma, noAnn) (wrappedName namespace name) wildcard (map member members) Nothing
  where
    member (A.IEBundledMember memberNamespace memberName) =
      let rdrName = lA (toRdrName memberName)
       in lA $
            case memberNamespace of
              Nothing -> IEName noExtField rdrName
              Just A.IEBundledNamespaceType -> IEType noAnn rdrName
              Just A.IEBundledNamespaceData -> IEData noAnn rdrName

wrappedName :: Maybe A.IEEntityNamespace -> A.Name -> LIEWrappedName GhcPs
wrappedName namespace name =
  lA $
    case namespace of
      Nothing -> IEName noExtField rdrName
      Just A.IEEntityNamespaceType -> IEType noAnn rdrName
      Just A.IEEntityNamespacePattern -> IEPattern noAnn rdrName
      Just A.IEEntityNamespaceData -> IEData noAnn rdrName
  where
    rdrName = lA (toRdrName name)

importDecl :: A.ImportDecl -> ImportDecl GhcPs
importDecl decl =
  ImportDecl
    { ideclExt = XImportDeclPass {ideclAnn = noAnn, ideclSourceText = NoSourceText, ideclImplicit = False},
      ideclName = lA (moduleNameFromText (A.importDeclModule decl)),
      ideclPkgQual = maybe NoRawPkgQual (RawPkgQual . stringLiteral) (A.importDeclPackage decl),
      ideclSource = maybe NotBoot (const IsBoot) (A.importDeclSourcePragma decl),
      ideclLevelSpec = maybe NotLevelled (LevelStylePre . importLevel) (A.importDeclLevel decl),
      ideclSafe = A.importDeclSafe decl,
      ideclQualified = qualifiedStyle,
      ideclAs = lA . moduleNameFromText <$> A.importDeclAs decl,
      ideclImportList = importList <$> A.importDeclSpec decl
    }
  where
    importLevel level =
      case level of
        A.ImportLevelQuote -> ImportDeclQuote
        A.ImportLevelSplice -> ImportDeclSplice
    qualifiedStyle
      | A.importDeclQualifiedPost decl = QualifiedPost
      | A.importDeclQualified decl = QualifiedPre
      | otherwise = NotQualified
    importList spec =
      ( if A.importSpecHiding spec then EverythingBut else Exactly,
        lA (map (lA . importItem) (A.importSpecItems spec))
      )

toGhcHsDecl :: A.Decl -> HsDecl GhcPs
toGhcHsDecl decl =
  case decl of
    A.DeclSourceSpan _ inner -> toGhcHsDecl inner
    A.DeclValue value -> ValD noExtField (valueBind value)
    A.DeclImplicitParam name expr whereDecls -> ValD noExtField (implicitParamBind name expr whereDecls)
    A.DeclTypeSig names ty -> SigD noExtField (typeSig names ty)
    A.DeclPatSyn patSyn -> ValD noExtField (patSynBind patSyn)
    A.DeclPatSynSig names ty -> SigD noExtField (PatSynSig noAnn (map (lA . toRdrName . A.qualifyName Nothing) names) (toSigType ty))
    A.DeclStandaloneKindSig name kind -> KindSigD noExtField (StandaloneKindSig noAnn (lA (toRdrName (A.qualifyName Nothing name))) (toSigType kind))
    A.DeclFixity assoc namespace prec ops -> SigD noExtField (FixSig noAnn (fixitySig assoc namespace prec ops))
    A.DeclRoleAnnotation ann -> RoleAnnotD noExtField (roleAnnotDecl ann)
    A.DeclTypeSyn syn -> TyClD noExtField (typeSynDecl syn)
    A.DeclTypeData dd -> TyClD noExtField (dataTyClDecl TypeData dd)
    A.DeclData dd -> TyClD noExtField (dataTyClDecl OrdinaryData dd)
    A.DeclNewtype nd -> TyClD noExtField (newtypeTyClDecl nd)
    A.DeclClass cd -> TyClD noExtField (classTyClDecl cd)
    A.DeclInstance inst -> InstD noExtField (ClsInstD noExtField (classInstDecl inst))
    A.DeclStandaloneDeriving sd -> DerivD noExtField (derivDecl sd)
    A.DeclDefault tys -> DefD noExtField (DefaultDecl (noAnn, noAnn, noAnn) Nothing (map toLHsType tys))
    A.DeclSplice expr -> SpliceD noExtField (spliceDecl expr)
    A.DeclForeign fd -> ForD noExtField (foreignDecl fd)
    A.DeclTypeFamilyDecl tf -> TyClD noExtField (FamDecl noExtField (typeFamilyDecl TopLevel tf))
    A.DeclDataFamilyDecl df -> TyClD noExtField (FamDecl noExtField (dataFamilyDecl TopLevel df))
    A.DeclTypeFamilyInst tfi -> InstD noExtField (TyFamInstD noExtField (typeFamilyInstDecl tfi))
    A.DeclDataFamilyInst dfi -> InstD noExtField (DataFamInstD noExtField (dataFamilyInstDecl dfi))
    A.DeclPragma pragma -> SigD noExtField (pragmaSig pragma)
    A.DeclRules rules -> RuleD noExtField (HsRules (noAnn, NoSourceText) (map (lA . ruleDecl) rules))

ruleDecl :: A.RuleDecl -> RuleDecl GhcPs
ruleDecl rule =
  HsRule
    { rd_ext = (noAnn, NoSourceText),
      rd_name = lA (mkFastString (T.unpack (A.ruleName rule))),
      rd_act = ruleActivation (A.ruleActivation rule),
      rd_bndrs =
        RuleBndrs
          { rb_ext = noAnn,
            rb_tyvs =
              case A.ruleTypeBinders rule of
                [] -> Nothing
                binders -> Just (map (toTyVarBndr ()) binders),
            rb_tmvs = map (lA . ruleBndr) (A.ruleBinders rule)
          },
      rd_lhs = toGhcLHsExpr (A.ruleLhs rule),
      rd_rhs = toGhcLHsExpr (A.ruleRhs rule)
    }
  where
    ruleBndr binder =
      let name = lA (toRdrName (A.qualifyName Nothing (A.ruleBinderName binder)))
       in case A.ruleBinderType binder of
            Nothing -> RuleBndr noAnn name
            Just ty -> RuleBndrSig noAnn name (HsPS noAnn (toLHsType ty))

ruleActivation :: Maybe A.RuleActivation -> Activation
ruleActivation activation =
  case activation of
    Nothing -> AlwaysActive
    Just (A.RuleActiveAfter phase) -> ActiveAfter NoSourceText phase
    Just (A.RuleActiveBefore phase) -> ActiveBefore NoSourceText phase
    Just A.RuleNeverActive -> NeverActive

-- | Merge the adjacent equations of each function into one binding. The AST of
-- aihc-parser has one declaration for each equation.
declGroup :: [LHsDecl GhcPs] -> [LHsDecl GhcPs]
declGroup = cvTopDecls . toOL

-- | Convert the declarations of a group. The result has no declaration for a
-- pragma that is a comment to GHC, because such a pragma does not prevent the
-- merge of the equations before and after it.
toGhcLHsDecls :: [A.Decl] -> [LHsDecl GhcPs]
toGhcLHsDecls = concatMap convert
  where
    convert decl =
      case decl of
        A.DeclSourceSpan _ inner -> convert inner
        A.DeclPragma pragma -> pragmaDecl pragma
        _ -> [toGhcLHsDecl decl]

pragmaDecl :: A.Pragma -> [LHsDecl GhcPs]
pragmaDecl pragma = [sigDecl (pragmaSig pragma) | opensModuleBlock pragma]

toGhcLHsDecl :: A.Decl -> LHsDecl GhcPs
toGhcLHsDecl = lA . toGhcHsDecl

data DataFlavor = OrdinaryData | TypeData

typeSig :: [A.BinderName] -> A.Type -> Sig GhcPs
typeSig names ty =
  TypeSig noAnn (map (lA . toRdrName . A.qualifyName Nothing) names) (toSigWcType ty)

toSigType :: A.Type -> LHsSigType GhcPs
toSigType ty =
  case ty of
    A.TSourceSpan _ inner -> toSigType inner
    A.TForall (A.ForallTelescope A.ForallInvisible binders) body ->
      lA (HsSig noExtField (HsOuterExplicit noAnn (map toInvisibleTyVarBndr binders)) (toLHsType body))
    _ -> lA (HsSig noExtField (HsOuterImplicit noExtField) (toLHsType ty))

fixitySig :: A.FixityAssoc -> Maybe A.IEEntityNamespace -> Maybe Int -> [A.OperatorName] -> FixitySig GhcPs
fixitySig assoc namespace prec ops =
  FixitySig (namespaceSpecifier namespace) (map (lA . toRdrName . A.qualifyName Nothing) ops) (Hs.Fixity (maybe 9 fromIntegral prec) (fixityDirection assoc))

namespaceSpecifier :: Maybe A.IEEntityNamespace -> NamespaceSpecifier
namespaceSpecifier namespace =
  case namespace of
    Nothing -> NoNamespaceSpecifier
    Just A.IEEntityNamespaceType -> TypeNamespaceSpecifier noAnn
    Just A.IEEntityNamespaceData -> DataNamespaceSpecifier noAnn
    Just A.IEEntityNamespacePattern -> NoNamespaceSpecifier

fixityDirection :: A.FixityAssoc -> Hs.FixityDirection
fixityDirection assoc =
  case assoc of
    A.Infix -> Hs.InfixN
    A.InfixL -> Hs.InfixL
    A.InfixR -> Hs.InfixR

roleAnnotDecl :: A.RoleAnnotation -> RoleAnnotDecl GhcPs
roleAnnotDecl ann =
  RoleAnnotDecl noAnn (lA (toRdrName (A.qualifyName Nothing (A.roleAnnotationName ann)))) (map (lA . role) (A.roleAnnotationRoles ann))

role :: A.Role -> Maybe Hs.Role
role role' =
  case role' of
    A.RoleNominal -> Just Hs.Nominal
    A.RoleRepresentational -> Just Hs.Representational
    A.RolePhantom -> Just Hs.Phantom
    A.RoleInfer -> Nothing

typeSynDecl :: A.TypeSynDecl -> TyClDecl GhcPs
typeSynDecl syn =
  let (name, params, fixity) = binderHeadParts (A.typeSynHead syn)
   in SynDecl noAnn (lA (toRdrName (A.qualifyName Nothing name))) (qTyVars params) fixity (toLHsType (A.typeSynBody syn))

dataTyClDecl :: DataFlavor -> A.DataDecl -> TyClDecl GhcPs
dataTyClDecl flavor dd =
  let (name, params, fixity) = binderHeadParts (A.dataDeclHead dd)
   in DataDecl
        noExtField
        (lA (toRdrName (A.qualifyName Nothing name)))
        (qTyVars params)
        fixity
        ( hsDataDefn
            (A.dataDeclCTypePragma dd)
            (A.dataDeclContext dd)
            (A.dataDeclKind dd)
            (DataTypeCons (isTypeData flavor) (map toLConDecl (A.dataDeclConstructors dd)))
            (A.dataDeclDeriving dd)
        )

newtypeTyClDecl :: A.NewtypeDecl -> TyClDecl GhcPs
newtypeTyClDecl nd =
  let (name, params, fixity) = binderHeadParts (A.newtypeDeclHead nd)
      con =
        case A.newtypeDeclConstructor nd of
          Just ctor -> toLConDecl ctor
          Nothing -> lA (ConDeclH98 noAnn (lA (mkRdrUnqual (mkDataOcc "MissingNewtypeConstructor"))) False [] Nothing (PrefixCon []) Nothing)
   in DataDecl
        noExtField
        (lA (toRdrName (A.qualifyName Nothing name)))
        (qTyVars params)
        fixity
        (hsDataDefn (A.newtypeDeclCTypePragma nd) (A.newtypeDeclContext nd) (A.newtypeDeclKind nd) (NewTypeCon con) (A.newtypeDeclDeriving nd))

hsDataDefn :: Maybe A.Pragma -> [A.Type] -> Maybe A.Type -> DataDefnCons (LConDecl GhcPs) -> [A.DerivingClause] -> HsDataDefn GhcPs
hsDataDefn ctype context kind cons derivingClauses =
  HsDataDefn noAnn (toMaybeContext context) (cTypePragma =<< ctype) (toLHsType <$> kind) cons (map derivingClause derivingClauses)

-- | Convert a @CTYPE@ pragma. The AST of aihc-parser has only its raw text.
-- GHC ignores a pragma with an unknown keyword.
cTypePragma :: A.Pragma -> Maybe (LocatedP CType)
cTypePragma pragma
  | T.toUpper keyword /= "CTYPE" = Nothing
  | otherwise =
      case stringLiterals arguments of
        [ctype] -> Just (lA (CType NoSourceText Nothing (NoSourceText, mkFastString ctype)))
        [header, ctype] -> Just (lA (CType NoSourceText (Just (Header NoSourceText (mkFastString header))) (NoSourceText, mkFastString ctype)))
        _ -> Nothing
  where
    (keyword, arguments) = T.break (\char -> isSpace char || char == '"') (T.stripStart (T.drop 3 (A.pragmaRawText pragma)))

-- | The values of the string literals at the start of the raw text of a pragma.
stringLiterals :: T.Text -> [String]
stringLiterals = go . T.unpack
  where
    go text =
      case reads text of
        [(value, rest)] -> value : go rest
        _ -> []

isTypeData :: DataFlavor -> Bool
isTypeData flavor =
  case flavor of
    OrdinaryData -> False
    TypeData -> True

toLConDecl :: A.DataConDecl -> LConDecl GhcPs
toLConDecl = lA . toConDecl

toConDecl :: A.DataConDecl -> ConDecl GhcPs
toConDecl ctor =
  case ctor of
    A.DataConSourceSpan _ inner -> toConDecl inner
    A.PrefixCon foralls context name fields ->
      ConDeclH98 noAnn (lA (toRdrName (A.qualifyName Nothing name))) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (PrefixCon (map conField fields)) Nothing
    A.InfixCon foralls context lhs name rhs ->
      ConDeclH98 noAnn (lA (toRdrName (A.qualifyName Nothing name))) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (InfixCon (conField lhs) (conField rhs)) Nothing
    A.RecordCon foralls context name fields ->
      ConDeclH98 noAnn (lA (toRdrName (A.qualifyName Nothing name))) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (RecCon (lA (map fieldDecl fields))) Nothing
    A.GadtCon foralls context names body ->
      let (details, resultTy) = gadtDetailsAndResult body
          (outer, inner) = gadtBinders foralls
       in ConDeclGADT noAnn (nonEmpty (map (lA . toRdrName . A.qualifyName Nothing) names)) (lA outer) (map forallTele inner) (toMaybeContext context) details (toGadtResultType details resultTy) Nothing
    A.TupleCon foralls context flavor fields ->
      ConDeclH98 noAnn (lA (getRdrName (tupleDataCon (boxity flavor) (length fields)))) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (PrefixCon (map conField fields)) Nothing
    A.UnboxedSumCon foralls context pos arity field ->
      ConDeclH98 noAnn (lA (getRdrName (sumDataCon pos arity))) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (PrefixCon [conField field]) Nothing
    A.ListCon foralls context ->
      ConDeclH98 noAnn (lA (getRdrName nilDataCon)) (not (null foralls)) (map toInvisibleTyVarBndr foralls) (toMaybeContext context) (PrefixCon []) Nothing

-- | Only an invisible @forall@ at the start of the type has the outer binders.
gadtBinders :: [A.ForallTelescope] -> (HsOuterSigTyVarBndrs GhcPs, [A.ForallTelescope])
gadtBinders foralls =
  case foralls of
    A.ForallTelescope A.ForallInvisible binders : rest -> (HsOuterExplicit noAnn (map toInvisibleTyVarBndr binders), rest)
    _ -> (HsOuterImplicit noExtField, foralls)

conField :: A.BangType -> HsConDeclField GhcPs
conField bt =
  let (fieldUnpackedness, fieldStrictness, fieldType) = constructorFieldBang bt
   in CDF conFieldExt fieldUnpackedness fieldStrictness (HsUnannotated EpPatBind) fieldType Nothing

gadtConField :: (A.BangType, A.ArrowKind) -> HsConDeclField GhcPs
gadtConField (bt, arrow) =
  let (fieldUnpackedness, fieldStrictness, fieldType) = constructorFieldBang bt
   in CDF conFieldExt fieldUnpackedness fieldStrictness (multAnn arrow) fieldType Nothing

constructorFieldBang :: A.BangType -> (SrcUnpackedness, SrcStrictness, LHsType GhcPs)
constructorFieldBang bt
  | NoSrcStrict <- strictness bt =
      (unpackedness bt, NoSrcStrict, toLHsType (A.bangType bt))
  | A.TFun arrow lhs rhs <- A.peelTypeSourceSpan (A.bangType bt) =
      (NoSrcUnpack, NoSrcStrict, lA (HsFunTy noExtField (multAnn arrow) (toLeadingBangedLHsType bt lhs) (toLHsType rhs)))
  | A.TApp fun arg <- A.peelTypeSourceSpan (A.bangType bt) =
      (NoSrcUnpack, NoSrcStrict, lA (HsAppTy noExtField (toLeadingBangedLHsType bt fun) (toLHsType arg)))
  | A.TTypeApp fun arg <- A.peelTypeSourceSpan (A.bangType bt) =
      (NoSrcUnpack, NoSrcStrict, lA (HsAppKindTy noAnn (toLeadingBangedLHsType bt fun) (toLHsKindAppArg arg)))
  | A.TInfix lhs op promotion rhs <- A.peelTypeSourceSpan (A.bangType bt) =
      (NoSrcUnpack, NoSrcStrict, lA (HsOpTy noExtField (promotionFlag promotion) (toLeadingBangedLHsType bt lhs) (lA (toRdrName op)) (toLHsType rhs)))
  | A.TContext context@(_ : _) body <- A.peelTypeSourceSpan (A.bangType bt) =
      (NoSrcUnpack, NoSrcStrict, lA (HsQualTy noExtField (lA [toLeadingBangedLHsType bt (contextBangTarget context)]) (toLHsType body)))
  | otherwise =
      (unpackedness bt, strictness bt, toLHsType (A.bangType bt))

toLeadingBangedLHsType :: A.BangType -> A.Type -> LHsType GhcPs
toLeadingBangedLHsType bt ty =
  case A.peelTypeSourceSpan ty of
    A.TApp fun arg -> lA (HsAppTy noExtField (toLeadingBangedLHsType bt fun) (toLHsType arg))
    A.TTypeApp fun arg -> lA (HsAppKindTy noAnn (toLeadingBangedLHsType bt fun) (toLHsKindAppArg arg))
    A.TInfix lhs op promotion rhs -> lA (HsOpTy noExtField (promotionFlag promotion) (toLeadingBangedLHsType bt lhs) (lA (toRdrName op)) (toLHsType rhs))
    _ -> toBangedLHsType bt ty

toBangedLHsType :: A.BangType -> A.Type -> LHsType GhcPs
toBangedLHsType bt ty =
  lA (XHsType (HsBangTy noAnn (HsSrcBang NoSourceText (unpackedness bt) (strictness bt)) (toLHsType ty)))

contextBangTarget :: [A.Type] -> A.Type
contextBangTarget [ty] = ty
contextBangTarget tys = A.TTuple A.Boxed A.Unpromoted tys

conFieldExt :: XConDeclField GhcPs
conFieldExt = ((EpaSpan noSrcSpan, noAnn, EpaSpan noSrcSpan), NoSourceText)

fieldDecl :: A.FieldDecl -> LHsConDeclRecField GhcPs
fieldDecl fd =
  lA (HsConDeclRecField noExtField (map (lA . fieldOcc . A.qualifyName Nothing) (A.fieldNames fd)) spec)
  where
    spec =
      (conField (A.fieldType fd))
        { cdf_multiplicity = maybe (HsUnannotated EpPatBind) (HsExplicitMult (noAnn, EpPatBind) . toLHsType) (A.fieldMultiplicity fd)
        }

gadtDetailsAndResult :: A.GadtBody -> (HsConDeclGADTDetails GhcPs, A.Type)
gadtDetailsAndResult body =
  case body of
    A.GadtPrefixBody args resultTy ->
      let (extraArgs, finalResult) = splitGadtResultType resultTy
       in (PrefixConGADT noExtField (map gadtConField (args <> extraArgs)), finalResult)
    A.GadtRecordBody fields resultTy -> (RecConGADT noAnn (lA (map fieldDecl fields)), resultTy)

splitGadtResultType :: A.Type -> ([(A.BangType, A.ArrowKind)], A.Type)
splitGadtResultType ty =
  case A.peelTypeSourceSpan ty of
    A.TParen inner -> splitGadtResultType inner
    A.TFun arrow lhs rhs ->
      let (args, resultTy) = splitGadtResultType rhs
       in ((A.BangType A.noSourceSpan [] False False lhs, arrow) : args, resultTy)
    _ -> ([], ty)

toGadtResultType :: HsConDeclGADTDetails GhcPs -> A.Type -> LHsType GhcPs
toGadtResultType details ty =
  case details of
    PrefixConGADT {} ->
      case A.peelTypeSourceSpan ty of
        A.TParen inner
          | isStarType inner ->
              lA (HsStarTy noExtField False)
        _ -> toLHsType ty
    RecConGADT {} -> toLHsType ty

isStarType :: A.Type -> Bool
isStarType ty =
  case A.peelTypeSourceSpan ty of
    A.TStar {} -> True
    _ -> False

strictness :: A.BangType -> SrcStrictness
strictness bt
  | A.bangStrict bt = SrcStrict
  | A.bangLazy bt = SrcLazy
  | otherwise = NoSrcStrict

unpackedness :: A.BangType -> SrcUnpackedness
unpackedness bt =
  case [kind | pragma <- A.bangPragmas bt, A.PragmaUnpack kind <- [A.pragmaType pragma]] of
    A.UnpackPragma : _ -> SrcUnpack
    A.NoUnpackPragma : _ -> SrcNoUnpack
    [] -> NoSrcUnpack

classTyClDecl :: A.ClassDecl -> TyClDecl GhcPs
classTyClDecl cd =
  let (name, params, fixity) = binderHeadParts (A.classDeclHead cd)
      (binds, sigs, ats, atDefs, _, _) = bindingGroup (concatMap classItem (A.classDeclItems cd))
   in ClassDecl (noAnn, EpNoLayout, NoAnnSortKey) (toContext <$> A.classDeclContext cd) (lA (toRdrName (A.qualifyName Nothing name))) (qTyVars params) fixity (map funDep (A.classDeclFundeps cd)) sigs binds ats atDefs []

-- | Merge the equations of each function, and sort the declarations by type.
-- The merge comes first, because a signature between two equations prevents it.
bindingGroup :: [LHsDecl GhcPs] -> (LHsBinds GhcPs, [LSig GhcPs], [LFamilyDecl GhcPs], [LTyFamInstDecl GhcPs], [LDataFamInstDecl GhcPs], [LDocDecl GhcPs])
bindingGroup = partitionBindsAndSigs . declGroup

classItem :: A.ClassDeclItem -> [LHsDecl GhcPs]
classItem item =
  case item of
    A.ClassItemSourceSpan _ inner -> classItem inner
    A.ClassItemTypeSig names ty -> [sigDecl (methodSig False names ty)]
    A.ClassItemDefaultSig name ty -> [sigDecl (methodSig True [name] ty)]
    A.ClassItemFixity assoc namespace prec ops -> [sigDecl (FixSig noAnn (fixitySig assoc namespace prec ops))]
    A.ClassItemDefault value -> [lA (ValD noExtField (valueBind value))]
    A.ClassItemTypeFamilyDecl tf -> [lA (TyClD noExtField (FamDecl noExtField (typeFamilyDecl NotTopLevel tf)))]
    A.ClassItemDataFamilyDecl df -> [lA (TyClD noExtField (FamDecl noExtField (dataFamilyDecl NotTopLevel df)))]
    A.ClassItemDefaultTypeInst tfi -> [lA (InstD noExtField (TyFamInstD noExtField (typeFamilyInstDecl tfi)))]
    A.ClassItemPragma pragma -> pragmaDecl pragma

sigDecl :: Sig GhcPs -> LHsDecl GhcPs
sigDecl = lA . SigD noExtField

methodSig :: Bool -> [A.BinderName] -> A.Type -> Sig GhcPs
methodSig isDefault names ty =
  ClassOpSig noAnn isDefault (map (lA . toRdrName . A.qualifyName Nothing) names) (toSigType ty)

classInstDecl :: A.InstanceDecl -> ClsInstDecl GhcPs
classInstDecl inst =
  let (binds, sigs, _, tyFamInsts, dataFamInsts, _) = bindingGroup (concatMap instanceItem (A.instanceDeclItems inst))
   in ClsInstDecl
        (warningText =<< A.instanceDeclWarning inst, noAnn, NoAnnSortKey)
        (instanceSigType (A.instanceDeclForall inst) (A.instanceDeclContext inst) (A.instanceDeclHead inst))
        binds
        sigs
        tyFamInsts
        dataFamInsts
        (instanceOverlapMode (A.instanceDeclPragmas inst))

instanceItem :: A.InstanceDeclItem -> [LHsDecl GhcPs]
instanceItem item =
  case item of
    A.InstanceItemSourceSpan _ inner -> instanceItem inner
    A.InstanceItemBind value -> [lA (ValD noExtField (valueBind value))]
    A.InstanceItemTypeSig names ty -> [sigDecl (methodSig False names ty)]
    A.InstanceItemFixity assoc namespace prec ops -> [sigDecl (FixSig noAnn (fixitySig assoc namespace prec ops))]
    A.InstanceItemTypeFamilyInst tfi -> [lA (InstD noExtField (TyFamInstD noExtField (typeFamilyInstDecl tfi)))]
    A.InstanceItemDataFamilyInst dfi -> [lA (InstD noExtField (DataFamInstD noExtField (dataFamilyInstDecl dfi)))]
    A.InstanceItemPragma pragma -> pragmaDecl pragma

instanceSigType :: [A.TyVarBinder] -> [A.Type] -> A.Type -> LHsSigType GhcPs
instanceSigType binders context headTy =
  lA (HsSig noExtField outer (toLHsType (applyContext context headTy)))
  where
    outer =
      case binders of
        [] -> HsOuterImplicit noExtField
        _ -> HsOuterExplicit noAnn (map toInvisibleTyVarBndr binders)

derivDecl :: A.StandaloneDerivingDecl -> DerivDecl GhcPs
derivDecl sd =
  DerivDecl (warningText =<< A.standaloneDerivingWarning sd, (noAnn, noAnn)) (HsWC noExtField (instanceSigType (A.standaloneDerivingForall sd) (A.standaloneDerivingContext sd) (A.standaloneDerivingHead sd))) (toLDerivStrategy <$> A.standaloneDerivingStrategy sd) (instanceOverlapMode (A.standaloneDerivingPragmas sd))

instanceOverlapMode :: [A.Pragma] -> Maybe (LocatedP OverlapMode)
instanceOverlapMode pragmas =
  listToMaybe [lA (mode NoSourceText) | A.PragmaInstanceOverlap overlap <- map A.pragmaType pragmas, let mode = overlapConstructor overlap]
  where
    overlapConstructor overlap =
      case overlap of
        A.Overlapping -> Overlapping
        A.Overlappable -> Overlappable
        A.Overlaps -> Overlaps
        A.Incoherent -> Incoherent

typeFamilyDecl :: TopLevelFlag -> A.TypeFamilyDecl -> FamilyDecl GhcPs
typeFamilyDecl topLevel tf =
  let (name, params, fixity) = typeFamilyHeadParts (A.typeFamilyDeclHeadForm tf) (A.typeFamilyDeclHead tf) (A.typeFamilyDeclParams tf)
      (resultSig, injectivity) = familyResult (A.typeFamilyDeclResultSig tf)
      info = maybe OpenTypeFamily (ClosedTypeFamily . Just . map (lA . typeFamilyEqn)) (A.typeFamilyDeclEquations tf)
   in FamilyDecl noAnn info topLevel (lA (toRdrName name)) (qTyVars params) fixity (lA resultSig) injectivity

dataFamilyDecl :: TopLevelFlag -> A.DataFamilyDecl -> FamilyDecl GhcPs
dataFamilyDecl topLevel df =
  let (name, params, fixity) = binderHeadParts (A.dataFamilyDeclHead df)
   in FamilyDecl noAnn DataFamily topLevel (lA (toRdrName (A.qualifyName Nothing name))) (qTyVars params) fixity (lA (maybe (NoSig noExtField) (KindSig noExtField . toLHsType) (A.dataFamilyDeclKind df))) Nothing

typeFamilyInstDecl :: A.TypeFamilyInst -> TyFamInstDecl GhcPs
typeFamilyInstDecl inst =
  TyFamInstDecl (noAnn, noAnn) (typeFamilyInstEqn inst)

typeFamilyInstEqn :: A.TypeFamilyInst -> TyFamInstEqn GhcPs
typeFamilyInstEqn inst =
  let (name, args, fixity) = familyLhsParts (A.typeFamilyInstHeadForm inst) (A.typeFamilyInstLhs inst)
   in FamEqn ([], [], noAnn) (lA (toRdrName name)) (outerFamBndrs (A.typeFamilyInstForall inst)) (map typeArg args) fixity (toLHsType (A.typeFamilyInstRhs inst))

typeFamilyEqn :: A.TypeFamilyEq -> TyFamInstEqn GhcPs
typeFamilyEqn eq =
  let (name, args, fixity) = familyLhsParts (A.typeFamilyEqHeadForm eq) (A.typeFamilyEqLhs eq)
   in FamEqn ([], [], noAnn) (lA (toRdrName name)) (outerFamBndrs (A.typeFamilyEqForall eq)) (map typeArg args) fixity (toLHsType (A.typeFamilyEqRhs eq))

dataFamilyInstDecl :: A.DataFamilyInst -> DataFamInstDecl GhcPs
dataFamilyInstDecl inst =
  DataFamInstDecl $
    FamEqn
      ([], [], noAnn)
      (lA (toRdrName name))
      (outerFamBndrs (A.dataFamilyInstForall inst))
      (map typeArg args)
      fixity
      ( hsDataDefn
          Nothing
          []
          (A.dataFamilyInstKind inst)
          cons
          (A.dataFamilyInstDeriving inst)
      )
  where
    (name, args, fixity) = familyLhsParts (inferTypeHeadForm (A.dataFamilyInstHead inst)) (A.dataFamilyInstHead inst)
    cons
      | A.dataFamilyInstIsNewtype inst,
        con : _ <- A.dataFamilyInstConstructors inst =
          NewTypeCon (toLConDecl con)
      | otherwise =
          DataTypeCons False (map toLConDecl (A.dataFamilyInstConstructors inst))

foreignDecl :: A.ForeignDecl -> ForeignDecl GhcPs
foreignDecl fd =
  case A.foreignDirection fd of
    A.ForeignImport -> ForeignImport (noAnn, noAnn, noAnn) name sig (foreignImport fd)
    A.ForeignExport -> ForeignExport (noAnn, noAnn, noAnn) name sig (CExport (lA NoSourceText) (lA (CExportStatic NoSourceText exportLabel (callConv (A.foreignCallConv fd)))))
  where
    name = lA (toRdrName (A.qualifyName Nothing (A.foreignName fd)))
    sig = toSigType (A.foreignType fd)
    exportLabel = foreignLabel fd (foreignEntityText (A.foreignEntity fd))

-- | An empty entity stands for the Haskell name.
foreignLabel :: A.ForeignDecl -> T.Text -> CLabelString
foreignLabel fd entity
  | T.null entity = mkFastString (T.unpack (A.unqualifiedNameText (A.foreignName fd)))
  | otherwise = mkFastString (T.unpack entity)

-- | Only the C calling conventions give a structure to the entity.
foreignImport :: A.ForeignDecl -> ForeignImport GhcPs
foreignImport fd =
  case A.foreignCallConv fd of
    A.CPrim -> plain
    A.JavaScript -> plain
    _ -> fromMaybe plain (parseCImport cc safety (foreignLabel fd "") (T.unpack entity) (L noSrcSpan NoSourceText))
  where
    entity = foreignEntityText (A.foreignEntity fd)
    cc = lA (callConv (A.foreignCallConv fd))
    safety = lA (maybe PlaySafe foreignSafety (A.foreignSafety fd))
    plain = CImport (lA NoSourceText) cc safety Nothing (CFunction (StaticTarget NoSourceText (foreignLabel fd entity) Nothing True))

foreignEntityText :: A.ForeignEntitySpec -> T.Text
foreignEntityText spec =
  case spec of
    A.ForeignEntityDynamic -> "dynamic"
    A.ForeignEntityWrapper -> "wrapper"
    A.ForeignEntityStatic name -> maybe "static" ("static " <>) name
    A.ForeignEntityAddress name -> "&" <> fromMaybe "" name
    A.ForeignEntityNamed name -> name
    A.ForeignEntityOmitted -> ""

spliceDecl :: A.Expr -> SpliceDecl GhcPs
spliceDecl expr =
  case A.peelExprSourceSpan expr of
    A.ETHSplice body -> splice (HsUntypedSpliceExpr noAnn (toGhcLHsExpr body)) DollarSplice
    A.EQuasiQuote quoter body -> splice (quasiQuote quoter body) DollarSplice
    _ -> splice (HsUntypedSpliceExpr noAnn (toGhcLHsExpr expr)) BareSplice
  where
    splice = SpliceDecl noExtField . lA

quasiQuote :: T.Text -> T.Text -> HsUntypedSplice GhcPs
quasiQuote quoter body =
  HsQuasiQuote noExtField (lA (toRdrName (A.nameFromText quoter))) (lA (mkFastString (T.unpack body)))

pragmaSig :: A.Pragma -> Sig GhcPs
pragmaSig pragma =
  case A.pragmaType pragma of
    A.PragmaInline kind target ->
      InlineSig noAnn (lA (toRdrName (A.nameFromText target))) (inlinePragma kind)
    _ ->
      InlineSig noAnn (lA (mkRdrUnqual (mkVarOcc "unsupportedPragma"))) (inlinePragma "INLINE")

inlinePragma :: T.Text -> InlinePragma
inlinePragma kind =
  InlinePragma NoSourceText inlineSpec Nothing activation FunLike
  where
    upper = T.toUpper kind
    inlineSpec
      | upper == "NOINLINE" = NoInline NoSourceText
      | upper == "INLINABLE" || upper == "INLINEABLE" = Inlinable NoSourceText
      | otherwise = Inline NoSourceText
    activation
      | upper == "NOINLINE" = NeverActive
      | otherwise = AlwaysActive

patSynBind :: A.PatSynDecl -> HsBind GhcPs
patSynBind ps =
  PatSynBind noExtField $
    PSB
      noAnn
      (lA (toRdrName (A.qualifyName Nothing (A.patSynDeclName ps))))
      (patSynDetails (A.patSynDeclArgs ps))
      (toLPat (A.patSynDeclPat ps))
      (patSynDir (A.patSynDeclName ps) (A.patSynDeclDir ps))

patSynDetails :: A.PatSynArgs -> HsPatSynDetails GhcPs
patSynDetails args =
  case args of
    A.PatSynPrefixArgs names -> PrefixCon (map (lA . mkRdrUnqual . mkVarOcc . T.unpack) names)
    A.PatSynInfixArgs lhs rhs -> InfixCon (lA (mkRdrUnqual (mkVarOcc (T.unpack lhs)))) (lA (mkRdrUnqual (mkVarOcc (T.unpack rhs))))
    A.PatSynRecordArgs fields -> RecCon [RecordPatSynField (fieldOcc (A.qualifyName Nothing (A.mkUnqualifiedName A.NameVarId field))) (lA (mkRdrUnqual (mkVarOcc (T.unpack field)))) | field <- fields]

patSynDir :: A.UnqualifiedName -> A.PatSynDir -> HsPatSynDir GhcPs
patSynDir name dir =
  case dir of
    A.PatSynUnidirectional -> Unidirectional
    A.PatSynBidirectional -> ImplicitBidirectional
    A.PatSynExplicitBidirectional matches ->
      ExplicitBidirectional (matchGroup (map (functionMatch name) matches))

derivingClause :: A.DerivingClause -> LHsDerivingClause GhcPs
derivingClause clause =
  lA (HsDerivingClause noAnn (toLDerivStrategy <$> A.derivingStrategy clause) (lA (derivingClauseTys (A.derivingClasses clause))))

derivingClauseTys :: Either A.Name [A.Type] -> DerivClauseTys GhcPs
derivingClauseTys classes =
  case classes of
    Left name -> DctSingle noExtField (toSigType (A.TCon name A.Unpromoted))
    Right tys -> DctMulti noExtField (map toSigType tys)

toLDerivStrategy :: A.DerivingStrategy -> LDerivStrategy GhcPs
toLDerivStrategy strategy =
  lA $
    case strategy of
      A.DerivingStock -> StockStrategy noAnn
      A.DerivingNewtype -> NewtypeStrategy noAnn
      A.DerivingAnyclass -> AnyclassStrategy noAnn
      A.DerivingVia ty -> ViaStrategy (XViaStrategyPs noAnn (toSigType ty))

funDep :: A.FunctionalDependency -> LHsFunDep GhcPs
funDep dep =
  lA (FunDep noAnn (map (lA . mkRdrUnqual . mkVarOcc . T.unpack) (A.functionalDependencyDeterminers dep)) (map (lA . mkRdrUnqual . mkVarOcc . T.unpack) (A.functionalDependencyDetermined dep)))

qTyVars :: [A.TyVarBinder] -> LHsQTyVars GhcPs
qTyVars params =
  HsQTvs noExtField (map toQTyVarBndr params)

toQTyVarBndr :: A.TyVarBinder -> LHsTyVarBndr (HsBndrVis GhcPs) GhcPs
toQTyVarBndr binder =
  toTyVarBndr (bndrVis binder) binder

bndrVis :: A.TyVarBinder -> HsBndrVis GhcPs
bndrVis binder =
  case A.tyVarBinderVisibility binder of
    A.TyVarBVisible -> HsBndrRequired noExtField
    A.TyVarBInvisible -> HsBndrInvisible noAnn

binderHeadParts :: A.BinderHead A.UnqualifiedName -> (A.UnqualifiedName, [A.TyVarBinder], LexicalFixity)
binderHeadParts head' =
  (A.binderHeadName head', A.binderHeadParams head', binderHeadFixity head')

binderHeadFixity :: A.BinderHead name -> LexicalFixity
binderHeadFixity head' =
  case A.binderHeadForm head' of
    A.TypeHeadPrefix -> Prefix
    A.TypeHeadInfix -> Infix

typeFamilyHeadParts :: A.TypeHeadForm -> A.Type -> [A.TyVarBinder] -> (A.Name, [A.TyVarBinder], LexicalFixity)
typeFamilyHeadParts form headTy params =
  case form of
    A.TypeHeadPrefix -> (typeHeadName headTy, params, Prefix)
    A.TypeHeadInfix -> (typeHeadName headTy, params, Infix)

typeHeadName :: A.Type -> A.Name
typeHeadName ty =
  case A.peelTypeHead ty of
    A.TCon name _ -> name
    A.TInfix _ name _ _ -> name
    _ -> A.qualifyName Nothing (A.mkUnqualifiedName A.NameConId "UnsupportedFamily")

familyLhsParts :: A.TypeHeadForm -> A.Type -> (A.Name, [A.Type], LexicalFixity)
familyLhsParts form lhs =
  case form of
    A.TypeHeadInfix ->
      case A.peelTypeHead lhs of
        A.TInfix left name _ right -> (name, [left, right], Infix)
        _ -> prefixFamilyLhs lhs
    A.TypeHeadPrefix -> prefixFamilyLhs lhs

prefixFamilyLhs :: A.Type -> (A.Name, [A.Type], LexicalFixity)
prefixFamilyLhs lhs =
  let (fun, args) = typeAppSpine lhs
   in case fun of
        -- An operator head in parentheses, as in @(f + g) x@.
        A.TInfix left name _ right -> (name, left : right : args, Infix)
        _ -> (typeHeadName fun, args, Prefix)

inferTypeHeadForm :: A.Type -> A.TypeHeadForm
inferTypeHeadForm ty =
  case A.peelTypeHead ty of
    A.TInfix {} -> A.TypeHeadInfix
    _ -> A.TypeHeadPrefix

typeAppSpine :: A.Type -> (A.Type, [A.Type])
typeAppSpine ty =
  go ty []
  where
    go current args =
      case A.peelTypeSourceSpan current of
        A.TApp fun arg -> go fun (arg : args)
        A.TParen inner -> go inner args
        other -> (other, args)

typeArg :: A.Type -> LHsTypeArg GhcPs
typeArg = HsValArg noExtField . toLHsType

outerFamBndrs :: [A.TyVarBinder] -> HsOuterFamEqnTyVarBndrs GhcPs
outerFamBndrs binders =
  case binders of
    [] -> HsOuterImplicit noExtField
    _ -> HsOuterExplicit noAnn (map (toTyVarBndr ()) binders)

familyResult :: Maybe A.TypeFamilyResultSig -> (FamilyResultSig GhcPs, Maybe (LInjectivityAnn GhcPs))
familyResult result =
  case result of
    Nothing -> (NoSig noExtField, Nothing)
    Just (A.TypeFamilyKindSig kind) -> (KindSig noExtField (toLHsType kind), Nothing)
    Just (A.TypeFamilyTyVarSig binder) -> (TyVarSig noExtField (toTyVarBndr () binder), Nothing)
    Just (A.TypeFamilyInjectiveSig binder injectivity) ->
      ( TyVarSig noExtField (toTyVarBndr () binder),
        Just (lA (InjectivityAnn noAnn (lA (mkRdrUnqual (mkVarOcc (T.unpack (A.typeFamilyInjectivityResult injectivity))))) (map (lA . mkRdrUnqual . mkVarOcc . T.unpack) (A.typeFamilyInjectivityDetermined injectivity))))
      )

toMaybeContext :: [A.Type] -> Maybe (LHsContext GhcPs)
toMaybeContext [] = Nothing
toMaybeContext context = Just (toContext context)

-- | As in GHC, a context that is one tuple is the list of its elements.
toContext :: [A.Type] -> LHsContext GhcPs
toContext context =
  lA . map toLHsType $
    case context of
      [single] | A.TTuple A.Boxed A.Unpromoted constraints <- A.peelTypeHead single -> constraints
      _ -> context

applyContext :: [A.Type] -> A.Type -> A.Type
applyContext [] ty = ty
applyContext context ty = A.TContext context ty

callConv :: A.CallConv -> CCallConv
callConv cc =
  case cc of
    A.CCall -> CCallConv
    A.StdCall -> StdCallConv
    A.CApi -> CApiConv
    A.CPrim -> PrimCallConv
    A.JavaScript -> JavaScriptCallConv

foreignSafety :: A.ForeignSafety -> Safety
foreignSafety safety =
  case safety of
    A.Safe -> PlaySafe
    A.Unsafe -> PlayRisky
    A.Interruptible -> PlayInterruptible

toGhcHsExpr :: A.Expr -> HsExpr GhcPs
toGhcHsExpr expr =
  case expr of
    A.ESourceSpan _ inner -> toGhcHsExpr inner
    A.EVar name -> variableExpr name
    A.EImplicitParam name -> HsIPVar noExtField (HsIPName (mkFastString (T.unpack (T.dropWhile (== '?') name))))
    A.ETypeSyntax _ ty -> HsEmbTy noAnn (toWcType ty)
    A.EInt value numeric raw -> integerExpr value numeric raw
    A.EFloat value floatTy raw -> floatExpr value floatTy raw
    A.EChar value _ -> HsLit noExtField (HsChar NoSourceText value)
    A.ECharHash value _ -> HsLit noExtField (HsCharPrim NoSourceText value)
    A.EString value raw -> HsLit noExtField (stringLit value raw)
    A.EStringHash value _ -> HsLit noExtField (HsStringPrim NoSourceText (BS.pack (T.unpack value)))
    A.EOverloadedLabel value _ -> HsOverLabel NoSourceText (mkFastString (T.unpack value))
    A.EQuasiQuote quoter body -> HsUntypedSplice noExtField (quasiQuote quoter body)
    A.EIf cond yes no -> HsIf noAnn (toGhcLHsExpr cond) (toGhcLHsExpr yes) (toGhcLHsExpr no)
    A.EMultiWayIf rhss -> HsMultiIf noAnn (nonEmpty (map toGRHS rhss))
    A.ELambdaPats pats body -> HsLam noAnn LamSingle (matchGroup [match (LamAlt LamSingle) pats (A.UnguardedRhs A.noSourceSpan body Nothing)])
    A.ELambdaCase alts -> HsLam noAnn LamCase (matchGroup (map (caseAltMatchWith (LamAlt LamCase)) alts))
    A.ELambdaCases alts -> HsLam noAnn LamCases (matchGroup (map (lambdaCasesAltMatchWith (LamAlt LamCases)) alts))
    A.EInfix lhs op rhs -> OpApp noExtField (toGhcLHsExpr lhs) (operatorExpr op) (toGhcLHsExpr rhs)
    A.EViewPat viewExpr rhs -> HsFunArr noExtField (HsUnannotated (EpArrow noAnn)) (toGhcLHsExpr viewExpr) (toGhcLHsExpr rhs)
    A.ENegate inner -> NegApp noAnn (toGhcLHsExpr inner) noSyntaxExpr
    A.ESectionL lhs op -> SectionL noExtField (toGhcLHsExpr lhs) (operatorExpr op)
    A.ESectionR op rhs -> SectionR noExtField (operatorExpr op) (toGhcLHsExpr rhs)
    A.ELetDecls decls body -> HsLet noAnn (localBinds decls) (toGhcLHsExpr body)
    A.ECase scrut alts -> HsCase noAnn (toGhcLHsExpr scrut) (matchGroup (map caseAltMatch alts))
    A.EDo stmts flavor -> HsDo noAnn (doFlavor flavor) (lA (doStmts stmts))
    A.EListComp body stmts -> HsDo noAnn ListComp (lA (compStmts body stmts))
    A.EListCompParallel body stmtss -> HsDo noAnn ListComp (lA (parCompStmts body stmtss))
    A.EArithSeq seq' -> ArithSeq noAnn Nothing (arithSeqInfo seq')
    A.ERecordCon con fields wildcard -> RecordCon recordAnn (lA (toRdrName con)) (recordBinds fields wildcard)
    A.ERecordUpd target fields | Just con <- recordConTarget target -> RecordCon recordAnn (lA con) (recordBinds fields False)
    A.ERecordUpd target fields -> RecordUpd recordAnn (toGhcLHsExpr target) (RegularRecUpdFields noExtField (map recordUpdField fields))
    A.EGetField base field -> HsGetField noExtField (toGhcLHsExpr base) (lA (dotField field))
    A.EGetFieldProjection fields -> HsProjection noAnn (nonEmpty (map dotField fields))
    A.ETypeSig inner ty -> ExprWithTySig noAnn (toGhcLHsExpr inner) (toSigWcType ty)
    A.EParen inner
      | A.EGetFieldProjection {} <- A.peelExprSourceSpan inner -> toGhcHsExpr inner
      | otherwise -> HsPar parAnn (toGhcLHsExpr inner)
    A.EList [] -> HsVar noExtField (lA (getRdrName nilDataCon))
    A.EList elems -> ExplicitList noAnn (map toGhcLHsExpr elems)
    A.ETuple flavor elems -> tupleExpr flavor elems
    A.EUnboxedSum altIdx arity inner -> ExplicitSum noAnn (altIdx + 1) arity (toGhcLHsExpr inner)
    A.ETypeApp inner ty -> HsAppType noAnn (toGhcLHsExpr inner) (toWcType ty)
    A.EApp fun arg -> HsApp noExtField (toGhcLHsExpr fun) (toGhcLHsExpr arg)
    A.ETHExpQuote body -> HsUntypedBracket noExtField (ExpBr noAnn (toGhcLHsExpr body))
    A.ETHTypedQuote body -> HsTypedBracket noAnn (toGhcLHsExpr body)
    A.ETHDeclQuote decls -> HsUntypedBracket noExtField (DecBrL noAnn (declGroup (toGhcLHsDecls decls)))
    A.ETHTypeQuote ty -> HsUntypedBracket noExtField (TypBr noAnn (toLHsType ty))
    A.ETHPatQuote pat -> HsUntypedBracket noExtField (PatBr noAnn (toLPat pat))
    A.ETHNameQuote quoted -> HsUntypedBracket noExtField (VarBr noAnn True (quotedExprName quoted))
    A.ETHTypeNameQuote ty -> HsUntypedBracket noExtField (VarBr noAnn False (quotedTypeName ty))
    A.ETHSplice body -> HsUntypedSplice noExtField (HsUntypedSpliceExpr noAnn (toGhcLHsExpr body))
    A.ETHTypedSplice body -> HsTypedSplice noExtField (HsTypedSpliceExpr noAnn (toGhcLHsExpr body))
    A.EProc pat cmd -> HsProc noAnn (toLPat pat) (lA (HsCmdTop noExtField (toLHsCmd cmd)))
    A.EStatic body -> HsStatic noAnn (toGhcLHsExpr body)
    A.EPragma pragma inner -> pragmaExpr pragma inner

toGhcLHsExpr :: A.Expr -> LHsExpr GhcPs
toGhcLHsExpr = lA . toGhcHsExpr

pragmaExpr :: A.Pragma -> A.Expr -> HsExpr GhcPs
pragmaExpr pragma inner =
  case A.pragmaType pragma of
    A.PragmaSCC label ->
      HsPragE noExtField (HsPragSCC noAnn (stringLiteral (maybe label T.pack (listToMaybe (stringLiterals label))))) (toGhcLHsExpr inner)
    _ -> toGhcHsExpr inner

-- | The raw text of a literal shows if it is a multiline string.
stringLit :: T.Text -> T.Text -> HsLit GhcPs
stringLit value raw
  | "\"\"\"" `T.isPrefixOf` raw = HsMultilineString NoSourceText string
  | otherwise = HsString NoSourceText string
  where
    string = mkFastString (T.unpack value)

stringLiteral :: T.Text -> StringLiteral
stringLiteral label =
  StringLiteral
    { sl_st = NoSourceText,
      sl_fs = mkFastString (T.unpack label),
      sl_tc = Nothing
    }

integerExpr :: Integer -> A.NumericType -> T.Text -> HsExpr GhcPs
integerExpr value numeric raw =
  case numeric of
    A.TInteger -> HsOverLit noExtField (mkHsIntegral (IL (sourceText raw) False value))
    A.TIntHash -> HsLit noExtField (HsIntPrim NoSourceText value)
    A.TWordHash -> HsLit noExtField (HsWordPrim NoSourceText value)
    A.TInt8Hash -> HsLit noExtField (HsInt8Prim NoSourceText value)
    A.TInt16Hash -> HsLit noExtField (HsInt16Prim NoSourceText value)
    A.TInt32Hash -> HsLit noExtField (HsInt32Prim NoSourceText value)
    A.TInt64Hash -> HsLit noExtField (HsInt64Prim NoSourceText value)
    A.TWord8Hash -> HsLit noExtField (HsWord8Prim NoSourceText value)
    A.TWord16Hash -> HsLit noExtField (HsWord16Prim NoSourceText value)
    A.TWord32Hash -> HsLit noExtField (HsWord32Prim NoSourceText value)
    A.TWord64Hash -> HsLit noExtField (HsWord64Prim NoSourceText value)

floatExpr :: A.FloatValue -> A.FloatType -> T.Text -> HsExpr GhcPs
floatExpr value floatTy raw =
  let lit = fractionalLit value raw
   in case floatTy of
        A.TFractional -> HsOverLit noExtField (mkHsFractional lit)
        A.TFloatHash -> HsLit noExtField (HsFloatPrim noExtField lit)
        A.TDoubleHash -> HsLit noExtField (HsDoublePrim noExtField lit)

-- | For a 'A.FloatRational', the number is the significand and the exponent is
-- 0. GHC does the same for a rational number of Template Haskell. The sign of
-- a 'A.FloatValue' comes from the text, because @-0.0@ has the mantissa 0.
fractionalLit :: A.FloatValue -> T.Text -> FractionalLit
fractionalLit (A.FloatRational number) raw =
  FL (sourceText raw) (number < 0) number 0 Base10
fractionalLit (A.FloatValue mantissa expo base) raw =
  FL (sourceText raw) ("-" `T.isPrefixOf` raw) (fromInteger mantissa) expo $
    case base of
      A.FloatBase2 -> Base2
      A.FloatBase10 -> Base10

tupleExpr :: A.TupleFlavor -> [Maybe A.Expr] -> HsExpr GhcPs
tupleExpr flavor elems =
  case elems of
    [] -> HsVar noExtField (lA (getRdrName (tupleDataCon (boxity flavor) 0)))
    _
      | all nullary elems -> HsVar noExtField (lA (getRdrName (tupleDataCon (boxity flavor) (length elems))))
      | otherwise -> ExplicitTuple tupleAnn (map tupArg elems) (boxity flavor)

tupArg :: Maybe A.Expr -> HsTupArg GhcPs
tupArg =
  maybe (Missing noAnn) (Present noExtField . toGhcLHsExpr)

nullary :: Maybe a -> Bool
nullary Nothing = True
nullary Just {} = False

operatorExpr :: A.Name -> LHsExpr GhcPs
operatorExpr = lA . variableExpr

-- | The parser of GHC has a special constructor for the name @_@ only. It has
-- an ordinary variable for a name such as @_x@.
variableExpr :: A.Name -> HsExpr GhcPs
variableExpr name
  | isNothing (A.nameQualifier name), A.nameText name == "_" = HsHole (HoleVar (lA (toRdrName name)))
  | otherwise = HsVar noExtField (lA (toRdrName name))

recordBinds :: [A.RecordField A.Expr] -> Bool -> HsRecordBinds GhcPs
recordBinds fields wildcard =
  HsRecFields noExtField (map recordField fields) (if wildcard then Just (lA (RecFieldsDotDot (length fields))) else Nothing)

recordField :: A.RecordField A.Expr -> LHsRecField GhcPs (LHsExpr GhcPs)
recordField (A.RecordField name value pun) =
  lA (HsFieldBind (Just noAnn) (lA (fieldOcc name)) (if pun then lA (HsVar noExtField (lA punName)) else toGhcLHsExpr value) pun)

recordUpdField :: A.RecordField A.Expr -> LHsRecUpdField GhcPs GhcPs
recordUpdField (A.RecordField name value pun) =
  lA (HsFieldBind (Just noAnn) (lA (fieldOcc name)) (if pun then lA (HsVar noExtField (lA punName)) else toGhcLHsExpr value) pun)

-- | The parser of GHC puts this name in the place of the value of a pun.
punName :: RdrName
punName = mkRdrUnqual (mkVarOcc "pun-right-hand-side")

recordConTarget :: A.Expr -> Maybe RdrName
recordConTarget expr =
  case expr of
    A.ESourceSpan _ inner -> recordConTarget inner
    A.EVar name
      | isConName name -> Just (toRdrName name)
      | otherwise -> Nothing
    A.EList [] -> Just (getRdrName nilDataCon)
    A.ETuple flavor [] -> Just (getRdrName (tupleDataCon (boxity flavor) 0))
    A.ETuple flavor elems | all nullary elems -> Just (getRdrName (tupleDataCon (boxity flavor) (length elems)))
    _ -> Nothing

isConName :: A.Name -> Bool
isConName name =
  case A.nameType name of
    A.NameConId -> True
    A.NameConSym -> True
    _ -> False

fieldOcc :: A.Name -> FieldOcc GhcPs
fieldOcc name = FieldOcc noExtField (lA (toRdrName name))

dotField :: A.Name -> DotFieldOcc GhcPs
dotField name = DotFieldOcc noAnn (lA (FieldLabelString (mkFastString (T.unpack (A.nameText name)))))

doFlavor :: A.DoFlavor -> HsDoFlavour
doFlavor flavor =
  case flavor of
    A.DoPlain -> DoExpr Nothing
    A.DoMdo -> MDoExpr Nothing
    A.DoQualified modName -> DoExpr (Just (mkModuleName (T.unpack modName)))
    A.DoQualifiedMdo modName -> MDoExpr (Just (mkModuleName (T.unpack modName)))

-- | The parser of GHC gives a 'BodyStmt' also for the last statement.
doStmts :: [A.DoStmt A.Expr] -> [ExprLStmt GhcPs]
doStmts = map toDoStmt

toDoStmt :: A.DoStmt A.Expr -> ExprLStmt GhcPs
toDoStmt stmt =
  lA $
    case stmt of
      A.DoSourceSpan _ inner -> unLoc (toDoStmt inner)
      A.DoBind pat body -> BindStmt noAnn (toLPat pat) (toGhcLHsExpr body)
      A.DoLetDecls decls -> LetStmt noAnn (localBinds decls)
      A.DoExpr body -> BodyStmt noExtField (toGhcLHsExpr body) noSyntaxExpr noSyntaxExpr
      A.DoRecStmt stmts ->
        RecStmt
          noAnn
          (lA (map toDoStmt stmts))
          []
          []
          noSyntaxExpr
          noSyntaxExpr
          noSyntaxExpr

compStmts :: A.Expr -> [A.CompStmt] -> [ExprLStmt GhcPs]
compStmts body stmts = compQualStmts stmts <> [lA (LastStmt noExtField (toGhcLHsExpr body) Nothing noSyntaxExpr)]

parCompStmts :: A.Expr -> [[A.CompStmt]] -> [ExprLStmt GhcPs]
parCompStmts body branches =
  [ lA $
      ParStmt
        noExtField
        (nonEmpty (map parBlock branches))
        parsedNoExpr
        noSyntaxExpr,
    lA (LastStmt noExtField (toGhcLHsExpr body) Nothing noSyntaxExpr)
  ]

parBlock :: [A.CompStmt] -> ParStmtBlock GhcPs GhcPs
parBlock stmts = ParStmtBlock noExtField (compQualStmts stmts) [] noSyntaxExpr

parsedNoExpr :: HsExpr GhcPs
parsedNoExpr = HsLit noExtField (HsString (SourceText "noExpr") (mkFastString "noExpr"))

compQualStmts :: [A.CompStmt] -> [ExprLStmt GhcPs]
compQualStmts = foldl step []
  where
    step acc stmt =
      case toCompStmt acc stmt of
        (converted, True) -> [converted]
        (converted, False) -> acc <> [converted]

toCompStmt :: [ExprLStmt GhcPs] -> A.CompStmt -> (ExprLStmt GhcPs, Bool)
toCompStmt previous stmt =
  let transformed stmt' = (lA stmt', True)
      plain stmt' = (lA stmt', False)
   in case stmt of
        A.CompSourceSpan _ inner -> toCompStmt previous inner
        A.CompGen pat expr -> plain (BindStmt noAnn (toLPat pat) (toGhcLHsExpr expr))
        A.CompGuard expr -> plain (BodyStmt noExtField (toGhcLHsExpr expr) noSyntaxExpr noSyntaxExpr)
        A.CompLetDecls decls -> plain (LetStmt noAnn (localBinds decls))
        A.CompThen expr -> transformed (transStmt ThenForm previous expr Nothing)
        A.CompThenBy usingExpr byExpr -> transformed (transStmt ThenForm previous usingExpr (Just byExpr))
        A.CompGroupUsing expr -> transformed (transStmt GroupForm previous expr Nothing)
        A.CompGroupByUsing byExpr usingExpr -> transformed (transStmt GroupForm previous usingExpr (Just byExpr))

transStmt :: TransForm -> [ExprLStmt GhcPs] -> A.Expr -> Maybe A.Expr -> StmtLR GhcPs GhcPs (LHsExpr GhcPs)
transStmt form previous usingExpr byExpr =
  TransStmt noAnn form previous [] (toGhcLHsExpr usingExpr) (toGhcLHsExpr <$> byExpr) noSyntaxExpr noSyntaxExpr parsedNoExpr

arithSeqInfo :: A.ArithSeq -> ArithSeqInfo GhcPs
arithSeqInfo seq' =
  case seq' of
    A.ArithSeqSourceSpan _ inner -> arithSeqInfo inner
    A.ArithSeqFrom from -> From (toGhcLHsExpr from)
    A.ArithSeqFromThen from next -> FromThen (toGhcLHsExpr from) (toGhcLHsExpr next)
    A.ArithSeqFromTo from to -> FromTo (toGhcLHsExpr from) (toGhcLHsExpr to)
    A.ArithSeqFromThenTo from next to -> FromThenTo (toGhcLHsExpr from) (toGhcLHsExpr next) (toGhcLHsExpr to)

toLPat :: A.Pattern -> LPat GhcPs
toLPat = lA . toPat

toPat :: A.Pattern -> Pat GhcPs
toPat pat =
  case pat of
    A.PSourceSpan _ inner -> toPat inner
    A.PVar name -> VarPat noExtField (lA (toRdrName (A.qualifyName Nothing name)))
    A.PTypeBinder binder -> unLoc (typeArgPat (tyVarBinderType binder))
    A.PTypeSyntax _ ty -> EmbTyPat noAnn (HsTP noExtField (toLHsType ty))
    A.PWildcard -> WildPat noExtField
    A.PLit lit -> litPat lit
    A.PQuasiQuote quoter body -> SplicePat noExtField (quasiQuote quoter body)
    A.PTuple flavor [] -> ConPat conPatAnn (lA (getRdrName (tupleDataCon (boxity flavor) 0))) (PrefixCon [])
    A.PTuple flavor pats -> TuplePat tupleAnn (map toLPat pats) (boxity flavor)
    A.PUnboxedSum altIdx arity inner -> SumPat noAnn (toLPat inner) (altIdx + 1) arity
    A.PList [] -> ConPat conPatAnn (lA (getRdrName nilDataCon)) (PrefixCon [])
    A.PList pats -> ListPat noAnn (map toLPat pats)
    A.PCon con tyArgs pats -> ConPat conPatAnn (lA (toRdrName con)) (PrefixCon (map typeArgPat tyArgs <> map toLPat pats))
    A.PBuiltinCon con tyArgs pats -> ConPat conPatAnn (lA (builtinConRdrName con)) (PrefixCon (map typeArgPat tyArgs <> map toLPat pats))
    A.PInfix lhs op rhs -> ConPat conPatAnn (lA (toRdrName op)) (InfixCon (toLPat lhs) (toLPat rhs))
    A.PView expr inner -> ViewPat noAnn (toGhcLHsExpr expr) (toLPat inner)
    A.POr alts -> orPat alts
    A.PAs name inner -> AsPat noAnn (lA (toRdrName (A.qualifyName Nothing name))) (toLPat inner)
    A.PStrict inner -> BangPat noAnn (toLPat inner)
    A.PIrrefutable inner -> LazyPat noAnn (toLPat inner)
    A.PNegLit lit -> negLitPat lit
    A.PNPlusK name lit -> nPlusKPat name lit
    A.PParen inner -> ParPat parAnn (toLPat inner)
    A.PRecord con fields wildcard ->
      ConPat conPatAnn (lA (toRdrName con)) (RecCon (HsRecFields noExtField (map patRecordField fields) (if wildcard then Just (lA (RecFieldsDotDot (length fields))) else Nothing)))
    A.PTypeSig inner ty -> SigPat noAnn (toLPat inner) (HsPS noAnn (toLHsType ty))
    A.PSplice expr -> SplicePat noExtField (HsUntypedSpliceExpr noAnn (toGhcLHsExpr expr))

-- | Convert an invisible type argument of a pattern.
typeArgPat :: A.Type -> LPat GhcPs
typeArgPat ty = lA (InvisPat (noAnn, SpecifiedSpec) (HsTP noExtField (toLHsType ty)))

-- | The type that has the same source text as the binder.
tyVarBinderType :: A.TyVarBinder -> A.Type
tyVarBinderType binder =
  case A.tyVarBinderKind binder of
    Nothing -> var
    Just kind -> A.TParen (A.TKindSig var kind)
  where
    var
      | A.tyVarBinderName binder == "_" = A.TWildcard
      | otherwise = A.TVar (A.mkUnqualifiedName A.NameVarId (A.tyVarBinderName binder))

-- | Convert an or-pattern.
orPat :: [A.Pattern] -> Pat GhcPs
orPat alts =
  case map toLPat alts of
    [] -> WildPat noExtField
    first : rest -> OrPat noExtField (first :| rest)

litPat :: A.Literal -> Pat GhcPs
litPat lit =
  case lit of
    A.LitSourceSpan _ inner -> litPat inner
    A.LitInt value numeric raw -> numLitPat value numeric raw
    A.LitFloat value floatTy raw -> floatLitPat value floatTy raw
    A.LitChar value _ -> LitPat noExtField (HsChar NoSourceText value)
    A.LitCharHash value _ -> LitPat noExtField (HsCharPrim NoSourceText value)
    A.LitString value raw -> LitPat noExtField (stringLit value raw)
    A.LitStringHash value _ -> LitPat noExtField (HsStringPrim NoSourceText (BS.pack (T.unpack value)))

negLitPat :: A.Literal -> Pat GhcPs
negLitPat lit =
  case A.peelLiteralSourceSpan lit of
    A.LitInt value A.TInteger raw -> NPat noAnn (lA (mkHsIntegral (IL (sourceText raw) False value))) (Just noSyntaxExpr) noSyntaxExpr
    A.LitFloat value A.TFractional raw -> NPat noAnn (lA (mkHsFractional (fractionalLit value raw))) (Just noSyntaxExpr) noSyntaxExpr
    other -> litPat other

nPlusKPat :: A.UnqualifiedName -> A.Literal -> Pat GhcPs
nPlusKPat name lit =
  case A.peelLiteralSourceSpan lit of
    A.LitInt value _ raw ->
      let overLit = mkHsIntegral (IL (sourceText raw) False value)
       in NPlusKPat noAnn (lA (toRdrName (A.qualifyName Nothing name))) (lA overLit) overLit noSyntaxExpr noSyntaxExpr
    other -> litPat other

numLitPat :: Integer -> A.NumericType -> T.Text -> Pat GhcPs
numLitPat value numeric raw =
  case numeric of
    A.TInteger -> NPat noAnn (lA (mkHsIntegral (IL (sourceText raw) False value))) Nothing noSyntaxExpr
    _ -> case integerExpr value numeric raw of
      HsLit _ lit -> LitPat noExtField lit
      _ -> NPat noAnn (lA (mkHsIntegral (mkIntegralLit value))) Nothing noSyntaxExpr

floatLitPat :: A.FloatValue -> A.FloatType -> T.Text -> Pat GhcPs
floatLitPat value floatTy raw =
  case floatExpr value floatTy raw of
    HsLit _ lit -> LitPat noExtField lit
    _ -> NPat noAnn (lA (mkHsFractional (fractionalLit value raw))) Nothing noSyntaxExpr

patRecordField :: A.RecordField A.Pattern -> LHsRecField GhcPs (LPat GhcPs)
patRecordField (A.RecordField name value pun) =
  lA (HsFieldBind (Just noAnn) (lA (fieldOcc name)) (if pun then lA (VarPat noExtField (lA punName)) else toLPat value) pun)

toLHsType :: A.Type -> LHsType GhcPs
toLHsType = lA . toHsType

toHsType :: A.Type -> HsType GhcPs
toHsType ty =
  case ty of
    A.TSourceSpan _ inner -> toHsType inner
    A.TVar name -> HsTyVar noAnn NotPromoted (lA (toRdrName (A.qualifyName Nothing name)))
    A.TCon name A.Promoted
      | Just elems <- promotedListNameElems name ->
          HsExplicitListTy (noAnn, noAnn, noAnn) IsPromoted elems
    A.TCon name A.Promoted
      | Just elems <- promotedTupleNameElems name ->
          HsExplicitTupleTy (noAnn, noAnn, noAnn) IsPromoted elems
    A.TCon name promotion -> HsTyVar noAnn (promotionFlag promotion) (lA (toRdrName name))
    A.TBuiltinCon builtin promotion -> builtinType builtin promotion
    A.TImplicitParam name inner -> HsIParamTy noAnn (lA (HsIPName (mkFastString (T.unpack (T.dropWhile (== '?') name))))) (toLHsType inner)
    A.TTypeLit lit -> HsTyLit noExtField (typeLit lit)
    A.TStar text -> HsStarTy noExtField (text == "★")
    A.TQuasiQuote quoter body -> HsSpliceTy noExtField (quasiQuote quoter body)
    -- GHC has no syntax for the erased existential.
    A.TExists {} -> HsTyVar noAnn NotPromoted (lA (mkRdrUnqual (mkTcOcc "UnsupportedExists")))
    A.TForall telescope body ->
      case splitTrailingKindSig body of
        Just (inner, kind) -> HsKindSig noAnn (lA (HsForAllTy noExtField (forallTele telescope) (toLHsType inner))) (toLHsType kind)
        _ -> HsForAllTy noExtField (forallTele telescope) (toLHsType body)
    A.TApp fun arg -> HsAppTy noExtField (toLHsType fun) (toLHsType arg)
    A.TTypeApp fun arg -> HsAppKindTy noAnn (toLHsType fun) (toLHsKindAppArg arg)
    A.TInfix lhs op promotion rhs -> HsOpTy noExtField (promotionFlag promotion) (toLHsType lhs) (lA (toRdrName op)) (toLHsType rhs)
    A.TFun arrow lhs rhs -> HsFunTy noExtField (multAnn arrow) (toLHsType lhs) (toLHsType rhs)
    A.TTuple flavor promotion elems ->
      case promotion of
        A.Promoted -> HsExplicitTupleTy (noAnn, noAnn, noAnn) IsPromoted (map toLHsPromotedCollectionElem elems)
        A.Unpromoted -> HsTupleTy noAnn (tupleSort flavor) (map toLHsType elems)
    A.TUnboxedSum elems -> HsSumTy noAnn (map toLHsType elems)
    A.TList promotion elems ->
      case promotion of
        A.Promoted -> HsExplicitListTy (noAnn, noAnn, noAnn) IsPromoted (map toLHsPromotedCollectionElem elems)
        A.Unpromoted | [elemTy] <- elems -> HsListTy noAnn (toLHsType elemTy)
        A.Unpromoted -> HsExplicitListTy (noAnn, noAnn, noAnn) NotPromoted (map toLHsType elems)
    A.TParen inner -> HsParTy parAnn (toLHsType inner)
    A.TKindSig inner kind -> HsKindSig noAnn (toLHsType inner) (toLHsType kind)
    A.TContext context body ->
      case splitTrailingKindSig body of
        Just (inner, kind) -> HsKindSig noAnn (lA (HsQualTy noExtField (toContext context) (toLHsType inner))) (toLHsType kind)
        _ -> HsQualTy noExtField (toContext context) (toLHsType body)
    A.TSplice expr -> HsSpliceTy noExtField (HsUntypedSpliceExpr noAnn (toGhcLHsExpr expr))
    A.TWildcard -> HsWildCardTy noAnn

splitTrailingKindSig :: A.Type -> Maybe (A.Type, A.Type)
splitTrailingKindSig ty =
  case A.peelTypeSourceSpan ty of
    A.TKindSig inner kind -> Just (inner, kind)
    A.TForall telescope body -> do
      (inner, kind) <- splitTrailingKindSig body
      Just (A.TForall telescope inner, kind)
    A.TContext context body -> do
      (inner, kind) <- splitTrailingKindSig body
      Just (A.TContext context inner, kind)
    _ -> Nothing

builtinType :: A.BuiltinCon -> A.TypePromotion -> HsType GhcPs
builtinType builtin promotion =
  case builtin of
    A.BuiltinTuple flavor arity
      | promoted -> HsTyVar noAnn IsPromoted (lA (getRdrName (tupleDataCon (boxity flavor) arity)))
      | otherwise -> HsTyVar noAnn NotPromoted (lA (getRdrName (tupleTyCon (boxity flavor) arity)))
    A.BuiltinArrow -> HsTyVar noAnn (promotionFlag promotion) (lA (getRdrName unrestrictedFunTyConName))
    A.BuiltinList
      | promoted -> HsExplicitListTy (noAnn, noAnn, noAnn) IsPromoted []
      | otherwise -> HsTyVar noAnn NotPromoted (lA (getRdrName listTyCon))
    A.BuiltinCons -> HsTyVar noAnn (promotionFlag promotion) (lA (mkRdrUnqual (mkDataOcc ":")))
  where
    promoted = promotion == A.Promoted

-- | The reader name of a built-in constructor in the term namespace.
builtinConRdrName :: A.BuiltinCon -> RdrName
builtinConRdrName con =
  case con of
    A.BuiltinTuple flavor arity -> getRdrName (tupleDataCon (boxity flavor) arity)
    A.BuiltinList -> getRdrName nilDataCon
    A.BuiltinCons -> getRdrName consDataCon
    A.BuiltinArrow -> getRdrName unrestrictedFunTyConName

toLHsKindAppArg :: A.Type -> LHsType GhcPs
toLHsKindAppArg ty =
  case A.peelTypeSourceSpan ty of
    -- GHC preserves parentheses around @*@ when it appears as an invisible
    -- kind argument.  For example, @f @*@ parses as an argument shaped like
    -- @HsParTy (HsStarTy ...)@, while ordinary @*@ in type position is just
    -- @HsStarTy@ under StarIsType.
    A.TStar {} -> lA (HsParTy parAnn (toLHsType ty))
    _ -> toLHsType ty

toLHsPromotedCollectionElem :: A.Type -> LHsType GhcPs
toLHsPromotedCollectionElem ty =
  case A.peelTypeSourceSpan ty of
    A.TParen inner -> toLHsPromotedCollectionElem inner
    _ -> toLHsType ty

typeLit :: A.TypeLiteral -> HsTyLit GhcPs
typeLit lit =
  case lit of
    A.TypeLitInteger value _ -> HsNumTy NoSourceText value
    A.TypeLitSymbol value _ -> HsStrTy NoSourceText (mkFastString (T.unpack value))
    A.TypeLitChar value _ -> HsCharTy NoSourceText value

promotedTupleNameElems :: A.Name -> Maybe [LHsType GhcPs]
promotedTupleNameElems name
  | isNothing (A.nameQualifier name),
    Just body <- T.stripPrefix "(" (A.nameText name),
    Just inner <- T.stripSuffix ")" body,
    "," `T.isInfixOf` inner =
      traverse promotedTupleNameElem (splitTopLevelCommas inner)
  | otherwise = Nothing

promotedListNameElems :: A.Name -> Maybe [LHsType GhcPs]
promotedListNameElems name
  | isNothing (A.nameQualifier name),
    Just body <- T.stripPrefix "[" (A.nameText name),
    Just inner <- T.stripSuffix "]" body =
      traverse promotedTupleNameElem (splitTopLevelCommas inner)
  | otherwise = Nothing

promotedTupleNameElem :: T.Text -> Maybe (LHsType GhcPs)
promotedTupleNameElem raw =
  let text = T.strip raw
   in case text of
        "*" -> Just (lA (HsStarTy noExtField False))
        _
          | Just value <- decimalTypeName text ->
              Just (lA (HsTyLit noExtField (HsNumTy NoSourceText value)))
          | Just value <- stringTypeName text ->
              Just (lA (HsTyLit noExtField (HsStrTy NoSourceText (mkFastString (T.unpack value)))))
          | Just op <- T.stripPrefix "(" text >>= T.stripSuffix ")" ->
              Just (lA (HsTyVar noAnn NotPromoted (lA (qualifiedSymbolTextRdrName op))))
          | T.null text -> Nothing
          | otherwise ->
              Just (lA (HsTyVar noAnn NotPromoted (lA (toRdrName (A.nameFromText text)))))

splitTopLevelCommas :: T.Text -> [T.Text]
splitTopLevelCommas input =
  reverse (current : parts)
  where
    (_, current, parts) = T.foldl' step (0 :: Int, "", []) input
    step (depth, acc, done) char =
      case char of
        '(' -> (depth + 1, T.snoc acc char, done)
        ')' -> (max 0 (depth - 1), T.snoc acc char, done)
        ',' | depth == 0 -> (depth, "", acc : done)
        _ -> (depth, T.snoc acc char, done)

toWcType :: A.Type -> LHsWcType GhcPs
toWcType ty = HsWC noExtField (toLHsType ty)

toSigWcType :: A.Type -> LHsSigWcType GhcPs
toSigWcType ty =
  case ty of
    A.TSourceSpan _ inner -> toSigWcType inner
    A.TForall (A.ForallTelescope A.ForallInvisible binders) body ->
      HsWC noExtField (lA (HsSig noExtField (HsOuterExplicit noAnn (map toInvisibleTyVarBndr binders)) (toLHsType body)))
    _ ->
      HsWC noExtField (lA (HsSig noExtField (HsOuterImplicit noExtField) (toLHsType ty)))

forallTele :: A.ForallTelescope -> HsForAllTelescope GhcPs
forallTele (A.ForallTelescope visibility binders) =
  case visibility of
    A.ForallVisible -> HsForAllVis noAnn (map (toTyVarBndr ()) binders)
    A.ForallInvisible -> HsForAllInvis noAnn (map toInvisibleTyVarBndr binders)

toInvisibleTyVarBndr :: A.TyVarBinder -> LHsTyVarBndr Specificity GhcPs
toInvisibleTyVarBndr binder =
  toTyVarBndr specificity binder
  where
    specificity =
      case A.tyVarBinderSpecificity binder of
        A.TyVarBInferred -> InferredSpec
        A.TyVarBSpecified -> SpecifiedSpec

toTyVarBndr :: flag -> A.TyVarBinder -> LHsTyVarBndr flag GhcPs
toTyVarBndr flag binder =
  lA (HsTvb noAnn flag variable kind)
  where
    variable
      | A.tyVarBinderName binder == "_" = HsBndrWildCard noAnn
      | otherwise = HsBndrVar noExtField (lA (mkRdrUnqual (mkVarOcc (T.unpack (A.tyVarBinderName binder)))))
    kind = maybe (HsBndrNoKind noExtField) (HsBndrKind noExtField . toLHsType) (A.tyVarBinderKind binder)

multAnn :: A.ArrowKind -> HsMultAnn GhcPs
multAnn arrow =
  case arrow of
    A.ArrowUnrestricted -> HsUnannotated EpPatBind
    A.ArrowLinear -> HsLinearAnn noAnn
    A.ArrowExplicit ty -> HsExplicitMult (noAnn, EpPatBind) (toLHsType ty)

-- | A local binding group that consists entirely of @?x = e@ implicit
-- parameter bindings is represented by GHC as 'HsIPBinds' rather than
-- 'HsValBinds' (implicit parameter bindings and ordinary bindings can never
-- be mixed in the same group). A mixed group -- which 'aihc-parser' accepts
-- but GHC does not -- falls back to the ordinary conversion.
localBinds :: [A.Decl] -> HsLocalBinds GhcPs
localBinds decls
  | not (null decls), all isImplicitParamDecl decls = ipLocalBinds decls
  | otherwise =
      let (binds, sigs, _, _, _, _) = bindingGroup (filter isBindOrSig (toGhcLHsDecls decls))
       in HsValBinds noAnn (ValBinds NoAnnSortKey binds sigs)
  where
    isBindOrSig decl =
      case unLoc decl of
        ValD {} -> True
        SigD {} -> True
        _ -> False

whereBinds :: Maybe [A.Decl] -> HsLocalBinds GhcPs
whereBinds = maybe (EmptyLocalBinds noExtField) localBinds

isImplicitParamDecl :: A.Decl -> Bool
isImplicitParamDecl decl =
  case A.peelDeclSourceSpan decl of
    A.DeclImplicitParam {} -> True
    _ -> False

ipLocalBinds :: [A.Decl] -> HsLocalBinds GhcPs
ipLocalBinds decls = HsIPBinds noAnn (IPBinds noExtField (map toIPBind decls))

-- | Convert a single @?x = e@ decl to a GHC 'IPBind'. Any (non-standard,
-- compatibility-only) @where@ clause on the binding has no GHC counterpart
-- and is dropped -- see 'implicitParamBind'. Only called on decls already
-- confirmed by 'isImplicitParamDecl' to be 'A.DeclImplicitParam'.
toIPBind :: A.Decl -> LIPBind GhcPs
toIPBind decl =
  case A.peelDeclSourceSpan decl of
    A.DeclImplicitParam name expr _whereDecls ->
      lA (IPBind noAnn (lA (HsIPName (mkFastString (T.unpack (T.dropWhile (== '?') name))))) (toGhcLHsExpr expr))
    _ -> error "aihc-parser-compat: toIPBind: expected DeclImplicitParam"

valueBind :: A.ValueDecl -> HsBind GhcPs
valueBind value =
  case value of
    A.FunctionBind name matches ->
      FunBind noExtField (lA funName) (matchGroup (map (functionMatch name) matches))
      where
        funName = toRdrName (A.qualifyName Nothing name)
    A.PatternBind A.NoMultiplicityTag pat rhs
      | Just name <- varPatName pat ->
          let funName = toRdrName (A.qualifyName Nothing name)
           in FunBind noExtField (lA funName) (matchGroup [match (FunRhs (lA funName) Prefix NoSrcStrict noAnn) [] rhs])
    A.PatternBind A.NoMultiplicityTag pat rhs
      | Just name <- strictVarPatName pat ->
          let funName = toRdrName (A.qualifyName Nothing name)
           in FunBind noExtField (lA funName) (matchGroup [match (FunRhs (lA funName) Prefix SrcStrict noAnn) [] rhs])
    A.PatternBind multiplicity pat rhs ->
      PatBind noExtField (toLPat pat) (patMult multiplicity) (grhss rhs)

-- | Convert a @?x = e@ implicit-parameter binding into a plain GHC 'FunBind'
-- on the (lexically @?@-prefixed) name. @ghc-lib-parser@ has no top-level
-- 'HsDecl' shape for implicit parameters (they only occur inside @let@\/@where@
-- as 'IPBind'), so this mirrors the previous representation of @?x = e@ as an
-- ordinary binding for structural comparisons.
implicitParamBind :: T.Text -> A.Expr -> Maybe [A.Decl] -> HsBind GhcPs
implicitParamBind name expr whereDecls =
  let funName = toRdrName (A.qualifyName Nothing (A.mkUnqualifiedName A.NameVarId name))
   in FunBind
        noExtField
        (lA funName)
        ( matchGroup
            [match (FunRhs (lA funName) Prefix NoSrcStrict noAnn) [] (A.UnguardedRhs A.noSourceSpan expr whereDecls)]
        )

varPatName :: A.Pattern -> Maybe A.UnqualifiedName
varPatName pat =
  case pat of
    A.PSourceSpan _ inner -> varPatName inner
    A.PVar name -> Just name
    _ -> Nothing

strictVarPatName :: A.Pattern -> Maybe A.UnqualifiedName
strictVarPatName pat =
  case pat of
    A.PSourceSpan _ inner -> strictVarPatName inner
    A.PStrict inner ->
      case inner of
        A.PSourceSpan _ inner' -> strictVarPatName (A.PStrict inner')
        A.PVar name -> Just name
        _ -> Nothing
    _ -> Nothing

functionMatch :: A.BinderName -> A.Match -> Match GhcPs (LHsExpr GhcPs)
functionMatch name (A.Match _ headForm pats rhs) =
  Match noExtField FunRhs {mc_fun = lA (toRdrName (A.qualifyName Nothing name)), mc_fixity = fixity, mc_strictness = NoSrcStrict, mc_an = noAnn} (lA (map toLPat pats)) (grhss rhs)
  where
    fixity =
      case headForm of
        A.MatchHeadPrefix -> Prefix
        A.MatchHeadInfix -> Infix

caseAltMatch :: A.CaseAlt A.Expr -> Match GhcPs (LHsExpr GhcPs)
caseAltMatch = caseAltMatchWith CaseAlt

caseAltMatchWith :: HsMatchContext (LIdP GhcPs) -> A.CaseAlt A.Expr -> Match GhcPs (LHsExpr GhcPs)
caseAltMatchWith context (A.CaseAlt _ pat rhs) = match context [pat] rhs

lambdaCasesAltMatchWith :: HsMatchContext (LIdP GhcPs) -> A.LambdaCaseAlt -> Match GhcPs (LHsExpr GhcPs)
lambdaCasesAltMatchWith context (A.LambdaCaseAlt _ pats rhs) = match context pats rhs

match :: HsMatchContext (LIdP GhcPs) -> [A.Pattern] -> A.Rhs A.Expr -> Match GhcPs (LHsExpr GhcPs)
match context pats rhs =
  Match noExtField context (lA (map toLPat pats)) (grhss rhs)

matchGroup :: [Match GhcPs (LHsExpr GhcPs)] -> MatchGroup GhcPs (LHsExpr GhcPs)
matchGroup matches =
  MG FromSource (lA (map lA matches))

grhss :: A.Rhs A.Expr -> GRHSs GhcPs (LHsExpr GhcPs)
grhss rhs =
  case rhs of
    A.UnguardedRhs _ body whereDecls ->
      GRHSs emptyComments (lA (GRHS noAnn [] (toGhcLHsExpr body)) :| []) (whereBinds whereDecls)
    A.GuardedRhss _ rhss whereDecls ->
      GRHSs emptyComments (nonEmpty (map toGRHS rhss)) (whereBinds whereDecls)

toGRHS :: A.GuardedRhs A.Expr -> LGRHS GhcPs (LHsExpr GhcPs)
toGRHS (A.GuardedRhs _ guards body) =
  lA (GRHS noAnn (map guardStmt guards) (toGhcLHsExpr body))

guardStmt :: A.GuardQualifier -> GuardLStmt GhcPs
guardStmt guard =
  lA $
    case guard of
      A.GuardSourceSpan _ inner -> unLoc (guardStmt inner)
      A.GuardExpr expr -> BodyStmt noExtField (toGhcLHsExpr expr) noSyntaxExpr noSyntaxExpr
      A.GuardPat pat expr -> BindStmt noAnn (toLPat pat) (toGhcLHsExpr expr)
      A.GuardLet decls -> LetStmt noAnn (localBinds decls)

patMult :: A.MultiplicityTag -> HsMultAnn GhcPs
patMult tag =
  case tag of
    A.NoMultiplicityTag -> HsUnannotated EpPatBind
    A.LinearMultiplicityTag -> HsLinearAnn noAnn
    A.ExplicitMultiplicityTag ty -> HsExplicitMult (noAnn, EpPatBind) (toLHsType ty)

toLHsCmd :: A.Cmd -> LHsCmd GhcPs
toLHsCmd = lA . toHsCmd

toHsCmd :: A.Cmd -> HsCmd GhcPs
toHsCmd cmd =
  case cmd of
    A.CmdSourceSpan _ inner -> toHsCmd inner
    A.CmdArrApp lhs appTy rhs -> HsCmdArrApp (NormalSyntax, EpaSpan noSrcSpan) (toGhcLHsExpr lhs) (toGhcLHsExpr rhs) (arrAppType appTy) True
    A.CmdInfix lhs op rhs -> HsCmdArrForm noAnn (operatorExpr op) Infix [cmdTop lhs, cmdTop rhs]
    A.CmdDo stmts -> HsCmdDo noAnn (lA (cmdDoStmts stmts))
    A.CmdIf cond yes no -> HsCmdIf noAnn noSyntaxExpr (toGhcLHsExpr cond) (toLHsCmd yes) (toLHsCmd no)
    A.CmdCase scrut alts -> HsCmdCase noAnn (toGhcLHsExpr scrut) (cmdMatchGroup (map cmdCaseAltMatch alts))
    A.CmdLet decls body -> HsCmdLet noAnn (localBinds decls) (toLHsCmd body)
    A.CmdLam pats body -> HsCmdLam noAnn LamSingle (cmdMatchGroup [cmdMatch (LamAlt LamSingle) pats (A.UnguardedRhs A.noSourceSpan body Nothing)])
    A.CmdApp fun arg -> HsCmdApp noExtField (toLHsCmd fun) (toGhcLHsExpr arg)
    A.CmdPar inner -> HsCmdPar parAnn (toLHsCmd inner)
    A.CmdArrForm op args -> HsCmdArrForm noAnn (toGhcLHsExpr op) Prefix (map cmdTop args)

cmdTop :: A.Cmd -> LHsCmdTop GhcPs
cmdTop cmd = lA (HsCmdTop noExtField (toLHsCmd cmd))

arrAppType :: A.ArrAppType -> HsArrAppType
arrAppType appTy =
  case appTy of
    A.HsFirstOrderApp -> HsFirstOrderApp
    A.HsHigherOrderApp -> HsHigherOrderApp

cmdDoStmts :: [A.DoStmt A.Cmd] -> [CmdLStmt GhcPs]
cmdDoStmts = map toCmdDoStmt

toCmdDoStmt :: A.DoStmt A.Cmd -> CmdLStmt GhcPs
toCmdDoStmt stmt =
  lA $
    case stmt of
      A.DoSourceSpan _ inner -> unLoc (toCmdDoStmt inner)
      A.DoBind pat body -> BindStmt noAnn (toLPat pat) (toLHsCmd body)
      A.DoLetDecls decls -> LetStmt noAnn (localBinds decls)
      A.DoExpr body -> BodyStmt noExtField (toLHsCmd body) noSyntaxExpr noSyntaxExpr
      A.DoRecStmt stmts ->
        RecStmt
          noAnn
          (lA (map toCmdDoStmt stmts))
          []
          []
          noSyntaxExpr
          noSyntaxExpr
          noSyntaxExpr

cmdCaseAltMatch :: A.CaseAlt A.Cmd -> Match GhcPs (LHsCmd GhcPs)
cmdCaseAltMatch (A.CaseAlt _ pat rhs) = cmdMatch CaseAlt [pat] rhs

cmdMatch :: HsMatchContext (LIdP GhcPs) -> [A.Pattern] -> A.Rhs A.Cmd -> Match GhcPs (LHsCmd GhcPs)
cmdMatch context pats rhs =
  Match noExtField context (lA (map toLPat pats)) (cmdGrhss rhs)

cmdMatchGroup :: [Match GhcPs (LHsCmd GhcPs)] -> MatchGroup GhcPs (LHsCmd GhcPs)
cmdMatchGroup matches =
  MG FromSource (lA (map lA matches))

cmdGrhss :: A.Rhs A.Cmd -> GRHSs GhcPs (LHsCmd GhcPs)
cmdGrhss rhs =
  case rhs of
    A.UnguardedRhs _ body whereDecls ->
      GRHSs emptyComments (lA (GRHS noAnn [] (toLHsCmd body)) :| []) (whereBinds whereDecls)
    A.GuardedRhss _ rhss whereDecls ->
      GRHSs emptyComments (nonEmpty (map cmdGRHS rhss)) (whereBinds whereDecls)

cmdGRHS :: A.GuardedRhs A.Cmd -> LGRHS GhcPs (LHsCmd GhcPs)
cmdGRHS (A.GuardedRhs _ guards body) =
  lA (GRHS noAnn (map guardStmt guards) (toLHsCmd body))

quotedExprName :: A.Expr -> LIdP GhcPs
quotedExprName expr =
  case A.peelExprSourceSpan expr of
    A.EVar name -> lA (toRdrName name)
    A.EList [] -> lA (getRdrName nilDataCon)
    A.ETuple flavor elems -> lA (getRdrName (tupleDataCon (boxity flavor) (length elems)))
    _ -> lA (mkRdrUnqual (mkVarOcc "unsupportedQuote"))

quotedTypeName :: A.Type -> LIdP GhcPs
quotedTypeName ty =
  case A.peelTypeSourceSpan ty of
    A.TCon name _ -> lA (toRdrName name)
    A.TBuiltinCon builtin _ ->
      lA $
        case builtin of
          A.BuiltinTuple flavor arity -> getRdrName (tupleTyCon (boxity flavor) arity)
          A.BuiltinArrow -> getRdrName unrestrictedFunTyConName
          A.BuiltinList -> getRdrName listTyCon
          A.BuiltinCons -> getRdrName consDataCon
    A.TTuple flavor _ elems -> lA (getRdrName (tupleTyCon (boxity flavor) (length elems)))
    _ -> lA (mkRdrUnqual (mkDataOcc "UnsupportedQuote"))

toRdrName :: A.Name -> RdrName
toRdrName name =
  let occ = case A.nameType name of
        A.NameVarId -> mkVarOcc
        A.NameVarSym -> mkVarOcc
        A.NameConId -> mkDataOcc
        A.NameConSym -> mkDataOcc
      local = occ (T.unpack (A.nameText name))
   in case A.nameQualifier name of
        Nothing -> mkRdrUnqual local
        Just qualifier -> mkRdrQual (mkModuleName (T.unpack qualifier)) local

qualifiedSymbolTextRdrName :: T.Text -> RdrName
qualifiedSymbolTextRdrName text =
  case qualifiedSymbolTextParts text of
    Just (qualifier, symbol) -> mkRdrQual (mkModuleName (T.unpack qualifier)) (symbolicOcc symbol)
    Nothing -> mkRdrUnqual (symbolicOcc text)

qualifiedSymbolTextParts :: T.Text -> Maybe (T.Text, T.Text)
qualifiedSymbolTextParts text =
  listToMaybe $
    reverse
      [ (qualifier, symbol)
      | (qualifier, rest) <- T.breakOnAll "." text,
        let symbol = T.drop 1 rest,
        isModulePathText qualifier,
        isSymbolicNameText symbol
      ]

isModulePathText :: T.Text -> Bool
isModulePathText text =
  case T.splitOn "." text of
    [] -> False
    segments -> all isModuleSegmentText segments

isModuleSegmentText :: T.Text -> Bool
isModuleSegmentText text =
  case T.uncons text of
    Just (char, rest) -> isConIdentifierStartChar char && T.all isIdentChar rest
    Nothing -> False

isIdentChar :: Char -> Bool
isIdentChar char = isIdentifierStartChar char || isIdentifierNumberChar char || char == '\''

isIdentifierStartChar :: Char -> Bool
isIdentifierStartChar char = char == '_' || generalCategory char == LowercaseLetter || isConIdentifierStartChar char

isConIdentifierStartChar :: Char -> Bool
isConIdentifierStartChar char = generalCategory char `elem` [UppercaseLetter, TitlecaseLetter]

isIdentifierNumberChar :: Char -> Bool
isIdentifierNumberChar char =
  generalCategory char
    `elem` [ DecimalNumber,
             LetterNumber,
             OtherNumber,
             NonSpacingMark,
             SpacingCombiningMark
           ]

symbolicOcc :: T.Text -> OccName
symbolicOcc text
  | Just (':', _) <- T.uncons text = mkDataOcc (T.unpack text)
  | otherwise = mkVarOcc (T.unpack text)

isSymbolicNameText :: T.Text -> Bool
isSymbolicNameText text =
  case T.uncons text of
    Just (':', _) -> True
    Just (char, _) -> not (isIdentifierStartChar char || char == '\'')
    Nothing -> False

decimalTypeName :: T.Text -> Maybe Integer
decimalTypeName text =
  case TR.decimal text of
    Right (value, "") -> Just value
    _ -> Nothing

stringTypeName :: T.Text -> Maybe T.Text
stringTypeName text =
  T.stripPrefix "\"" text >>= T.stripSuffix "\""

boxity :: A.TupleFlavor -> Boxity
boxity flavor =
  case flavor of
    A.Boxed -> Boxed
    A.Unboxed -> Unboxed

tupleSort :: A.TupleFlavor -> HsTupleSort
tupleSort flavor =
  case flavor of
    A.Boxed -> HsBoxedOrConstraintTuple
    A.Unboxed -> HsUnboxedTuple

promotionFlag :: A.TypePromotion -> PromotionFlag
promotionFlag promotion =
  case promotion of
    A.Unpromoted -> NotPromoted
    A.Promoted -> IsPromoted

sourceText :: T.Text -> SourceText
sourceText = SourceText . mkFastString . T.unpack

lA :: (HasAnnotation e) => a -> GenLocated e a
lA = noLocA

recordAnn :: (Maybe (EpToken "{"), Maybe (EpToken "}"))
recordAnn = (Just noAnn, Just noAnn)

conPatAnn :: (Maybe (EpToken "{"), Maybe (EpToken "}"))
conPatAnn = (Nothing, Nothing)

parAnn :: (EpToken "(", EpToken ")")
parAnn = (noAnn, noAnn)

tupleAnn :: (EpaLocation, EpaLocation)
tupleAnn = (EpaSpan noSrcSpan, EpaSpan noSrcSpan)

nonEmpty :: [a] -> NonEmpty a
nonEmpty [] = error "aihc-parser-compat: expected a non-empty list"
nonEmpty (x : xs) = x :| xs
