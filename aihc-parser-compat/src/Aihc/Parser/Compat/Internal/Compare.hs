{-# LANGUAGE ExistentialQuantification #-}
{-# LANGUAGE ScopedTypeVariables #-}
{-# LANGUAGE TypeApplications #-}

-- | A comparison of two GHC syntax trees that ignores the layout of the source.
--
-- The comparison uses the 'Data' instances of GHC. Thus it examines each field
-- of each constructor, also the fields that a later GHC adds.
--
-- Some types of GHC, such as 'FastString' and @OccName@, have a 'Data' instance
-- that hides the value. Two such values always look equal to generic code. This
-- module has a comparison for each of these types that it knows. For all others,
-- the result is 'NotComparable', and not an incorrect \"equal\".
module Aihc.Parser.Compat.Internal.Compare
  ( AstDifference (..),
    AstMismatch (..),
    ghcAstDifference,
    formatAstDifference,
  )
where

import Control.Applicative ((<|>))
import Data.ByteString (ByteString)
import Data.Data (Data (..), DataRep (..), TypeRep, cast, dataTypeRep, gmapQ, showConstr, toConstr, tyConModule, tyConName, typeOf, typeRep, typeRepArgs, typeRepTyCon)
import Data.Foldable (asum)
import Data.List (intercalate, isPrefixOf)
import Data.Proxy (Proxy (..))
import GHC.Data.FastString (FastString)
import GHC.Hs (GhcPs, HsDecl (..), HsDoFlavour (..), LHsDecl, LSig, ModuleName, Sig (..), moduleNameString)
import GHC.Types.Name.Occurrence (OccName, occNameString)
import GHC.Types.Name.Reader (RdrName, isQual_maybe, rdrNameOcc)
import GHC.Types.SrcLoc (unLoc)
import GHC.Unit.Module.Warnings (WarningTxt (..))

-- | The first difference between two syntax trees.
data AstDifference = AstDifference
  { -- | The constructors from the root to the difference.
    differencePath :: [String],
    differenceMismatch :: AstMismatch
  }
  deriving (Eq, Show)

-- | What is different. The value of the first tree comes first.
data AstMismatch
  = -- | The names of two constructors of one type.
    DifferentConstructors String String
  | -- | The name of a type, and two values of the type. The values can contain
    -- text of the source.
    DifferentValues String String String
  | -- | The lengths of two lists.
    DifferentLengths Int Int
  | -- | The name of a type that the comparison does not know.
    NotComparable String
  deriving (Eq, Show)

-- | Describe a difference. The text has only constructors, types, and lengths,
-- and no text of the source. Thus two inputs that show the same defect
-- usually have the same description. The first two arguments are the names of
-- the trees.
formatAstDifference :: String -> String -> AstDifference -> String
formatAstDifference left right (AstDifference path mismatch) =
  place <> ": " <> description
  where
    place =
      case path of
        [] -> "the root"
        _ -> intercalate " > " (drop (length path - 4) path)
    description =
      case mismatch of
        DifferentConstructors l r -> left <> " has " <> l <> ", " <> right <> " has " <> r
        DifferentValues ty _ _ -> "a different " <> ty
        DifferentLengths l r -> (if l > r then right else left) <> " has fewer elements"
        NotComparable ty -> "the comparison does not know the type " <> ty

-- | Find the first difference between two syntax trees.
--
-- The comparison ignores source locations, exact-print annotations, and the
-- source text of literals and pragmas. It also ignores these parts, because
-- the syntax tree of @aihc-parser@ has only their raw text:
--
-- * The signatures and the declarations that are pragmas, apart from @RULES@.
-- * The category and the text of a @WARNING@ or a @DEPRECATED@ pragma.
--
-- The name space of a name is not part of the comparison. The position in the
-- tree gives it.
ghcAstDifference :: (Data a) => a -> a -> Maybe AstDifference
ghcAstDifference = differenceAt []

data SomeData = forall a. (Data a) => SomeData a

-- | The path is in reverse order.
differenceAt :: (Data a) => [String] -> a -> a -> Maybe AstDifference
differenceAt path left right
  | isIgnoredType (typeOf left) = Nothing
  | Just result <- knownDifference path left right = result
  | isListType (typeOf left) = listDifference path (someElements left) (someElements right)
  | otherwise =
      case dataTypeRep (dataTypeOf left) of
        NoRep -> found path (NotComparable (show (typeOf left)))
        AlgRep _
          | leftCon == rightCon ->
              asum (zipWith (someDifference (pathWith leftCon path)) (gmapQ SomeData left) (gmapQ SomeData right))
        _
          | leftCon == rightCon -> Nothing
          | otherwise -> found path (constructorMismatch leftCon rightCon)
  where
    leftCon = showConstr (toConstr left)
    rightCon = showConstr (toConstr right)
    constructorMismatch l r =
      case dataTypeRep (dataTypeOf left) of
        AlgRep _ -> DifferentConstructors l r
        _ -> DifferentValues (show (typeOf left)) l r

someDifference :: [String] -> SomeData -> SomeData -> Maybe AstDifference
someDifference path (SomeData left) (SomeData right) =
  case cast right of
    Just right' -> differenceAt path left right'
    Nothing -> found path (DifferentConstructors (show (typeOf left)) (show (typeOf right)))

found :: [String] -> AstMismatch -> Maybe AstDifference
found path mismatch = Just (AstDifference (reverse path) mismatch)

-- | Add a constructor to the path. The constructors of locations, optional
-- values, and tuples do not help to find the position.
pathWith :: String -> [String] -> [String]
pathWith con path
  | con `elem` ["L", "Just", ":|"] || "(," `isPrefixOf` con = path
  | otherwise = con : path

-- | The elements come before the lengths. Thus the result is the most
-- specific difference.
listDifference :: [String] -> [SomeData] -> [SomeData] -> Maybe AstDifference
listDifference path left right =
  asum (zipWith (someDifference path) left right)
    <|> if leftLength == rightLength
      then Nothing
      else found path (DifferentLengths leftLength rightLength)
  where
    leftLength = length left
    rightLength = length right

someElements :: (Data a) => a -> [SomeData]
someElements value =
  case gmapQ SomeData value of
    [element, SomeData rest] -> element : someElements rest
    _ -> []

-- | The comparison of the types that need special treatment. 'Nothing' is for
-- all other types.
knownDifference :: forall a. (Data a) => [String] -> a -> a -> Maybe (Maybe AstDifference)
knownDifference path left right =
  asum
    [ value "name" (\name -> (moduleNameString . fst <$> isQual_maybe name, occNameString (rdrNameOcc name)) :: (Maybe String, String)) (Proxy @RdrName),
      value "name" occNameString (Proxy @OccName),
      value "module name" moduleNameString (Proxy @ModuleName),
      value "string" id (Proxy @FastString),
      value "string" id (Proxy @ByteString),
      list (Proxy @(LHsDecl GhcPs)) (not . isOpaqueDecl),
      list (Proxy @(LSig GhcPs)) (not . isOpaqueSig . unLoc),
      warning,
      comprehension
    ]
  where
    value :: forall b c. (Data b, Eq c, Show c) => String -> (b -> c) -> Proxy b -> Maybe (Maybe AstDifference)
    value ty view _ = do
      l <- view <$> (cast left :: Maybe b)
      r <- view <$> (cast right :: Maybe b)
      pure (if l == r then Nothing else found path (DifferentValues ty (show l) (show r)))

    list :: forall b. (Data b) => Proxy b -> (b -> Bool) -> Maybe (Maybe AstDifference)
    list _ keep = do
      l <- cast left :: Maybe [b]
      r <- cast right :: Maybe [b]
      pure (listDifference path (SomeData <$> filter keep l) (SomeData <$> filter keep r))

    warning = do
      l <- warningName <$> (cast left :: Maybe (WarningTxt GhcPs))
      r <- warningName <$> (cast right :: Maybe (WarningTxt GhcPs))
      pure (if l == r then Nothing else found path (DifferentConstructors l r))

    -- Only the extension @MonadComprehensions@ selects the constructor, and
    -- the syntax tree of @aihc-parser@ does not have it.
    comprehension = do
      l <- cast left
      r <- cast right
      if isComprehension l && isComprehension r then pure Nothing else Nothing

    isComprehension flavour =
      case flavour of
        ListComp -> True
        MonadComp -> True
        _ -> False

    warningName :: WarningTxt GhcPs -> String
    warningName text =
      case text of
        WarningTxt {} -> "WarningTxt"
        DeprecatedTxt {} -> "DeprecatedTxt"

-- | The declarations that @aihc-parser@ keeps as raw text.
isOpaqueDecl :: LHsDecl GhcPs -> Bool
isOpaqueDecl decl =
  case unLoc decl of
    SigD _ sig -> isOpaqueSig sig
    WarningD {} -> True
    AnnD {} -> True
    _ -> False

-- | The signatures that @aihc-parser@ keeps as raw text.
isOpaqueSig :: Sig GhcPs -> Bool
isOpaqueSig sig =
  case sig of
    InlineSig {} -> True
    SpecSig {} -> True
    SpecSigE {} -> True
    SpecInstSig {} -> True
    MinimalSig {} -> True
    SCCFunSig {} -> True
    CompleteMatchSig {} -> True
    _ -> False

isListType :: TypeRep -> Bool
isListType rep = typeRepTyCon rep == typeRepTyCon (typeRep (Proxy @[()]))

-- | 'True' for the types of locations, annotations, and source text, and for an
-- optional value, a list, or a tuple of only such types.
isIgnoredType :: TypeRep -> Bool
isIgnoredType rep =
  isIgnoredTyCon
    || (isContainer && not (null args) && all isIgnoredType args)
  where
    tyCon = typeRepTyCon rep
    args = typeRepArgs rep
    name = tyConName tyCon
    moduleOf = tyConModule tyCon
    isIgnoredTyCon =
      moduleOf == "GHC.Parser.Annotation"
        || name `elem` ["SrcSpan", "EpaLocation'", "SourceText", "BracketAnn"]
        || ("GHC.Hs" `isPrefixOf` moduleOf && any (`isPrefixOf` name) ["Ann", "Ep"])
    isContainer = name `elem` ["Maybe", "List", "[]"] || "Tuple" `isPrefixOf` name || "(," `isPrefixOf` name
