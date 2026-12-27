{-# LANGUAGE OverloadedStrings #-}

module Test.Properties.TypeRoundTrip
  ( prop_typePrettyRoundTrip,
    prop_existsTypePrettyRoundTrip,
  )
where

import Aihc.Parser.Instances.Data ()
import Aihc.Parser.Parens (addTypeParens)
import Aihc.Parser.Syntax
import BothParsers
import Data.Data (Data, cast, gmapT)
import Data.Maybe (fromMaybe)
import Data.Text qualified as T
import ParserValidation (stripSourceSpans)
import Prettyprinter (Pretty (..), defaultLayoutOptions, layoutPretty)
import Prettyprinter.Render.Text (renderStrict)
import Test.Properties.Arb.Utils (requiredExtensions)
import Test.Properties.Coverage (assertCtorCoverage)
import Test.QuickCheck

typeConfig :: ParserConfig
typeConfig =
  defaultConfig
    { parserExtensions = requiredExtensions
    }

prop_typePrettyRoundTrip :: Type -> Property
prop_typePrettyRoundTrip ty =
  let source = renderStrict (layoutPretty defaultLayoutOptions (pretty ty))
      expected = stripSourceSpans (addTypeParens ty)
   in checkCoverage $
        withMaxShrinks 100 $
          -- The generator does not make @TExists@, because GHC validates the
          -- modules of the same generator and GHC has no such syntax.
          -- 'prop_existsTypePrettyRoundTrip' is the test for this form.
          assertCtorCoverage ["TSourceSpan", "TExists"] ty $
            counterexample (T.unpack source) $
              case parseType typeConfig source of
                ParseErr err ->
                  counterexample (formatParseErrors (parserSourceName typeConfig) (Just source) err) False
                ParseOk parsed ->
                  let actual = stripSourceSpans parsed
                   in counterexample ("expected: " <> show expected <> "\nactual: " <> show actual) (expected == actual)

existsTypeConfig :: ParserConfig
existsTypeConfig =
  defaultConfig
    { parserExtensions = DependentTypes : requiredExtensions
    }

-- | The pretty-printer round-trip for types with @exists@.
--
-- The grammar permits @exists@ where it permits an invisible @forall@.
-- Thus, the property changes each invisible @forall@ of a generated type
-- into @exists@. It discards a type with the variable @exists@, because
-- this word is a keyword when the extension is on.
prop_existsTypePrettyRoundTrip :: Type -> Property
prop_existsTypePrettyRoundTrip generated =
  let ty = everywhereType forallToExists generated
      source = renderStrict (layoutPretty defaultLayoutOptions (pretty ty))
      expected = stripSourceSpans (addTypeParens ty)
   in not (hasExistsVariable generated) ==>
        cover 20 (ty /= generated) "has exists" $
          withMaxShrinks 100 $
            counterexample (T.unpack source) $
              case parseType existsTypeConfig source of
                ParseErr err ->
                  counterexample (formatParseErrors (parserSourceName existsTypeConfig) (Just source) err) False
                ParseOk parsed ->
                  let actual = stripSourceSpans parsed
                   in counterexample ("expected: " <> show expected <> "\nactual: " <> show actual) (expected == actual)

forallToExists :: Type -> Type
forallToExists ty =
  case ty of
    TForall (ForallTelescope ForallInvisible binders) body -> TExists binders body
    _ -> ty

hasExistsVariable :: Type -> Bool
hasExistsVariable = T.isInfixOf "TVar \"exists\"" . T.pack . show . stripSourceSpans

-- | Apply a function to each type in a value, from the leaves to the root.
everywhereType :: (Data a) => (Type -> Type) -> a -> a
everywhereType f x =
  let x' = gmapT (everywhereType f) x
   in fromMaybe x' (cast x' >>= cast . f)
