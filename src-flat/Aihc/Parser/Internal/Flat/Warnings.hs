{-# LANGUAGE BangPatterns #-}

-- |
-- Module      : Aihc.Parser.Internal.Flat.Warnings
-- Description : The warnings of the flat parser
--
-- The warning rules are in "Aihc.Parser.Types", and the megaparsec parser uses
-- the same rules.
module Aihc.Parser.Internal.Flat.Warnings
  ( tokenWarnings,
  )
where

import Aihc.Parser (ParserWarning)
import Aihc.Parser.Internal.Flat.Tokens (Tokens, kindAt, lexTokenAt, tokenCount)
import Aihc.Parser.Internal.Testing (tokenWarning)
import Aihc.Parser.Syntax (ExtensionSet)

-- | The warnings for the tokens, in source order.
tokenWarnings :: ExtensionSet -> Tokens -> [ParserWarning]
tokenWarnings extensions toks = go 0
  where
    count = tokenCount toks
    go !i
      | i >= count = []
      | Just warningAt <- tokenWarning extensions (kindAt toks i),
        Just warning <- warningAt (tokenAtMaybe (i - 1)) (lexTokenAt toks i) (tokenAtMaybe (i + 1)) =
          warning : go (i + 1)
      | otherwise = go (i + 1)
    tokenAtMaybe i
      | i >= 0 && i < count = Just (lexTokenAt toks i)
      | otherwise = Nothing
