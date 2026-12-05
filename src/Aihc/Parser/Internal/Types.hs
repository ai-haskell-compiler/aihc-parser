-- |
-- Module      : Aihc.Parser.Internal.Types
-- Description : Internal representations for the instance sublibraries
-- License     : Unlicense
--
-- This module exports the constructors of abstract types and the internal
-- parser and lexer types. The instance sublibraries @aihc-parser:data@,
-- @aihc-parser:generic@, and @aihc-parser:nfdata@ use it to define their
-- instances.
--
-- This module is not part of the stable API. It can change in any release.
module Aihc.Parser.Internal.Types
  ( ExtensionSet (..),
    SourceSpan (PackedSourceSpan),
    LexToken (..),
    LexTokenKind (..),
    TokenOrigin (..),
    FoundToken (..),
    ParseResult (..),
    ParserConfig (..),
    ParserErrorComponent (..),
    TokStream (..),
    Trace (..),
    TraceEntry (..),
  )
where

import Aihc.Parser.Lex.Types (LexToken (..), LexTokenKind (..), TokenOrigin (..))
import Aihc.Parser.Syntax.Core (ExtensionSet (..), SourceSpan (PackedSourceSpan))
import Aihc.Parser.Types
  ( FoundToken (..),
    ParseResult (..),
    ParserConfig (..),
    ParserErrorComponent (..),
    TokStream (..),
    Trace (..),
    TraceEntry (..),
  )
