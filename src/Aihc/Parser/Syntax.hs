-- |
--
-- Module      : Aihc.Parser.Syntax
-- Description : Abstract Syntax Tree
-- License     : Unlicense
--
-- Abstract Syntax Tree (AST) covering Haskell2010 plus all language extensions.
--
-- The 'Data.Data.Data', 'GHC.Generics.Generic', and 'Control.DeepSeq.NFData'
-- instances for the syntax tree are in the public sublibraries
-- @aihc-parser:data@, @aihc-parser:generic@, and @aihc-parser:nfdata@. Add
-- the sublibrary to @build-depends@ and import its module, for example
-- @import Aihc.Parser.Instances.NFData ()@.
module Aihc.Parser.Syntax
  ( module Aihc.Parser.Syntax.Core,
  )
where

import Aihc.Parser.Syntax.Core (ExtensionSet)
import Aihc.Parser.Syntax.Core hiding (ExtensionSet (..), PackedSourceSpan)
