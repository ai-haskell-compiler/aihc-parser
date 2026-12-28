module Main (main) where

import Test.Compat.Decl (declCompatTests)
import Test.Compat.Expr (exprCompatTests)
import Test.Compat.Module (moduleCompatTests)
import Test.Tasty

main :: IO ()
main = do
  modules <- moduleCompatTests
  defaultMain $
    testGroup
      "aihc-parser-compat"
      [ exprCompatTests,
        declCompatTests,
        modules
      ]
