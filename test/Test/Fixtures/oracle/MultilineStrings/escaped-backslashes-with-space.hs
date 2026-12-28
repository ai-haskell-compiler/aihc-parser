{- ORACLE_TEST pass -}
{-# LANGUAGE MultilineStrings #-}
module EscapedBackslashesWithSpace where

a = """a\\   \\b"""

b = """a\\\   \\\b"""

c = """
  a\\
  \\b
  """
