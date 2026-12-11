{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsDoBind where

m :: Maybe Int
m = do
  (0; 1) <- Just 0
  pure 2
