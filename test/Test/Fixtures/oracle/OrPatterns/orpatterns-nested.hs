{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module OrPatternsNested where

k :: Maybe (Maybe Int) -> Bool
k (Just (Nothing; Just (1; 2; 3))) = True
k _ = False

pair :: (Int, Int) -> Bool
pair ((0; 1), _) = True
pair _ = False
