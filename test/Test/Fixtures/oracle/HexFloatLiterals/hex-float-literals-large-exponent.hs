{- ORACLE_TEST pass -}
{-# LANGUAGE HexFloatLiterals #-}

module HexFloatLiteralsLargeExponent where

decimal :: Double
decimal = 1e-99999999999

hexadecimal :: Double
hexadecimal = 0x1.8p99999999999
