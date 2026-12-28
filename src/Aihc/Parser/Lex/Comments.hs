{-# LANGUAGE BangPatterns #-}

module Aihc.Parser.Lex.Comments
  ( scanNestedBlockComment,
  )
where

import Data.Text (Text)
import Data.Text qualified as T

-- | The start of the text, up to and including the @-}@ that closes the
-- comment. The first argument is the count of open comments. The result is
-- 'Nothing' if the comment has no end.
scanNestedBlockComment :: Int -> Text -> Maybe Text
scanNestedBlockComment depth0 input = go depth0 0 input
  where
    -- Skip characters that can't start a nesting change in bulk, then
    -- inspect the stopping character.  Allocation is O(nesting changes)
    -- instead of O(length).
    go depth !n remaining
      | depth <= 0 = Just (T.take n input)
      | otherwise =
          let (prefix, rest0) = T.span (\c -> c /= '{' && c /= '-') remaining
              n' = n + T.length prefix
           in case T.uncons rest0 of
                Nothing -> Nothing
                Just (c, rest1) ->
                  case T.uncons rest1 of
                    Nothing -> Nothing -- truncated escape sequence, unterminated
                    Just (c2, rest2)
                      | c == '{' && c2 == '-' -> go (depth + 1) (n' + 2) rest2
                      | c == '-' && c2 == '}' ->
                          if depth == 1
                            then Just (T.take (n' + 2) input)
                            else go (depth - 1) (n' + 2) rest2
                      | otherwise ->
                          -- c was '{' or '-' but not a nesting pair; advance by 1
                          -- and re-examine rest1 (which still starts with c2)
                          go depth (n' + 1) rest1
