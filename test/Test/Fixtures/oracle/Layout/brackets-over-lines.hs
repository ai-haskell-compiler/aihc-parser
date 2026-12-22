{- ORACLE_TEST pass -}
{-# LANGUAGE OrPatterns #-}

module BracketsOverLines
  ( f,
    g
) where

data R = R {a :: Int
}

f :: (
 Int
 ) -> Int
f x = (if x > 0
then x
else 0)

g x = do
  h [ x
   , (case x of
    1 -> 2
    _ -> 3
   )
   ]
  h R {a = (1
)
}

h x = case x of
  (Nothing
  Just 1) -> 1
  _ -> 2
