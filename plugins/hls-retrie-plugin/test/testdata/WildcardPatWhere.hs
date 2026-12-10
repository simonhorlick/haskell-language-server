{-# LANGUAGE RecordWildCards #-}
module WildcardPatWhere where

data R = R { a :: Int, b :: Int }

-- the wildcard of a where-bound function binds a, rename it to avoid capture
f :: Int -> Int
f a = e (R 1 2) a
  where
    e r x = let R{..} = r in a + b + x
