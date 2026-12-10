{-# LANGUAGE RecordWildCards #-}
module WildcardPat where

data R = R { a :: Int, b :: Int }

-- the wildcard binds a, rename it to avoid capture
e :: R -> Int -> Int
e r x = let R{..} = r in a + b + x

f :: Int -> Int
f a = e (R 1 2) a
