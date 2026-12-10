{-# LANGUAGE RecordWildCards #-}
module WildcardPat where

data R = R { a :: Int, b :: Int }

-- the wildcard binds a, rename it to avoid capture
e :: R -> Int -> Int
e r x = let R{..} = r in a + b + x

f :: Int -> Int
f a = let R{a = a1, ..} = R 1 2 in a1 + b + a
