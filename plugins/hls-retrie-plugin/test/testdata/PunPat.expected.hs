{-# LANGUAGE NamedFieldPuns #-}
module PunPat where

data R = R { a :: Int, b :: Int }

-- the pun binds a, rename it to avoid capture
e :: R -> Int -> Int
e r x = let R{a, b} = r in a + b + x

f :: Int -> Int
f a = let R{a = a1, b} = R 1 2 in a1 + b + a
