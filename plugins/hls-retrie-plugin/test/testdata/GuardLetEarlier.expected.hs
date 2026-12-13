module GuardLetEarlier where

e :: Int -> Int
e x = x * 2

-- the guard before the let, and the other right-hand side, use the top-level e
f :: Int -> Int
f y
  | e y > 0
  , let e x = x + 1
  = y + 1
  | otherwise = e 0
