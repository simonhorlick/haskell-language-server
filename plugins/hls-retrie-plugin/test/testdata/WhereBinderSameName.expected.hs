module WhereBinderSameName where

e :: Int -> Int
e x = x * 2

-- inline every use of the where binding, and no other e
f :: Int -> Int
f x = x + 1 + g (1 + 1) + (let e y = y - 1 in e 2)
  where
    e y = y + 1

g :: Int -> Int
g x = e x
