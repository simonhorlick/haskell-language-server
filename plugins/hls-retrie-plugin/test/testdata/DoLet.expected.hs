module DoLet where

-- inline a let statement's function into the statements after it
f :: Int -> Maybe Int
f x = do
  let e y = y + 1
  z <- Just (x + 1)
  pure (z + 1)
