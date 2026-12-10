module WhereConPattern where

import qualified Data.Maybe as M

-- the use qualifies the constructor that the where function matches on
f :: Bool
f = e (M.Just 1)
  where
    e (Just x) = x > (10 :: Int)
