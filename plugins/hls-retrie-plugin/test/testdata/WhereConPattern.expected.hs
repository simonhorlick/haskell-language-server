module WhereConPattern where

import qualified Data.Maybe as M

-- the use qualifies the constructor that the where function matches on
f :: Bool
f = 1 > (10 :: Int)
  where
    e (Just x) = x > (10 :: Int)
