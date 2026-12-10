module FoldQualified where

import qualified Data.Maybe as M
import Data.Maybe (fromMaybe)

orZero :: Maybe Int -> Int
orZero m = fromMaybe 0 m

-- the expression spells fromMaybe with a qualifier
f :: Int
f = M.fromMaybe 0 (Just 7)
