module FoldUse where

import Data.Maybe (fromMaybe)
import CrossFileDef

f :: Int
f = e (Just 7)
