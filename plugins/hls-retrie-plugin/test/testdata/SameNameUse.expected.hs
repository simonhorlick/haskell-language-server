module SameNameUse where

import qualified CrossFileDef as D
import Data.Maybe (fromMaybe)

-- unrelated to the definition of the same name in CrossFileDef
e :: Maybe Int -> Int
e _ = 1

f :: Int
f = e (Just 7) + fromMaybe 0 (Just 7)
