module QualifiedUse where

import qualified CrossFileDef as D
import Data.Maybe (fromMaybe)

-- the use spells the imported function with a qualifier
f :: Int
f = fromMaybe 0 (Just 7)
