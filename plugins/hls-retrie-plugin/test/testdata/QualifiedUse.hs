module QualifiedUse where

import qualified CrossFileDef as D

-- the use spells the imported function with a qualifier
f :: Int
f = D.e (Just 7)
