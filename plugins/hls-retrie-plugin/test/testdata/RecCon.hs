module RecCon where

e :: Maybe Bool -> Bool
e Just{} = True

f = e (Just True)
