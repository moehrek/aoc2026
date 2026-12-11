module ListExt
  ( split
  ) where

safeTail :: [a] -> [a]
safeTail []     = []
safeTail (x:xs) = xs

split :: Eq a => a -> [a] -> [[a]]
split _ [] = []
split v vs = f : (split v . safeTail $ s)
  where
    (f, s) = break (== v) vs
