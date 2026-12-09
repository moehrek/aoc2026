module Day5
  ( main
  ) where

import           Control.Monad
import           Data.Char     (digitToInt)
import           Data.List     (nub)
import           Numeric       (showOct)

-- TODO: Parse Buttons
data Button
  = Multiply Int
  | Append Int
  | Octal
  | Divide Int
  | Replace Int Int
  | Bksp
  deriving (Show)

listToInt :: [Int] -> Int
listToInt = snd . foldr (\x (i, p) -> (i * 10, p + i * x)) (1, 0)

intToList :: Int -> [Int]
intToList = map digitToInt . show

applyButton :: Button -> [Int] -> [Int]
applyButton (Multiply x) = intToList . (*) x . listToInt
applyButton (Append x) =
  \l ->
    case l of
      [0] -> [x]
      _   -> l ++ [x]
applyButton (Octal) = map digitToInt . (flip showOct "") . listToInt
applyButton (Divide x) = intToList . (flip div x) . listToInt
applyButton (Replace x y) =
  map
    (\e ->
       if e == x
         then y
         else e)
applyButton (Bksp) =
  \l ->
    case l of
      [x] -> [0]
      _   -> init l

input :: [Button]
input =
  [ Multiply 8
  , Append 8
  , Octal
  , Divide 2
  , Multiply 9
  , Replace 1 9
  , Replace 0 9
  , Bksp
  , Append 2
  ]

-- input = [Append 9, Multiply 9, Divide 2, Replace 1 9, Octal, Bksp]
solvePart1 :: [Button] -> Int
solvePart1 = sum . nub . map (listToInt . foldr applyButton [0]) . replicateM 3

main :: IO ()
main = do
  print $ solvePart1 input
