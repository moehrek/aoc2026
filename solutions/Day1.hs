module Day1
  ( main
  ) where

import           Control.Monad
import           Data.List
import           Data.Maybe
import           System.IO
import           Text.Read

main = do
  handle <- openFile "inputs/Day1" ReadMode
  contents <- hGetContents handle
  print $ solvePart1 contents
  print $ solvePart2 contents
  hClose handle

solve :: ([(Int, Int)] -> [(Int, Int)]) -> String -> Int
solve f =
  product
    . map snd
    . take 3
    . f
    . sort
    . map (\x -> (length x, head x))
    . groupBy (==)
    . sort
    . map read
    . lines

solvePart1 :: String -> Int
solvePart1 = solve reverse

solvePart2 :: String -> Int
solvePart2 = solve (map id)
