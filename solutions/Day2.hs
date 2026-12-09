module Day2
  ( main
  ) where

import           Control.Monad
import           Data.List
import           Data.Maybe
import           System.IO
import           Text.Read

main = do
  handle <- openFile "inputs/Day2" ReadMode
  contents <- hGetContents handle
  print $ solvePart1 contents
  print $ solvePart2 contents
  hClose handle

waypointValue :: Char -> Int
waypointValue 'r' = 0
waypointValue 'v' = 1
waypointValue 'b' = 2
waypointValue 'g' = 3
waypointValue 'y' = 4
waypointValue 'o' = 5

waypoints :: [Char]
waypoints = cycle "roygbv"

solvePart1 :: String -> Int
solvePart1 =
  fst
    . foldl'
        (\(x, rest) c -> accumulateSteps (x, rest) . span (not . (==) c) $ rest)
        (0, drop 1 waypoints)
  where
    accumulateSteps (x, rest) (prefix, suffix) =
      (x + (length prefix) + 1, drop 1 suffix)

solvePart2 :: String -> Int
solvePart2 = solvePart1 . sortOn waypointValue
