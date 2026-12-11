{-# LANGUAGE TupleSections #-}

module Day10
  ( main
  ) where

import           Data.List
import           ListExt
import           System.IO
import           Text.Read

main = do
  handle <- openFile "inputs/Day10" ReadMode
  contents <- hGetContents $ handle
  print $ solvePart1 contents
  hClose handle

data Direction
  = UpD
  | DownD
  | LeftD
  | RightD
  | NoD
  deriving (Show, Eq)

opposite :: Direction -> Direction
opposite d
  | d == UpD = DownD
  | d == DownD = UpD
  | d == RightD = LeftD
  | d == LeftD = RightD
  | d == NoD = NoD

directions :: [Direction]
directions = [UpD, DownD, LeftD, RightD]

moveToDirection :: Direction -> (Int, Int) -> (Int, Int)
moveToDirection dir (x, y) =
  case dir of
    UpD    -> (x, y - 1)
    DownD  -> (x, y + 1)
    LeftD  -> (x - 1, y)
    RightD -> (x + 1, y)
    NoD    -> (x, y)

findRobots :: [String] -> [(Int, Int)]
findRobots grid = (, 1) <$> elemIndices '@' (grid !! 1)

valueAtCell :: (Int, Int) -> [String] -> Char
valueAtCell (x, y) grid = (grid !! y) !! x

findPathLengthToShelter :: (Int, Int) -> [String] -> Int
findPathLengthToShelter pos grid = inner 0 pos NoD
  where
    inner :: Int -> (Int, Int) -> Direction -> Int
    inner l p d =
      case valueAtCell newPosition grid of
        '#' -> maxBound
        'S' -> l
        otherwise ->
          minimum . map (inner (l + 1) newPosition)
            $ deleteBy (==) (opposite d) directions
      where
        newPosition = moveToDirection d p

solvePart1 :: String -> Int
solvePart1 s = product . map solveRegion $ input
  where
    input = split "" . lines $ s
    solveRegion region =
      sum . map (flip findPathLengthToShelter region) . findRobots $ region
