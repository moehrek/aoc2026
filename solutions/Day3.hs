module Day3
  ( main
  ) where

import           Control.Monad
import           Data.List
import           Data.Maybe
import           System.IO
import           Text.Read

main = do
  handle <- openFile "inputs/Day3" ReadMode
  contents <- hGetContents handle
  print $ solvePart1 contents
  hClose handle

data CellValue
  = Tree
  | Empty
  deriving (Show, Eq)

cellValueFromString :: Char -> CellValue
cellValueFromString '#' = Tree
cellValueFromString _   = Empty

data Cell = Cell
  { value :: CellValue
  , x     :: Int
  , y     :: Int
  } deriving (Show, Eq)

data Grid = Grid
  { cells  :: [[Cell]]
  , width  :: Int
  , height :: Int
  } deriving (Show, Eq)

gridAt :: Grid -> Int -> Int -> Cell
gridAt (Grid values _ _) x y = (values !! y) !! x

maxMaskSize :: Cell -> Grid -> Int
maxMaskSize (Cell _ x y) (Grid _ width height) =
  pred . minimum $ [width - x, height - y]

parseInput :: String -> Grid
parseInput s = Grid values (length (values !! 0)) (length values)
  where
    values =
      zipWith (map . flip ($)) [0 ..]
        . map (zipWith (flip Cell) [0 ..] . map cellValueFromString)
        . lines
        $ s

isSquare :: Grid -> Cell -> Int -> Bool
isSquare grid (Cell _ x y) mask = all ((== Tree) . value) cornerPoints
  where
    cornerPoints =
      [ cell x y
      , cell (x + mask) y
      , cell x (y + mask)
      , cell (x + mask) (y + mask)
      ]
    cell x y = gridAt grid x y

countSquaresOfCell :: Grid -> Cell -> Int
countSquaresOfCell grid cell =
  length . filter (== True) . map (isSquare grid cell) $ [1 .. maskSize]
  where
    maskSize = maxMaskSize cell grid

countSquaresInRow :: Grid -> [Cell] -> Int
countSquaresInRow grid = sum . map (countSquaresOfCell grid)

countAllSquares :: Grid -> Int
countAllSquares grid@(Grid values _ _) =
  sum . map (countSquaresInRow grid) $ values

solvePart1 :: String -> Int
solvePart1 = countAllSquares . parseInput
