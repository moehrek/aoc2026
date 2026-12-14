module Main
  ( main
  ) where

import           System.Environment

import qualified Day1
import qualified Day10
import qualified Day12_2015
import qualified Day2
import qualified Day3
import qualified Day5
import qualified Day7
import qualified Day8

parseArgs :: IO (Maybe Int)
parseArgs = do
  args <- getArgs
  return (parse args)
  where
    parse []  = Nothing
    parse [x] = Just $ read x

main :: IO ()
main = do
  args <- parseArgs
  case args of
    Just day  -> mainFunctionOfDay day
    otherwise -> printAllAnswers

placeholder :: Int -> IO ()
placeholder day = putStrLn $ "Day " ++ (show day) ++ ":\n Not implemented"

mainFunctions :: [IO ()]
mainFunctions =
  [ Day1.main
  , Day2.main
  , Day3.main
  , placeholder 4
  , Day5.main
  , placeholder 6
  , Day7.main
  , Day8.main
  , placeholder 9
  , Day10.main
  , placeholder 11
  , placeholder 12
  , Day12_2015.main
  ]

mainFunctionOfDay :: Int -> IO ()
mainFunctionOfDay = (!!) mainFunctions . pred

printAllAnswers :: IO ()
printAllAnswers = do
  putStrLn "Day 1:"
  Day1.main
  putStrLn "\nDay 2:"
  Day2.main
  putStrLn "\nDay 3:"
  Day3.main
  putStrLn "\nDay 5:"
  Day5.main
  putStrLn "\nDay 7:"
  Day7.main
  putStrLn "\nDay 8:"
  Day8.main
  putStrLn "\nDay 10:"
  Day10.main
