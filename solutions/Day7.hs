module Day7
  ( main
  ) where

import           Control.Applicative
import           Control.Monad
import           Data.List
import           Data.Maybe
import           Parser
import           System.IO
import           Text.Read

data Location
  = Absolute (String, Int, Int)
  | Relative (String, Int, Int, String)
  | Between (String, String, String)
  deriving (Show)

absoluteParser :: Parser Location
absoluteParser =
  (\label _ x _ y -> Absolute (label, x, y))
    <$> wordP
    <*> (stringP " is at ")
    <*> intP
    <*> (charP ',')
    <*> intP

relativeParser :: Parser Location
relativeParser =
  (\label _ x _ y _ other -> Relative (label, x, y, other))
    <$> wordP
    <*> (stringP " is ")
    <*> intP
    <*> (charP ',')
    <*> intP
    <*> (stringP " from ")
    <*> wordP

betweenParser :: Parser Location
betweenParser =
  (\label _ between1 _ between2 -> Between (label, between1, between2))
    <$> wordP
    <*> (stringP " is between ")
    <*> wordP
    <*> (stringP " and ")
    <*> wordP

locationParser :: Parser Location
locationParser = absoluteParser <|> relativeParser <|> betweenParser

parseInput :: String -> [Location]
parseInput = map (snd . fromJust . (runParser locationParser)) . lines

solvePart1 :: [Location] -> [Location]
solvePart1 = id

main = do
  handle <- openFile "inputs/Day7" ReadMode
  contents <- hGetContents handle
  print $ solvePart1 . parseInput $ contents
  hClose handle
