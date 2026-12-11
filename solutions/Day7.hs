module Day7
  ( main
  ) where

import           Control.Applicative
import           Control.Monad
import           Data.HashMap.Strict as HM
import           Data.List           as L
import           Data.Maybe
import           Parser
import           System.IO
import           Text.Read

data Object = Object
  { tag      :: String
  , location :: Location
  } deriving (Show)

data Location
  = Absolute (Int, Int)
  | Relative (Int, Int, String)
  | Between (String, String)
  deriving (Show)

absoluteParser :: Parser Object
absoluteParser =
  (\label _ x _ y -> Object label $ Absolute (x, y))
    <$> wordP
    <*> (stringP " is at ")
    <*> intP
    <*> (charP ',')
    <*> intP

relativeParser :: Parser Object
relativeParser =
  (\label _ x _ y _ other -> Object label $ Relative (x, y, other))
    <$> wordP
    <*> (stringP " is ")
    <*> intP
    <*> (charP ',')
    <*> intP
    <*> (stringP " from ")
    <*> wordP

betweenParser :: Parser Object
betweenParser =
  (\label _ between1 _ between2 -> Object label $ Between (between1, between2))
    <$> wordP
    <*> (stringP " is between ")
    <*> wordP
    <*> (stringP " and ")
    <*> wordP

locationParser :: Parser Object
locationParser = absoluteParser <|> relativeParser <|> betweenParser

parseInput :: String -> HashMap String Location
parseInput =
  HM.fromList
    . L.map
        ((\o -> (tag o, location o))
           . snd
           . fromJust
           . (runParser locationParser))
    . lines

getLocation :: String -> HashMap String Location -> Location
getLocation s = fromJust . HM.lookup s

resolveLocation ::
     String -> HashMap String Location -> (Location, HashMap String Location)
resolveLocation s hm =
  case getLocation s hm of
    Relative (x, y, other) -> (newLoc, HM.insert s newLoc hm')
      where
        (Absolute (x', y'), hm') = resolveLocation other hm
        newLoc = Absolute (x + x', y + y')
    Between (a, b) -> (newLoc, HM.insert s newLoc hmB)
      where
        (Absolute (xA, yA), hmA) = resolveLocation a hm
        (Absolute (xB, yB), hmB) = resolveLocation b hmA
        newLoc = Absolute ((xA + xB) `div` 2, (yA + yB) `div` 2)
    loc@(Absolute _) -> (loc, hm)

solvePart1 :: HashMap String Location -> Location
solvePart1 = fst . resolveLocation "SHOVEL"

main = do
  handle <- openFile "inputs/Day7" ReadMode
  contents <- hGetContents handle
  print $ solvePart1 $ parseInput contents
  hClose handle
