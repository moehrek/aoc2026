module Day12_2015 where

import           Control.Applicative
import           Data.Char
import           Data.Maybe
import           Parser
import           System.IO

data JsonValue
  = JsonNumber Int
  | JsonString String
  | JsonList [JsonValue]
  | JsonObject [(String, JsonValue)]
  deriving (Show)

jsonIntP :: Parser JsonValue
jsonIntP = JsonNumber <$> intP

stringLiteralP :: Parser String
stringLiteralP = (charP '"' *> spanP (/= '"') <* charP '"')

jsonStringP :: Parser JsonValue
jsonStringP = JsonString <$> stringLiteralP

jsonObjectP :: Parser JsonValue
jsonObjectP =
  JsonObject
    <$> (charP '{' *> (delimitedByP (charP ',') (jsonPairP)) <* charP '}')

jsonListP :: Parser JsonValue
jsonListP =
  JsonList
    <$> ((charP '[') *> (delimitedByP (charP ',') jsonValueP) <* (charP ']'))

jsonPairP :: Parser (String, JsonValue)
jsonPairP = (\a _ b -> (a, b)) <$> stringLiteralP <*> (charP ':') <*> jsonValueP

jsonValueP :: Parser JsonValue
jsonValueP = jsonObjectP <|> jsonListP <|> jsonStringP <|> jsonIntP

isRed :: JsonValue -> Bool
isRed (JsonString s) = s == "red"
isRed _              = False

countNumbersInJson :: ([(String, JsonValue)] -> Int) -> Int -> JsonValue -> Int
countNumbersInJson cO x o =
  case o of
    JsonNumber n  -> n
    JsonString _  -> 0
    JsonList xs   -> sum . map (countNumbersInJson cO 0) $ xs
    JsonObject xs -> cO xs

solve :: ([(String, JsonValue)] -> Int) -> String -> Int
solve objectCounter =
  countNumbersInJson objectCounter 0 . snd . fromJust . runParser jsonValueP

solveDay1 :: String -> Int
solveDay1 = solve objectCounter
  where
    objectCounter = sum . map (countNumbersInJson objectCounter 0 . snd)

solveDay2 :: String -> Int
solveDay2 = solve objectCounter
  where
    objectCounter xs =
      if hasRed xs
        then 0
        else sum . map (countNumbersInJson objectCounter 0 . snd) $ xs
      where
        hasRed = any (isRed . snd)

main :: IO ()
main = do
  handle <- openFile "inputs/Day12_2015" ReadMode
  contents <- hGetContents $ handle
  print $ solveDay1 contents
  print $ solveDay2 contents
