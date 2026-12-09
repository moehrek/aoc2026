module Parser
  ( Parser
  ) where

import           Control.Applicative
import           Data.Tuple

newtype Parser a = Parser
  { runParser :: String -> Maybe (String, a)
  }

instance Functor Parser where
  fmap f p =
    Parser
      (\input -> do
         (input', a) <- runParser p input
         return (input', f a))

instance Applicative Parser where
  pure x = Parser (\input -> Just (input, x))
  (Parser f) <*> (Parser p) =
    Parser
      (\input -> do
         (input', f') <- f input
         (input'', a) <- p input'
         return (input'', f' a))

instance Alternative Parser where
  empty = Parser (\_ -> Nothing)
  (Parser a) <|> (Parser b) = Parser (\input -> (a input) <|> (b input))

wordP :: Parser String
wordP = spanP (/= ' ')

spanP :: (Char -> Bool) -> Parser String
spanP f =
  Parser
    (\input ->
       case input of
         []        -> Nothing
         otherwise -> Just (swap . span f $ input))

charP :: Char -> Parser Char
charP c = Parser f
  where
    f (x:xs)
      | x == c = Just (xs, x)
      | otherwise = Nothing
    f _ = Nothing

stringP :: String -> Parser String
stringP = sequenceA . map charP
