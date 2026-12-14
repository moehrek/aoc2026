module Parser where

import           Control.Applicative
import           Data.Char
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

prependP :: Parser a -> Parser [a] -> Parser [a]
prependP p1 p2 = (:) <$> p1 <*> p2

notNull :: Parser [a] -> Parser [a]
notNull (Parser f) =
  Parser
    $ (\x ->
         case x of
           Just (rest, x:xs) -> Just (rest, x : xs)
           _                 -> Nothing)
        . f

delimitedByP :: Parser a -> Parser b -> Parser [b]
delimitedByP sep elem = (:) <$> elem <*> many (sep *> elem) <|> pure []

digitsP :: Parser String
digitsP = notNull (spanP isDigit)

intP :: Parser Int
intP =
  read
    <$> (digitsP <|> (prependP (charP '-') digitsP) <|> ((charP '+') *> digitsP))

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
