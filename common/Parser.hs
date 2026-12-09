module Parser
  ( Parser
  ) where

newtype Parser a = Parser
  { runParser :: String -> Maybe (String, a)
  }
