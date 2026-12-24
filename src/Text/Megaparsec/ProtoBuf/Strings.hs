module Text.Megaparsec.ProtoBuf.Strings where

import Text.Megaparsec
import Text.Megaparsec.Char as CH
import Text.Megaparsec.ProtoBuf.Space as S
import Text.Megaparsec.ProtoBuf.Types

pbString :: ProtoBufParser String
pbString = do
  str <- char '"' *> manyTill charInString (char '"')
  return str where
      charInString = try (char '\\' *> escapedChar) <|> satisfy (/= '"')
      escapedChar =
          (char 'n' >> return '\n') <|>
          (char 't' >> return '\t') <|>
          (char '"' >> return '"' ) <|>
          (char '\\' >> return '\\')
