module Text.Megaparsec.ProtoBuf.Import where

import Control.Monad
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.ProtoBuf.Types
import Text.Megaparsec.ProtoBuf.Space as S
import Text.Megaparsec.ProtoBuf.Strings

pbImport :: ProtoBufParser PBImport 
pbImport = do
    void $ S.lexeme (string "import")
    str <- S.lexeme (pbString)
    void $ S.lexeme (single ';')
    return (PBImport str)
