module Text.Megaparsec.ProtoBuf.TypeNames where

import Control.Applicative.Combinators
import Control.Monad
import Control.Monad.State
import Data.Map
import Text.Megaparsec
import Text.Megaparsec.Char
import Text.Megaparsec.ProtoBuf.Space as S
import Text.Megaparsec.ProtoBuf.Types

pbMapType :: ProtoBufParser PBufType
pbMapType = do
    void $ S.lexeme (string "map")
    void $ S.lexeme (single '<')
    keys <- S.lexeme pbType
    void $ S.lexeme (single ',')
    values <- S.lexeme pbType 
    void $ S.lexeme (single '>')
    return (PBTMap keys values)

pbSimpleType :: ProtoBufParser PBufType
pbSimpleType = do
    t <- (string "string" <|> string "int32")
    case t of
        "string" -> return PBTString
        "int32" -> return PBTInt32
        e -> error ( "Internal error in pbType. Got string: \"" ++ (show e) ++ "\".")

pbCustomType :: ProtoBufParser PBufType
pbCustomType = do
    st <- get
    let names = Data.Map.keys (pbStTypes st)
    name <- choice (Prelude.map string names)
    let maybeType = Data.Map.lookup name (pbStTypes st)
    case maybeType of
        Nothing -> error ("Internal error: pbCustomType accepted \"" Prelude.++ name Prelude.++ "\" which disappeared from map of types.")
        (Just ret) -> return ret

pbType :: ProtoBufParser PBufType 
pbType = (try pbSimpleType ) <|> (try pbMapType) <|> (try (S.lexeme pbCustomType))

pbAddType :: String -> PBufType -> ProtoBufParser ()
pbAddType str t = do
    st <- get 
    let types = pbStTypes st
    modify (\st' -> st' { pbStTypes = Data.Map.insert str t types })
    return ()
