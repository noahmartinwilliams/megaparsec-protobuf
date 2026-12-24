module Text.Megaparsec.ProtoBuf.Types where

import Control.Monad.State as St
import Data.Map
import Data.Void
import Text.Megaparsec

data PBST = PBST { pbStImports :: [PBImport], pbStTypes :: Map String PBufType } deriving(Show)
type ProtoBufParser a = ParsecT Void String (St.State PBST) a

data PBImport = PBImport String deriving(Show)

data PBufType = PBTInt32 | PBTString | PBTMap PBufType PBufType | PBTMessage String PBufMessage deriving(Show)
data PBufVariable = PBufVariable PBufType String Int (Maybe String) deriving(Show)
-- Type, Ident, Associated Number, Alias
data PBufReserved = PBufReservedIdent [String] | PBufReservedNum [Int] deriving(Show)

data PBufEnumEntry = PBufEnumEntry String Int Bool deriving(Show)
-- Name, Number, isDeprecated
data PBufEnum = PBufEnum Bool String [PBufEnumEntry] deriving(Show)
-- allow_aliasing, Name, Entries

data PBufMessageEntry = PBMEntryVar PBufVariable | PBMEntryReserved PBufReserved deriving(Show)
data PBufMessage = PBufMessage String [PBufMessageEntry] deriving(Show)

data PBInitValue = PBInitString String | PBInitInt Int deriving(Show)
data PBufInitializer = PBInit [(String, PBInitValue)] deriving(Show)

data PBVersion = ProtoBuf3 | ProtoBuf2 deriving(Show)
data PBDocEntry = PBDocMessage PBufMessage deriving(Show)
data PBDoc = PBDoc PBVersion [PBDocEntry] deriving(Show)
