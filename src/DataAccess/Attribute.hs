-- | Описание столбцов таблицы SQLite.
module DataAccess.Attribute where

-- Мы используем Text, вместо String, потому что он эффективнее
-- и его используют библиотеки, от которых мы зависим.
import Data.Text (Text)
import MetaUtils (todo)

-- | Имя атрибута таблицы.
newtype AttrName = AttrName { getAttrName :: Text }
  deriving newtype (Show, Eq) -- Делегировать реализацию вложенному в newtype типу.

-- | Возможные варианты типов атрибутов в SQL.
data SqlTypeTag = SqlInteger | SqlText | SqlReal
  deriving (Show, Eq)

-- | Полное описание атрибута SQL таблицы.
-- Восклицательные знаки означают, что при создании этого объекта
-- нужно вычислить каждое поле до слабой головной нормальной формы.
data AttrInfo = AttrInfo
  { attrName :: !AttrName
  , attrProps :: !AttrProps
  }
  deriving Show

-- | Свойства атрибута.
data AttrProps = AttrProps
  { attrPropsTag :: !SqlTypeTag
  , attrIsPK :: !Bool
  , attrIsSerial :: !Bool
  , attrIsNullable :: !Bool
  , attrIsUnique :: !Bool
  }
  deriving Show

defaultAttrProps :: SqlTypeTag -> AttrProps
defaultAttrProps attrPropsTag = AttrProps
  { attrPropsTag = attrPropsTag
  , attrIsPK = False
  , attrIsSerial = False
  , attrIsNullable = False
  , attrIsUnique = False
  }

-- | Значение autoincrement поля, которое будет игнорироваться.
auto :: Num n => n
auto = 0

integer :: AttrProps
integer = defaultAttrProps SqlInteger

serial :: AttrProps
serial = (defaultAttrProps SqlInteger)
  { attrIsPK = True
  , attrIsSerial = True
  }

text :: AttrProps
text = defaultAttrProps SqlText

boolean :: AttrProps
boolean = defaultAttrProps SqlInteger

float :: AttrProps
float = defaultAttrProps SqlReal

pk :: AttrProps -> AttrProps
pk x = x { attrIsPK = True }

unique :: AttrProps -> AttrProps
unique x = x { attrIsUnique = True }

nullable :: AttrProps -> AttrProps
nullable = todo ("nullable" :: String)
