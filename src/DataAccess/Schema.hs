-- | Язык описания схемы базы данных.
module DataAccess.Schema where

import DataAccess.Attribute
import Data.Text (Text)
import Database.SQLite.Simple qualified as Sql

-- | Имя таблицы.
newtype TableName = TableName { getTableName :: Text }
  deriving newtype (Show, Eq)

-- | Описание таблицы базы данных.
-- В коде каждой таблице соответствует свой тип `data` (см. Example.hs),
-- который описывает строчку таблицы в БД.
-- Параметр `carrier` ссылается на тот самый пользовательский тип.
-- Он не присутствует в правой части, только служит для разделения типов
-- схем различных таблиц: Schema User !~ Schema Pet.
data Schema carrier = Schema
  { schemaTableName :: !TableName
  , schemaAttrs :: ![AttrInfo]
  }

-- | Способ сопоставить пользовательскому типу схему таблицы в базе данных.
-- Пользовательский тип задаёт строчку таблицы.
class (Sql.ToRow carrier, Sql.FromRow carrier) => ToSchema carrier where
  schema :: Schema carrier

column :: Text -> AttrProps -> [AttrInfo]
column name ty = [AttrInfo (AttrName name) ty]

table :: Text -> [AttrInfo] -> Schema carrier
table name attrs = Schema
  { schemaTableName = TableName name
  , schemaAttrs = attrs
  }
