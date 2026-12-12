-- | Простой язык выражений для встраивания в SQL-запросы.
module DataAccess.QueryExpr where

import Data.Text (Text)
import DataAccess.Attribute
import Database.SQLite.Simple.ToField qualified as Sql

data SqlOperator = SqlEq | SqlNeq | SqlLt | SqlLe | SqlGt | SqlGe
  deriving (Eq, Show)

-- | Параметр запроса.
-- Заметим, что вместе с данными в коробочках data можно хранить и функции.
-- Так, мы сохраняем рядом значение некоторого скрытого типа вместе с функциями
-- (из класса типов ToField) работающими с ним. После деконструкции с помощью
-- паттерн-матчинга будет известно, что для скрытого типа значения реализован
-- соответствующий класс типов (но сам тип известен не будет).
-- https://wiki.haskell.org/Existential_type
data QueryParamValue = forall param . Sql.ToField param => QueryParamValue param

-- | Элиминатор QueryParamValue, позволяющий сделать вычисление над содержимым.
onQueryParamValue
  :: (forall param . Sql.ToField param => param -> result)
  -> QueryParamValue -> result
onQueryParamValue f (QueryParamValue value) = f value

-- | Простейшие выражения, которые можно писать в запросах в WHERE.
data QueryParamExpr = QueryParamExpr
  { queryOperator :: !SqlOperator
  , queryAttrName :: !AttrName
  , queryValue :: !QueryParamValue
  }

mkOperation :: Sql.ToField param => SqlOperator -> Text -> param -> QueryParamExpr
mkOperation op left right = QueryParamExpr
  { queryOperator = op
  , queryAttrName = AttrName left
  , queryValue = QueryParamValue right
  }

infix 6 .==, ./=, .>, .<, .>=, .<=
(.==), (./=), (.>), (.<), (.>=), (.<=)
  :: Sql.ToField param => Text -> param -> QueryParamExpr
(.==) = mkOperation SqlEq
(./=) = mkOperation SqlNeq
(.>) = mkOperation SqlGt
(.<) = mkOperation SqlLt
(.>=) = mkOperation SqlGe
(.<=) = mkOperation SqlLe
