{-# LANGUAGE OverloadedStrings #-}

-- | Генерация SQL текста по различным Haskell объектам.
module DataAccess.SqlGen where

import Data.Text (Text)
import Data.Text qualified as T
import DataAccess.Attribute
import DataAccess.QueryExpr
import DataAccess.Schema
import DataAccess.Utils

-- | Сущности, которые можно однозначным образом превратить в SQL текст.
class ToSqlText a where
  toSql :: a -> Text

instance ToSqlText Text where
  toSql = id

instance ToSqlText AttrName where
  toSql = getAttrName

instance ToSqlText SqlTypeTag where
  toSql = \case SqlInteger -> "INTEGER"; SqlText -> "TEXT"; SqlReal -> "REAL"

instance ToSqlText AttrProps where
  toSql AttrProps {..} = T.intercalate " "
    [ toSql attrPropsTag
    , mWhen attrIsPK "PRIMARY KEY"
    , mWhen attrIsSerial "AUTOINCREMENT"
    , "NOT NULL"  -- TODO
    , mWhen attrIsUnique "UNIQUE"
    ]

instance ToSqlText AttrInfo where
  toSql AttrInfo {..} = toSql attrName <> " " <> toSql attrProps

instance ToSqlText [AttrInfo] where
  toSql = T.intercalate ", " . map toSql

instance ToSqlText TableName where
  toSql = getTableName

instance ToSqlText SqlOperator where
  toSql = \case
    SqlEq -> "="; SqlNeq -> "<>"
    SqlLt -> "<"; SqlLe -> "<="
    SqlGt -> ">"; SqlGe -> ">="

instance ToSqlText QueryParamExpr where
  toSql QueryParamExpr {..} =
    toSql queryAttrName <> toSql queryOperator <> "?"
