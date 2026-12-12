-- | Паттерн "Фасад" - реэкспортируем для пользователя плоскую структуру
-- модулей, инкапсулируя внутреннюю сложную иерархию.
module DataAccess.Prelude
  ( module DataAccess.Attribute -- Реэкспортировать модуль.
  , module DataAccess.Queries
  , module DataAccess.QueryExpr
  , module DataAccess.Schema
  , module DataAccess.SqlAction
  , module Database.SQLite.Simple.FromRow
  , module Database.SQLite.Simple.ToRow
  ) where

import DataAccess.Attribute
import DataAccess.Queries
import DataAccess.QueryExpr
import DataAccess.Schema
import DataAccess.SqlAction
import Database.SQLite.Simple.FromRow
import Database.SQLite.Simple.ToRow
