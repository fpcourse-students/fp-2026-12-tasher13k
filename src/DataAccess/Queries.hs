{-# LANGUAGE OverloadedStrings #-}

-- | Язык базовых запросов к базе данных.
module DataAccess.Queries where

import Control.Exception
import Control.Monad
import Control.Monad.IO.Class
import Data.Int
import Data.Text (Text)
import Data.Text qualified as T
import DataAccess.Attribute
import DataAccess.Exceptions
import DataAccess.QueryExpr
import DataAccess.Schema
import DataAccess.SqlAction
import DataAccess.SqlGen
import DataAccess.Utils
import Database.SQLite.Simple qualified as Sql
import Database.SQLite.Simple.ToField qualified as Sql
import MetaUtils (todo)

query :: [Text] -> Sql.Query
query = Sql.Query . T.concat

create :: Schema carrier -> SqlAction ()
create target = executeAction_ $ query
  [ "CREATE TABLE IF NOT EXISTS "
  , toSql $ schemaTableName target
  , " ("
  , columnsSql
  , ")"
  ]
  where
    attrs = schemaAttrs target
    primary = filter (attrIsPK . attrProps) attrs
    columnsSql = case primary of
      _ : _ : _ -> toSql (map withoutInlineKey attrs)
        <> ", PRIMARY KEY (" <> T.intercalate ", " (map (toSql . attrName) primary) <> ")"
      _ -> toSql attrs
    withoutInlineKey attr = attr { attrProps = (attrProps attr) { attrIsPK = False } }

drop :: Schema carrier -> SqlAction ()
drop = todo ("drop" :: String)

insert :: forall carrier . ToSchema carrier => carrier -> SqlAction Int64
insert value = do
  let Schema {..} = schema :: Schema carrier
  let (infos, fields) = zipFilter notSerial schemaAttrs (Sql.toRow value)
  flip executeAction fields $ query
    [ "INSERT INTO "
    , toSql schemaTableName
    , "("
    , T.intercalate ", " $ map (toSql . attrName) infos
    , ") VALUES ("
    , T.intercalate ", " $ replicate (length fields) "?"
    , ")"
    ]
  lastInsertRowIdAction
  where
    notSerial = not . attrIsSerial . attrProps

find :: forall result . ToSchema result => [QueryParamExpr] -> SqlAction [result]
find params = do
  let Schema {..} = schema :: Schema result
  flip queryAction (map toField params) $ query
    [ "SELECT * FROM "
    , toSql schemaTableName
    , mUnless (null params) " WHERE "
    , T.intercalate " AND " $ map toSql params
    ]
  where
    toField = onQueryParamValue Sql.toField . queryValue

findOne :: ToSchema result => [QueryParamExpr] -> SqlAction result
findOne = find >=> \case
  [] -> liftIO $ throwIO $
    DataAccessException "Expected at least one result, got none"
  result:_ -> pure result

update :: forall row. ToSchema row => row -> SqlAction ()
update = todo ("update" :: String)

delete :: Schema row -> [QueryParamExpr] -> SqlAction ()
delete = todo ("delete" :: String)
