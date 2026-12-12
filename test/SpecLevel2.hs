{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module SpecLevel2 where

import Control.Exception (try)
import Control.Monad (void)
import Control.Monad.IO.Class (liftIO)
import Control.Monad.Reader (ask)
import Data.Bifunctor (first)
import Data.Text (Text)
import DataAccess.Example (User (..), registerUser)
import DataAccess.QueryExpr ((.==), (.<), (.>))
import DataAccess.Prelude qualified as DB
import Database.SQLite.Simple qualified as Sql
import Test.Prelude

-- Части ключа чередуются с изменяемыми полями в схеме и в ToRow.
data Stock = Stock Int Text Int Int
  deriving stock (Eq, Ord, Show, Generic)
  deriving anyclass (Sql.ToRow, Sql.FromRow)

instance DB.ToSchema Stock where
  schema = DB.table "stock" $
       DB.column "shop" (DB.pk DB.integer)
    <> DB.column "label" DB.text
    <> DB.column "item" (DB.pk DB.integer)
    <> DB.column "quantity" DB.integer

withUsers :: DB.SqlAction a -> IO a
withUsers action = DB.runSqlAction ":memory:" do
  DB.create (DB.schema @User)
  action

initialStock :: [Stock]
initialStock = [Stock 1 "A" 1 4, Stock 1 "B's" 2 5, Stock 2 "B's" 1 6]

withStock :: DB.SqlAction a -> IO a
withStock action = DB.runSqlAction ":memory:" do
  DB.create (DB.schema @Stock)
  mapM_ DB.insert initialStock
  action

readStock :: DB.SqlAction [Stock]
readStock = DB.queryAction_ "SELECT * FROM stock ORDER BY shop, item"

tests :: NamedTests
tests = nameTests 2 [registrationTests, nullableTests, dropTests, updateTests, deleteTests]

registrationTests :: Test
registrationTests = TestList
  [ TestCase do
      (first, second, stored) <- withUsers do
        first <- registerUser "Alice"
        second <- registerUser "O'Neil"
        stored <- DB.queryAction_ "SELECT * FROM users ORDER BY id"
        pure (first, second, stored)
      assertEqual "БД сохранила обе выданные записи" [first, second] stored
      assertEqual "имена пользователей" ["Alice", "O'Neil"] (map userName stored)
      assertBool "выданы разные ключи" (userId first /= userId second)
  , TestCase do
      user <- withUsers do
        void $ DB.insert (User DB.auto "Earlier")
        DB.executeAction_ "CREATE TRIGGER normalize AFTER INSERT ON users BEGIN UPDATE users SET name = upper(NEW.name) WHERE id = NEW.id; END"
        registerUser "Ada"
      assertEqual "возвращается новая запись после обработки в БД" "ADA" (userName user)
  ]

dropTests :: Test
dropTests = TestList
  [ TestCase do
      (tables, rows) <- withStock do
        DB.create (DB.schema @User)
        key <- DB.insert (User DB.auto "Ada")
        DB.drop (DB.schema @Stock)
        tables <- DB.queryAction_ "SELECT name FROM sqlite_master WHERE type='table' AND name IN ('users','stock')"
        rows <- DB.find @User ["id" .== key]
        pure (tables, rows)
      assertEqual "удалена только указанная таблица" [Sql.Only ("users" :: Text)] tables
      assertEqual "соседняя таблица сохранила данные" ["Ada"] (map userName rows)
  , TestCase do
      rows <- withUsers do
        void $ DB.insert (User DB.auto "Ada")
        DB.drop (DB.schema @User)
        DB.drop (DB.schema @User)
        DB.create (DB.schema @User)
        DB.find @User []
      assertEqual "после двух удалений таблицу можно создать заново" [] rows
  ]

nullableTests :: Test
nullableTests = TestList
  [ TestCase do
      let props = DB.nullable (DB.unique DB.serial)
      assertBool "первичный ключ" (DB.attrIsPK props)
      assertBool "автонумерация" (DB.attrIsSerial props)
      assertBool "уникальность" (DB.attrIsUnique props)
      assertEqual "тип столбца" DB.SqlInteger (DB.attrPropsTag props)
      let plain = DB.nullable DB.text
      assertEqual "текстовый тип" DB.SqlText (DB.attrPropsTag plain)
      assertEqual "у обычного столбца не появляются ограничения" [False, False, False]
        [DB.attrIsPK plain, DB.attrIsSerial plain, DB.attrIsUnique plain]
      assertBool "повторный nullable сохраняет признак" (DB.attrIsNullable (DB.nullable props))
  , TestCase do
      let notes = DB.table "notes" (DB.column "body" (DB.nullable DB.text) <> DB.column "author" DB.text)
      (rows, invalid) <- DB.runSqlAction ":memory:" do
        DB.create notes
        let insertBody body = DB.executeAction "INSERT INTO notes VALUES (?, 'Ada')" (Sql.Only body)
        insertBody (Nothing :: Maybe Text)
        insertBody (Just ("O'Neil" :: Text))
        rows <- DB.queryAction_ "SELECT body FROM notes ORDER BY rowid"
        conn <- ask
        invalid <- liftIO $ try @Sql.SQLError (Sql.execute_ conn "INSERT INTO notes VALUES ('text', NULL)")
        pure (rows, invalid)
      assertEqual "NULL и обычное значение" (map Sql.Only [Nothing, Just ("O'Neil" :: Text)]) rows
      assertEqual "другой столбец остаётся обязательным" (Left Sql.ErrorConstraint) (first Sql.sqlError invalid)
  ]

updateTests :: Test
updateTests = TestList
  [ TestCase do
      rows <- withStock do
        DB.executeAction_ "CREATE TRIGGER keep_key BEFORE UPDATE OF shop, item ON stock BEGIN SELECT RAISE(ABORT, 'key in SET'); END"
        DB.update (Stock 1 "A's" 1 42)
        readStock
      assertEqual "обновлены оба поля только у строки с полным ключом"
        [Stock 1 "A's" 1 42, Stock 1 "B's" 2 5, Stock 2 "B's" 1 6] rows
  , TestCase do
      rows <- withStock do
        DB.update (Stock 2 "absent" 2 0)
        readStock
      assertEqual "отсутствующий ключ ничего не меняет" initialStock rows
  , TestCase do
      (key, rows) <- withUsers do
        key <- DB.insert (User DB.auto "Alice")
        DB.update (User key "O'Neil")
        rows <- DB.queryAction_ @User "SELECT * FROM users"
        pure (key, rows)
      assertEqual "другая таблица с одним ключом" [User key "O'Neil"] rows
  ]

deleteTests :: Test
deleteTests = TestList
  [ TestCase do
      rows <- withStock do
        DB.delete (DB.schema @Stock)
          ["shop" .< (2 :: Int), "label" .== ("B's" :: Text)]
        readStock
      assertEqual "каждое условие по отдельности выбирает лишнюю строку"
        [Stock 1 "A" 1 4, Stock 2 "B's" 1 6] rows
  , TestCase do
      (survivors, users) <- withStock do
        DB.create (DB.schema @User)
        void $ DB.insert (User DB.auto "Ada")
        DB.delete (DB.schema @Stock) ["label" .== ("B's" :: Text)]
        DB.delete (DB.schema @User) ["name" .== ("Ada" :: Text)]
        (,) <$> readStock <*> DB.find @User []
      assertEqual "удалены обе подходящие строки" [Stock 1 "A" 1 4] survivors
      assertEqual "удаление из второй таблицы" [] users
  , TestCase do
      (unmatched, empty) <- withStock do
        DB.delete (DB.schema @Stock) ["shop" .> (2 :: Int)]
        unmatched <- readStock
        DB.delete (DB.schema @Stock) []
        DB.delete (DB.schema @Stock) []
        empty <- readStock
        pure (unmatched, empty)
      assertEqual "условию не соответствует ни одна строка" initialStock unmatched
      assertEqual "пустой фильтр удаляет все строки" [] empty
  ]
