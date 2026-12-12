{-# LANGUAGE DeriveAnyClass #-}
{-# LANGUAGE OverloadedStrings #-}

module DataAccess.Example where

import Control.Monad.IO.Class
import Data.Int
import Data.Text (Text)
import Data.Text qualified as Text
import Data.Text.IO qualified as T
import DataAccess.Prelude ((.==))
import DataAccess.Prelude qualified as DA
import GHC.Generics
import MetaUtils (todo)

data User = User
  { userId :: !Int64
  , userName :: !Text
  }
  deriving stock (Show, Eq)
  deriving stock Generic -- Генерируем мета-информацию для структуры.
  deriving anyclass DA.ToRow -- Даём библиотеке сгенерировать инстанс по Generic.
  deriving anyclass DA.FromRow

instance DA.ToSchema User where
  schema = DA.table "users" $
       DA.column "id" DA.serial
    <> DA.column "name" (DA.unique DA.text)

exampleMain :: IO ()
exampleMain = DA.runSqlAction ":memory:" do
  DA.create (DA.schema :: DA.Schema User)
  n <- DA.insert User { userId = DA.auto, userName = "Andrey" }
  m <- DA.insert User { userId = DA.auto, userName = "Ilya" }
  liftIO $ T.putStrLn $ "Last added ids: " <> Text.pack (show n) <> ", " <> Text.pack (show m)
  user :: User <- DA.findOne ["id" .== n]
  liftIO $ print user

registerUser :: Text -> DA.SqlAction User
registerUser = todo ("registerUser" :: String)
