-- | Предоставляет вычислительный контекст для запуска SQL запросов,
-- а так же поднимает в него функции из библиотеки.
module DataAccess.SqlAction where

import Control.Applicative
import Control.Monad.Reader
import Data.Int
import Database.SQLite.Simple qualified as Sql

-- | Монада, в которой можно запускать SQL-запросы.
-- По-хорошему это должен быть трансформер, однако для простоты оставим монаду.
newtype SqlAction a = SqlAction (ReaderT Sql.Connection IO a)
  deriving newtype (Functor, Applicative, Alternative)
  deriving newtype (Monad, MonadIO, MonadFail, MonadReader Sql.Connection)

runSqlAction :: FilePath -> SqlAction a -> IO a
runSqlAction dbPath (SqlAction action) =
  Sql.withConnection dbPath (runReaderT action)

liftSqlAction
  :: (Sql.Connection -> Sql.Query -> param -> IO result)
  -> Sql.Query -> param -> SqlAction result
liftSqlAction func query param = do
  conn <- ask
  liftIO $ func conn query param

lastInsertRowIdAction :: SqlAction Int64
lastInsertRowIdAction = ask >>= liftIO . Sql.lastInsertRowId

executeAction :: Sql.ToRow param => Sql.Query -> param -> SqlAction ()
executeAction = liftSqlAction Sql.execute

executeAction_ :: Sql.Query -> SqlAction ()
executeAction_ query = liftSqlAction Sql.execute query ()

queryAction
  :: (Sql.ToRow param, Sql.FromRow result)
  => Sql.Query -> param -> SqlAction [result]
queryAction = liftSqlAction Sql.query

queryAction_ :: Sql.FromRow result => Sql.Query -> SqlAction [result]
queryAction_ query = liftSqlAction Sql.query query ()
