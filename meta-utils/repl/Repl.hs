-- | Область видимости для @make repl@. Операции библиотеки доступны
-- с префиксом DB, например @DB.findOne@.
module Repl () where

import DataAccess.Example
import DataAccess.Prelude ((.==))
import DataAccess.Prelude qualified as DB
import Level1
import Level3
