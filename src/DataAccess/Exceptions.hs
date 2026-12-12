-- | Объявления исключений библиотеки.
module DataAccess.Exceptions where

import Control.Exception
import Data.Text (Text)

-- | Тип исключений, кидаемых библиотекой.
-- Не лучший способ работать с ошибками, оставим его для простоты.
newtype DataAccessException = DataAccessException Text
  deriving (Eq, Show)

-- Все методы имеют реализацию по умолчанию.
instance Exception DataAccessException
