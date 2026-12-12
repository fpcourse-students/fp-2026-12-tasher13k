-- | Покомпонентные вычисления с эффектами.
module Level3 where

import Control.Monad.Trans.Class
import Control.Monad.Writer.Strict
import Data.Bifunctor (bimap)
import Data.Foldable (foldlM)
import Data.Functor.Identity
import MetaUtils (todo, todoImpl, todoTransImpl)


-- 3.1. Два независимых журнала.
--
-- В ДЗ 10 Point выполнял вычисление отдельно для каждой координаты.
-- PointT добавляет эффекты внутри каждой из них. Реализуйте Functor, Applicative,
-- Monad и MonadTrans. Затем с помощью Writer сложите координаты списка точек.
-- Каждая координата ведёт свой журнал с числами через точку с запятой.
-- runPoint (sumPointsLogged [mkPoint 1 2, mkPoint 3 4])
--   ~> ((4, "1;3;"), (6, "2;4;"))

newtype PointT m a = PointT { runPointT :: (m a, m a) }
  deriving (Eq, Show)

type Point = PointT Identity

mkPoint :: a -> a -> Point a
mkPoint x y = PointT (Identity x, Identity y)

runPoint :: Point a -> (a, a)
runPoint (PointT (Identity x, Identity y)) = (x, y)

todoTransImpl ''Functor ''PointT

todoTransImpl ''Applicative ''PointT

todoTransImpl ''Monad ''PointT

todoImpl ''MonadTrans ''PointT

sumPointsLogged :: [Point Int] -> Point (Int, String)
sumPointsLogged = unwrap . foldlM folder 0 . map wrap
  where
    wrap :: Point Int -> PointT (Writer String) Int
    wrap (runPoint -> (x, y)) = PointT (pure x, pure y)

    folder :: Int -> PointT (Writer String) Int -> PointT (Writer String) Int
    folder = todo "folder"

    unwrap :: PointT (Writer String) Int -> Point (Int, String)
    unwrap = PointT . bimap (pure . runWriter) (pure . runWriter) . runPointT
