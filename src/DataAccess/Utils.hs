module DataAccess.Utils where

mWhen :: Monoid m => Bool -> m -> m
mWhen cond value = if cond then value else mempty

mUnless :: Monoid m => Bool -> m -> m
mUnless = mWhen . not

zipFilter :: (a -> Bool) -> [a] -> [b] -> ([a], [b])
zipFilter p xs ys = unzip $ filter (p . fst) $ zip xs ys
