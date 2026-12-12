module SpecLevel3 where

import Control.Monad.Trans.Class (lift)
import Level3
import Test.Prelude

tests :: NamedTests
tests = nameTests 3
  [ TestList
      [ TestCase $ assertEqual "fmap действует в обеих координатах"
          ([2, 3], [10 :: Int]) (runPointT (fmap (+ 1) (PointT ([1, 2], [9]))))
      , TestCase $ assertEqual "покомпонентное сложение с журналами"
          ((4, "1;3;"), (6, "2;4;")) $
          runPoint (sumPointsLogged [mkPoint 1 2, mkPoint 3 4])
      , TestCase $ assertEqual "пустой список" ((0, ""), (0, "")) (runPoint (sumPointsLogged []))
      , TestCase $ assertEqual "две независимые последовательности"
          ([3, 4], [20 :: Int]) $ runPointT $
          PointT ([1, 2], [10]) >>= \x -> PointT ([x + 2], [x * 2])
      , TestCase $ assertEqual "lift сохраняет внутренние альтернативы"
          ([1, 2], [1, 2 :: Int]) (runPointT (lift [1, 2]))
      , TestCase $ assertEqual "эффекты функций независимы"
          (Nothing, Just (7 :: Int)) $ runPointT $
          PointT (Nothing, Just (+ 2)) <*> PointT (Just 1, Just 5)
      , TestCase $ assertEqual "pure заполняет обе координаты"
          (Just True, Just True) (runPointT (pure True))
      ]
  ]
