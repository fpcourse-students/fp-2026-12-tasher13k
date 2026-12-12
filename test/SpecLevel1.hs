module SpecLevel1 where

import Control.Monad.Except
import Control.Monad.State.Strict
import Data.Functor.Identity
import Level1
import System.Environment (withArgs)
import Test.Prelude

tests :: NamedTests
tests = nameTests 1
  [ TestCase $ assertEqual "результат и счётчик" (runState (runExceptT checkpoint) 0) prediction
  , treeTests
  , TestList [eitherTests, errorTests]
  , calculatorTests
  ]

-- Эта сигнатура проверяет, что для обхода достаточно двух интерфейсов MTL.
genericSum :: (MonadError TooBigTreeError m, MonadState Int m) => Int -> Tree Integer -> m Integer
genericSum = sumTree

treeTests :: Test
treeTests = TestList
  [ check "лист" 1 Leaf (Right 0, 1)
  , check "нулевой лимит" 0 Leaf (Left TooBigTreeError, 1)
  , check "ровно на границе" 5 tree (Right 5, 5)
  , check "граница превышена" 4 tree (Left TooBigTreeError, 5)
  , check "правое поддерево не читается после ошибки" 1
      (Node (Node Leaf 2 Leaf) 1 (error "лишнее посещение")) (Left TooBigTreeError, 2)
  , TestCase $ assertEqual "другой порядок эффектов и ненулевой начальный счётчик"
      (Right (5, 15)) (runStateT (genericSum 15 tree) 10)
  , TestCase $ assertEqual "обход проверяет исходное состояние" (Left TooBigTreeError)
      (runStateT (genericSum 14 tree) 10)
  ]
  where
    tree = Node (Node Leaf (-3) Leaf) 8 Leaf
    check name limit input result = TestCase $
      assertEqual name result (sumTreeDelimited limit input)

eitherTests :: Test
eitherTests = TestList
  [ propertyToTest "успешное связывание" $ \(x :: Int) ->
      fromT (toT (Right x :: Either String Int) >>= pure . (+ 1)) === Right (x + 1)
  , TestCase $ assertEqual "Left пропускает продолжение" (Left "first" :: Either String Int) $
      fromT (toT (Left "first") >>= error "продолжение не должно вычисляться")
  , TestCase $ assertEqual "bind сохраняет первую ошибку и уже совершённые действия"
      (Left "stop" :: Either String Int, "ab") $ flip runState "" $ runEitherT do
        x <- EitherT (modify (++ "a") >> pure (Right (4 :: Int)))
        _ <- EitherT (modify (++ "b") >> pure (Left "stop" :: Either String ()))
        lift (modify (++ "c"))
        pure x
  , TestCase $ assertEqual "lift выполняет действие ровно один раз"
      (Right 11 :: Either String Int, 12 :: Int) $
      runState (runEitherT (lift (state (\s -> (s, s + 1))))) 11
  , TestCase $ assertEqual "внутренние альтернативы lift сохраняются"
      [Right 4, Right 5 :: Either String Int] (runEitherT (lift [4, 5]))
  ]

errorTests :: Test
errorTests = TestList
  [ TestCase $ assertEqual "перехватывается ошибка" (Right 4 :: Either String Int) $
      fromT (throwError "oops" `catchError` (pure . length))
  , TestCase $ assertEqual "успех пропускает обработчик" (Right 3 :: Either String Int) $
      fromT (pure 3 `catchError` error "лишний обработчик")
  , TestCase $ assertEqual "сохраняется ошибка обработчика" (Left "handler" :: Either String Int) $
      fromT (throwError "first" `catchError` const (throwError "handler"))
  ]

calculatorTests :: Test
calculatorTests = TestList $ map calc
  [ ([], Left "Input error: at least one number expected")
  , (["23"], Right 23)
  , (["30", "5", "2"], Right 3)
  , (["30", "bad"], Left "Input error: bad is invalid number")
  , (["30", "0", "bad"], Left "Input error: bad is invalid number")
  , (["30", "0"], Left "Eval error: Division by zero!")
  , (["30", "0", "5"], Left "Eval error: Division by zero!")
  ]
  where
    calc (args, expected) = TestCase $
      withArgs args mainCalc >>= assertEqual (show args) expected
