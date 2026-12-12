{-# LANGUAGE OverloadedStrings #-}

module Main where

import Control.Monad.IO.Class (liftIO)
import DataAccess.Example (User (..), exampleMain, registerUser)
import DataAccess.Prelude ((.==))
import DataAccess.Prelude qualified as DA
import Level1 (mainCalc)
import System.Environment (getArgs)

main :: IO ()
main = getArgs >>= \case
  ["orm"] -> exampleMain
  ["orm-edit"] -> DA.runSqlAction ":memory:" do
    DA.create (DA.schema @User)
    andrey <- registerUser "Andrey"
    ilya <- registerUser "Ilya"
    DA.update (andrey { userName = "Penguin!" })
    updated :: User <- DA.findOne ["id" .== userId andrey]
    liftIO $ print updated
    DA.delete (DA.schema @User) ["id" .== userId ilya]
    remaining <- DA.find @User []
    liftIO $ print remaining
    DA.drop (DA.schema @User)
  _ -> mainCalc >>= either putStrLn print
