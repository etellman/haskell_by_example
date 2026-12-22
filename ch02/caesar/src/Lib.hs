module Lib
  ( someFunc,
    square,
  )
where

someFunc :: IO ()
someFunc = putStrLn "someFunc"

square :: Int -> Int
square x = x * x
