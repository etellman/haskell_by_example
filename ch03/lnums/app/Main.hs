module Main (main) where

import Data.Char (toUpper)

main :: IO ()
main = do
  line <- getLine
  let upperCaseLine = map toUpper line
  putStrLn upperCaseLine
