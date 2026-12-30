module MyWords (myWords, myUnwords) where

import Data.Char (isSpace)

-- | Implements the standard words function.
myWords :: String -> [String]
myWords str =
  case break isSpace trimmed of
    ("", _) -> []
    (first, rest) -> first : myWords rest
  where
    trimmed = dropWhile isSpace str

-- | Implements the standard unwords function.
myUnwords :: [String] -> String
myUnwords [] = ""
myUnwords [w] = w
myUnwords (w : ws) = w ++ " " ++ myUnwords ws
