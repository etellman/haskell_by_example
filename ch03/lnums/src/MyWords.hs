module MyWords (myWords) where

import Data.Char (isSpace)

-- | implements the standard words function
myWords :: String -> [String]
myWords str =
  case break isSpace trimmed of
    ("", _) -> []
    (first, rest) -> first : myWords rest
  where
    trimmed = dropWhile isSpace str
