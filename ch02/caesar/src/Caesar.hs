module Caesar
  ( indexOf,
    rotChar,
    caesar,
  )
where

import Data.Char (isLower, isUpper)

type Alphabet = String

lowerAlphabet :: Alphabet
lowerAlphabet = ['a' .. 'z']

upperAlphabet :: Alphabet
upperAlphabet = ['A' .. 'Z']

-- digits :: Alphabet
-- digits = ['0' .. '9']

indexOf :: Char -> String -> Int
indexOf ch (x : xs) = if x == ch then 0 else 1 + indexOf ch xs
indexOf _ [] = error "character not found"

-- isMisc :: Char -> Bool
-- isMisc char = char `notElem` lowerAlphabet ++ upperAlphabet ++ digits

upperRot :: Int -> Char -> Char
upperRot n ch = upperAlphabet !! ((indexOf ch upperAlphabet + n) `mod` 26)

lowerRot :: Int -> Char -> Char
lowerRot n ch = lowerAlphabet !! ((indexOf ch lowerAlphabet + n) `mod` 26)

rotChar :: Int -> Char -> Char
rotChar n ch
  | isLower ch = lowerRot n ch
  | isUpper ch = upperRot n ch
  | otherwise = ch

caesar :: Int -> String -> String
caesar n = map (rotChar n)
