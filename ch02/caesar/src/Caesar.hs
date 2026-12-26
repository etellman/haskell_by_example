module Caesar
  ( rotChar,
    caesar,
    caesar135,
  )
where

import Data.Char (isDigit, isLower, isUpper)
import MyList (indexOf)

type Alphabet = String

lowerAlphabet :: Alphabet
lowerAlphabet = ['a' .. 'z']

upperAlphabet :: Alphabet
upperAlphabet = ['A' .. 'Z']

digits :: Alphabet
digits = ['0' .. '9']

-- | Rotates letters and digits, with all other characters unchanged
rotChar :: Int -> Int -> Char -> Char
rotChar letterRotation numberRotation ch
  | isLower ch = alphabetRot letterRotation lowerAlphabet
  | isUpper ch = alphabetRot letterRotation upperAlphabet
  | isDigit ch = alphabetRot numberRotation digits
  | otherwise = ch
  where
    alphabetRot p alphabet =
      let i = indexOf ch alphabet
       in alphabet !! ((i + p) `mod` length alphabet)

-- | Caesar cipher
caesar :: Int -> Int -> String -> String
caesar letterRotation numberRotation = map (rotChar letterRotation numberRotation)

-- | ROT13 for letters, ROT5 for digits; applying it twice is the identity
caesar135 :: String -> String
caesar135 = caesar 13 5
