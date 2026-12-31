module Pad
  ( padLeft,
    padRight,
    padCenter,
    PadMode (..),
    pad,
  )
where

data PadMode = PadLeft | PadRight | PadCenter

-- | Adds spaces to a string to pad it to the desired length.
--
-- A string that is already at least that long is returned unchanged.
-- When centering, any odd extra space goes on the right.
pad ::
  -- | whether to add the space on the left, on the right, or on both sides
  PadMode ->
  -- | the total length, including the padding and the string
  Int ->
  -- | the string to pad
  String ->
  String
pad mode n str =
  let diff = n - length str

      -- negative m is the same as 0, so this works if the string is longer than the total length
      padSpace m = replicate m ' '
   in case mode of
        PadLeft -> padSpace diff ++ str
        PadCenter ->
          padSpace (diff `div` 2)
            ++ str
            ++ padSpace (diff `div` 2 + diff `mod` 2)
        PadRight -> str ++ padSpace diff

padLeft :: Int -> String -> String
padLeft = pad PadLeft

padRight :: Int -> String -> String
padRight = pad PadRight

padCenter :: Int -> String -> String
padCenter = pad PadCenter
