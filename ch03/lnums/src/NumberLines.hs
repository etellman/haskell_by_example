module NumberLines
  ( numberLines,
    numberAllLines,
    prettyNumberedLines,
    NumberedLine,
    NumberedLines,
  )
where

import Pad (PadMode, pad)

type NumberedLine = (Maybe Int, String)

type NumberedLines = [NumberedLine]

-- | Selectively numbers lines.
--
-- Numbers start at 1. A line that is not numbered is paired with 'Nothing'.
numberLines ::
  -- | True iff the counter should be incremented after this line
  (String -> Bool) ->
  -- | True iff this line should get a number
  (String -> Bool) ->
  -- | the lines to number
  [String] ->
  NumberedLines
numberLines shouldIncr shouldNumber text =
  let go :: Int -> [String] -> NumberedLines
      go _ [] = []
      go counter (x : xs) =
        let mNumbering = if shouldNumber x then Just counter else Nothing
            newCounter = if shouldIncr x then counter + 1 else counter
         in (mNumbering, x) : go newCounter xs
   in go 1 text

-- | Numbers all the lines.
numberAllLines :: [String] -> NumberedLines
numberAllLines = numberLines (const True) (const True)

-- | Formats numbered lines into strings
prettyNumberedLines ::
  -- | How to pad line numbers
  PadMode ->
  -- | The lines to format
  NumberedLines ->
  -- | Lines with their formatted numbers
  [String]
prettyNumberedLines _ [] = []
prettyNumberedLines mode lineNums =
  let (numbers, text) = unzip lineNums
      numberStrings = map (maybe "" show) numbers
      maxLength = maximum (map length numberStrings)
      paddedNumbers = map (pad mode maxLength) numberStrings
   in zipWith (\n l -> n ++ " " ++ l) paddedNumbers text
