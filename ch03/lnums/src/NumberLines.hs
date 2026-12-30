module NumberLines
  ( numberLines,
    numberAllLines,
    NumberedLine,
    NumberedLines,
  )
where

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
