module MyZip
  ( myZipWith,
    myZip,
  )
where

-- | Combines two lists with a function.
--
-- The result is as long as the shorter list.
myZipWith ::
  -- | combines one element from each of the input lists
  (a -> b -> c) ->
  -- | the first list
  [a] ->
  -- | the second list
  [b] ->
  [c]
myZipWith _ [] _ = []
myZipWith _ _ [] = []
myZipWith f (x : xs) (y : ys) = f x y : myZipWith f xs ys

-- | Converts two lists into a single association list.
--
-- The result is as long as the shorter list.
myZip :: [a] -> [b] -> [(a, b)]
myZip = myZipWith (,)
