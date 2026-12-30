module MyList
  ( indexOf,
  )
where

-- | Finds the first index of a value within a list, if the value is present.
indexOf :: Eq a => a -> [a] -> Maybe Int
indexOf x (y : ys) = if x == y then Just 0 else fmap (1 +) (indexOf x ys)
indexOf _ [] = Nothing
