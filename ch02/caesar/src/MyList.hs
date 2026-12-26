module MyList
  ( elementAt,
    indexOf,
    count,
  )
where

-- same functionality as !!
elementAt :: [a] -> Int -> a
elementAt (x : _) 0 = x
elementAt (_ : xs) n | n > 0 = elementAt xs (n - 1)
elementAt _ _ = error "elementAt: index out of range"

-- | Finds the index of a value within a list
indexOf :: Eq a => a -> [a] -> Int
indexOf x (y : ys) = if x == y then 0 else 1 + indexOf x ys
indexOf _ [] = error "element not found"

count :: Eq a => a -> [a] -> Int
count x = foldr (\y -> if x == y then (+ 1) else id) 0
