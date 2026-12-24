module MyList
  ( elementAt,
  )
where

-- same functionality as !!
elementAt :: [a] -> Int -> a
elementAt (x : _) 0 = x
elementAt (_ : xs) n | n > 0 = elementAt xs (n - 1)
elementAt _ _ = error "elementAt: index out of range"
