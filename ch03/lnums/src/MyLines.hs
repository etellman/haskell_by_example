module MyLines (myLines, myUnlines) where

-- | Implements the standard lines function.
myLines :: String -> [String]
myLines "" = []
myLines xs =
  case ys of
    [] -> [y]
    _ : ys' -> y : myLines ys'
  where
    (y, ys) = break (== '\n') xs

-- | Implements the standard unlines function.
myUnlines :: [String] -> String
myUnlines = foldr (\s ss -> s ++ "\n" ++ ss) ""
