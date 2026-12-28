module MyLines
  ( myLines,
  )
where

myLines :: String -> [String]
myLines "" = []
myLines xs =
  case ys of
    [] -> [y]
    _ : ys' -> y : myLines ys'
  where
    (y, ys) = break (== '\n') xs
