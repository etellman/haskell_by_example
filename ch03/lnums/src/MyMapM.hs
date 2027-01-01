module MyMapM
  ( myMapM,
    myMapM_,
  )
where

-- | Invokes an action on every element in a list, returning the results of the actions.
myMapM ::
  Monad m =>
  (a -> m b) ->
  [a] ->
  m [b]
myMapM _ [] = pure []
myMapM f (x : xs) = do
  y <- f x
  ys <- myMapM f xs
  pure (y : ys)

-- | Invokes an action on every element in a list, discarding the results.
myMapM_ ::
  Monad m =>
  (a -> m b) ->
  [a] ->
  m ()
myMapM_ _ [] = pure ()
myMapM_ f (x : xs) = f x >> myMapM_ f xs
