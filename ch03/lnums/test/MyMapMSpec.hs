module MyMapMSpec (spec) where

import Data.IORef (modifyIORef, newIORef, readIORef)
import MyMapM (myMapM, myMapM_)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "myMapM" $ do
    it "returns an empty list for an empty list" $ do
      -- exercise
      let actual = myMapM plusOne ([] :: [Int])

      -- verify
      actual `shouldBe` Just []

    it "collects the results of the action" $ do
      -- exercise
      let actual = myMapM plusOne [1, 2, 3 :: Int]

      -- verify
      actual `shouldBe` Just [2, 3, 4]

    it "runs the actions in list order" $ do
      -- set up
      logRef <- newIORef []
      let record x = modifyIORef logRef (x :) >> return x

      -- exercise
      _ <- myMapM record [1, 2, 3 :: Int]

      -- verify
      readIORef logRef `shouldReturn` [3, 2, 1]

    it "matches the standard mapM" $
      property $ \xs -> do
        -- exercise
        let actual = myMapM plusOne xs :: Maybe [Int]

        -- verify
        actual === mapM plusOne xs

  describe "myMapM_" $ do
    it "does nothing for an empty list" $ do
      -- exercise
      let actual = myMapM_ plusOne ([] :: [Int])

      -- verify
      actual `shouldReturn` ()

    it "runs the actions in list order" $ do
      -- set up
      logRef <- newIORef []
      let record x = modifyIORef logRef (x :)

      -- exercise
      myMapM_ record [1, 2, 3 :: Int]

      -- verify
      readIORef logRef `shouldReturn` [3, 2, 1]

    it "succeeds when every action succeeds" $
      myMapM_ Just [1, 2, 3 :: Int] `shouldBe` Just ()

    it "stops at the first failure" $ do
      -- set up
      let check x = if x < 0 then Left x else Right ()

      -- exercise
      let actual = myMapM_ check [1, -2, -3 :: Int]

      -- verify
      actual `shouldBe` Left (-2)

-- | Adds 1, in any monad.
plusOne :: Monad m => Int -> m Int
plusOne x = pure (x + 1)
