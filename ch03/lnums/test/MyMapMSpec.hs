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
      let actual = myMapM (return . (+ 1)) ([] :: [Int])

      -- verify
      actual `shouldReturn` []

    it "collects the results of the action" $ do
      -- exercise
      let actual = myMapM (return . (+ 1)) [1, 2, 3 :: Int]

      -- verify
      actual `shouldReturn` [2, 3, 4]

    it "runs the actions in list order" $ do
      -- set up
      logRef <- newIORef []
      let record x = modifyIORef logRef (x :) >> return x

      -- exercise
      _ <- myMapM record [1, 2, 3 :: Int]

      -- verify
      readIORef logRef `shouldReturn` [3, 2, 1]

    it "matches the standard mapM" $
      property $ \xs ->
        ioProperty $ do
          -- exercise
          actual <- myMapM (return . (* 2)) xs

          -- verify
          expected <- mapM (return . (* 2)) xs
          return (actual === (expected :: [Int]))

  describe "myMapM_" $ do
    it "does nothing for an empty list" $ do
      -- exercise
      let actual = myMapM_ (return . (+ 1)) ([] :: [Int])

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
