module MyZipSpec (spec) where

import MyZip (myZip, myZipWith)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "myZipWith" $ do
    it "first list shorter" $
      myZipWith (+) ([1, 2] :: [Int]) [3, 4, 5] `shouldBe` [4, 6]

    it "second list shorter" $
      myZipWith (+) ([1, 2, 3] :: [Int]) [4, 5] `shouldBe` [5, 7]

    it "equal length" $
      myZipWith (+) ([1, 2, 3] :: [Int]) [4, 5, 6] `shouldBe` [5, 7, 9]

    it "two infinite input lists" $
      take 3 (myZipWith (+) ([1 ..] :: [Int]) [2 ..]) `shouldBe` [3, 5, 7]

    it "first list infinite" $
      myZipWith (+) ([1 ..] :: [Int]) [10, 11] `shouldBe` [11, 13]

    it "second list infinite" $
      myZipWith (+) [5, 6, 7] ([1 ..] :: [Int]) `shouldBe` [6, 8, 10]

    it "matches standard zipWith" $
      property $ \xs ys -> do
        -- exercise
        let actual = myZipWith (+) xs (ys :: [Int])

        -- verify
        actual `shouldBe` zipWith (+) xs ys

  describe "myZip" $ do
    it "matches standard zip" $
      property $ \xs ys -> do
        -- exercise
        let actual = myZip (xs :: [Int]) (ys :: [Int])

        -- verify
        actual `shouldBe` zip xs ys
