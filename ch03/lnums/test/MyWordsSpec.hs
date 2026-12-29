module MyWordsSpec (spec) where

import MyWords (myWords)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "myWords" $ do
    it "empty string" $
      myWords "" `shouldBe` []

    it "two words" $
      myWords "ab cd" `shouldBe` ["ab", "cd"]

    it "mixed separators" $
      myWords "ab \n\tcd" `shouldBe` ["ab", "cd"]

    it "only space" $
      myWords " " `shouldBe` []

    it "three words" $
      myWords "abc  def   ghi" `shouldBe` ["abc", "def", "ghi"]

    it "ignores a trailing space" $
      myWords "abc " `shouldBe` ["abc"]

    it "ignores a leading space" $
      myWords " abc" `shouldBe` ["abc"]

    it "matches the standard function" $
      property $
        forAll (listOf (elements "abc \t\n")) $ \s -> do
          -- exercise
          let actual = myWords s

          -- verify
          actual `shouldBe` words s
