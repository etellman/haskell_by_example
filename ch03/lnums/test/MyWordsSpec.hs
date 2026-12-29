module MyWordsSpec (spec) where

import MyWords (myUnwords, myWords)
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

    it "matches the standard words function" $
      property $
        forAll (listOf (elements "abc \t\n")) $ \s -> do
          -- exercise
          let actual = myWords s

          -- verify
          actual `shouldBe` words s

  describe "myUnwords" $ do
    it "no words" $
      myUnwords [] `shouldBe` ""

    it "one word" $
      myUnwords ["abc"] `shouldBe` "abc"

    it "two words" $
      myUnwords ["abc", "def"] `shouldBe` "abc def"

    it "trailing empty word" $
      myUnwords ["abc", "def", ""] `shouldBe` "abc def "

    it "matches the standard unwords function" $
      property $
        forAll (listOf (listOf arbitraryASCIIChar)) $ \ss -> do
          -- exercise
          let actual = myUnwords ss

          -- verify
          actual `shouldBe` unwords ss

    it "round trip" $
      property $
        forAll (listOf (listOf1 (elements ['a' .. 'z']))) $ \ss -> do
          -- exercise
          let actual = (myWords . myUnwords) ss

          -- verify
          actual `shouldBe` ss
