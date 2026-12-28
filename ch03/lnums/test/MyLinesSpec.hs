module MyLinesSpec (spec) where

import MyLines (myLines, myUnlines)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "myLines" $ do
    it "empty line" $
      myLines "" `shouldBe` []

    it "single new line" $
      myLines "\n" `shouldBe` [""]

    it "single line" $
      myLines "abc" `shouldBe` ["abc"]

    it "two lines" $
      myLines "abc\ndef" `shouldBe` ["abc", "def"]

    it "three lines" $
      myLines "abc\ndef\nghi" `shouldBe` ["abc", "def", "ghi"]

    it "empty line in the middle" $
      myLines "abc\ndef\n\nghi" `shouldBe` ["abc", "def", "", "ghi"]

    it "ignores a trailing newline" $
      myLines "abc\n" `shouldBe` ["abc"]

    it "keeps all but one of multiple trailing newlines" $
      myLines "abc\n\n\n" `shouldBe` ["abc", "", ""]

    it "matches the standard function" $
      property $
        forAll (listOf (elements "abc\n")) $ \s -> do
          -- exercise
          let actual = myLines s

          -- verify
          actual `shouldBe` lines s

  describe "myUnlines" $ do
    it "no lines" $
      myUnlines [] `shouldBe` ""

    it "one line" $
      myUnlines ["abc"] `shouldBe` "abc\n"

    it "two lines" $
      myUnlines ["abc", "def"] `shouldBe` "abc\ndef\n"

    it "trailing empty line" $
      myUnlines ["abc", "def", ""] `shouldBe` "abc\ndef\n\n"

    it "matches the standard function" $
      property $
        forAll (listOf (listOf arbitraryASCIIChar)) $ \ss -> do
          -- exercise
          let actual = myUnlines ss

          -- verify
          actual `shouldBe` unlines ss

    it "round trip" $
      property $
        forAll (listOf (listOf (elements ['a' .. 'z']))) $ \ss -> do
          -- exercise
          let actual = (myLines . myUnlines) ss

          -- verify
          actual `shouldBe` ss
