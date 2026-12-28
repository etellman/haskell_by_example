module MyLinesSpec (spec) where

import MyLines (myLines)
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

    it "matches the standard lines function" $
      property $
        forAll (listOf (elements "abc\n")) $ \s -> do
          -- exercise
          let actual = myLines s

          -- verify
          actual `shouldBe` lines s
