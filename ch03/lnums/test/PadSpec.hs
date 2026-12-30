module PadSpec (spec) where

import Data.Char (isSpace)
import Pad (padCenter, padLeft, padRight)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "padLeft" $ do
    it "a short string" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padLeft 5 str

      -- verify
      actual `shouldBe` "  abc"

    it "a long string" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padLeft 2 str

      -- verify
      actual `shouldBe` "abc"

    it "no padding needed" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padLeft 3 str

      -- verify
      actual `shouldBe` "abc"

    it "pads arbitrary strings" $
      forAll paddingAndString $ \(padding, str) -> do
        -- exercise
        let actual = padLeft padding str

        -- verify
        length actual `shouldBe` max padding (length str)
        length (takeWhile isSpace actual) `shouldBe` padding - length str
        dropWhile isSpace actual `shouldBe` str

  describe "padRight" $ do
    it "pads a short string" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padRight 5 str

      -- verify
      actual `shouldBe` "abc  "

    it "a long string" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padRight 2 str

      -- verify
      actual `shouldBe` "abc"

    it "no padding needed" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padRight 3 str

      -- verify
      actual `shouldBe` "abc"

    it "pads arbitrary strings" $
      forAll paddingAndString $ \(padding, str) -> do
        -- exercise
        let actual = padRight padding str

        -- verify
        length actual `shouldBe` max padding (length str)
        length (takeWhile isSpace (reverse actual)) `shouldBe` padding - length str
        reverse (dropWhile isSpace (reverse actual)) `shouldBe` str

  describe "padCenter" $ do
    it "pads a short string with symmetric padding" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padCenter 5 str

      -- verify
      actual `shouldBe` " abc "

    it "pads a short string with asymmetric padding" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padCenter 6 str

      -- verify
      actual `shouldBe` " abc  "

    it "a long string" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padCenter 2 str

      -- verify
      actual `shouldBe` "abc"

    it "no padding needed" $ do
      -- set up
      let str = "abc"

      -- exercise
      let actual = padCenter 3 str

      -- verify
      actual `shouldBe` "abc"

    it "pads arbitrary strings" $
      forAll paddingAndString $ \(padding, str) -> do
        -- exercise
        let actual = padCenter padding str

        -- verify
        length actual `shouldBe` max padding (length str)
        length (takeWhile isSpace actual) `shouldBe` (padding - length str) `div` 2
        length (takeWhile isSpace (reverse actual))
          `shouldBe` (padding - length str) `div` 2 + (padding - length str) `mod` 2

        let noLeftPad = dropWhile isSpace actual
        let noPad = reverse $ dropWhile isSpace (reverse noLeftPad)
        noPad `shouldBe` str

-- | generates a padding and an arbitrary lower-case string
paddingAndString :: Gen (Int, String)
paddingAndString = do
  str <- listOf1 (choose ('a', 'z'))
  padding <- choose (length str, length str + 5)
  pure (padding, str)
