module NumberLinesSpec (spec) where

import NumberLines
  ( numberAllLines,
    numberLines,
    prettyNumberedLines,
  )
import Pad (PadMode (PadLeft))
import Test.Hspec

spec :: Spec
spec = do
  describe "numberAllLines" $ do
    it "numbers all the lines" $ do
      -- setup
      let xs = ["abc", "def", "ghi"]

      -- exercise
      let numbered = numberAllLines xs

      -- verify
      numbered `shouldBe` [(Just 1, "abc"), (Just 2, "def"), (Just 3, "ghi")]

  describe "numberLines" $ do
    it "numbers only short lines" $ do
      -- setup
      let xs = ["ab", "cd", "efg", "hi"]
      let nl = numberLines (const True) ((< 3) . length)

      -- exercise
      let numbered = nl xs

      -- verify
      numbered `shouldBe` [(Just 1, "ab"), (Just 2, "cd"), (Nothing, "efg"), (Just 4, "hi")]

    it "numbers and increments only long lines" $ do
      -- setup
      let xs = ["abc", "d", "efg", "hi"]
      let isLong = (> 2) . length
      let nl = numberLines isLong isLong

      -- exercise
      let numbered = nl xs

      -- verify
      numbered `shouldBe` [(Just 1, "abc"), (Nothing, "d"), (Just 2, "efg"), (Nothing, "hi")]

  describe "prettyNumberedLines" $ do
    it "prints an empty list of lines" $ do
      -- exercise
      let actual = prettyNumberedLines PadLeft (numberAllLines [])

      -- verify
      actual `shouldBe` []

    it "prints with padded line numbers" $ do
      -- setup
      let cs = ["a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k"]

      -- exercise
      let actual = prettyNumberedLines PadLeft (numberAllLines cs)

      -- verify
      actual
        `shouldBe` [ " 1 a",
                     " 2 b",
                     " 3 c",
                     " 4 d",
                     " 5 e",
                     " 6 f",
                     " 7 g",
                     " 8 h",
                     " 9 i",
                     "10 j",
                     "11 k"
                   ]
