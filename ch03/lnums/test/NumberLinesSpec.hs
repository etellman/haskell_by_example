module NumberLinesSpec (spec) where

import NumberLines (numberAllLines, numberLines)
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
