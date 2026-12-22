module CaesarSpec (spec) where

import Caesar (indexOf)
import Control.Exception (evaluate)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "indexOf" $ do
    it "finds the first element" $ do
      indexOf 'a' ['a' .. 'z'] `shouldBe` 0

    it "finds a middle element" $ do
      indexOf 'd' ['a' .. 'z'] `shouldBe` 3

    it "finds the last element" $ do
      indexOf 'z' ['a' .. 'z'] `shouldBe` 25

    it "returns the first of duplicates" $ do
      indexOf 'b' "abcb" `shouldBe` 1

    it "throws for a missing element" $ do
      evaluate (indexOf '1' ['a' .. 'z']) `shouldThrow` anyErrorCall

    it "round-trips with (!!)" $
      property $
        forAll (choose (0, 25)) $ \i -> do
          -- set up
          let alphabet = ['a' .. 'z']
              c = alphabet !! i

          -- exercise
          let actual = indexOf c alphabet

          -- verify
          actual `shouldBe` i
