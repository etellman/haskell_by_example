module CaesarSpec (spec) where

import Caesar (indexOf, rotChar)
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

  describe "rotChar" $ do
    it "rotates by 3" $ do
      -- exercise
      let actual = rotChar 3 'a'

      actual `shouldBe` 'd'

    it "rolls around after z" $ do
      -- exercise
      let actual = rotChar 5 'z'

      actual `shouldBe` 'e'

    it "round-trips with rotations that add up to 26" $
      property $
        forAll (choose (1, 25)) $ \n ->
          forAll arbitraryASCIIChar $ \c -> do
            -- exercise
            let actual = (rotChar n . rotChar (26 - n)) c

            -- verify
            actual `shouldBe` c

    it "0 and 26 are identity rotations" $
      property $
        forAll (elements [0, 26]) $ \n ->
          forAll arbitraryASCIIChar $ \c -> do
            -- exercise
            let actual = rotChar n c

            -- verify
            actual `shouldBe` c
