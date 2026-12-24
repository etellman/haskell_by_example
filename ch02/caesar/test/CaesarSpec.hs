module CaesarSpec (spec) where

import Caesar (caesar, indexOf, rotChar)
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
      evaluate (indexOf '1' ['a' .. 'z']) `shouldThrow` errorCall "character not found"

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
        forAll arbitraryASCIIChar $ \c ->
          forAll (choose (-25, 25)) $ \n -> do
            -- exercise
            let actual = (rotChar n . rotChar (26 - n)) c

            -- verify
            actual `shouldBe` c

    it "0 and 26 are identity rotations" $
      property $
        forAll arbitraryASCIIChar $ \c ->
          forAll (elements [0, 26]) $ \n -> do
            -- exercise
            let actual = rotChar n c

            -- verify
            actual `shouldBe` c

  describe "caesar" $ do
    it "rotates by 3" $ do
      caesar 3 "abc" `shouldBe` "def"

    it "rolls around after z" $
      caesar 5 "xyz" `shouldBe` "cde"

    it "encodes 'Hello, World!'" $
      caesar 3 "Hello, World!" `shouldBe` "Khoor, Zruog!"

    it "encodes an empty string" $
      caesar 3 "" `shouldBe` ""

    it "round-trips with rotations that add up to 26" $
      property $ \(ASCIIString s) ->
        forAll (choose (-25, 25)) $ \n -> do
          -- exercise
          let actual = (caesar n . caesar (26 - n)) s

          -- verify
          actual `shouldBe` s

    it "round-trips with negative of original rotations" $
      property $ \(ASCIIString s) ->
        forAll (choose (-25, 25)) $ \n -> do
          -- exercise
          let actual = (caesar n . caesar (-n)) s

          -- verify
          actual `shouldBe` s

    it "0 and 26 are identity rotations" $
      property $ \(ASCIIString s) ->
        forAll (elements [0, 26]) $ \n ->
          (caesar n s) `shouldBe` s

    it "the length doesn't change" $
      property $ \(ASCIIString s) ->
        forAll (choose (-50, 50)) $ \n ->
          length (caesar n s) `shouldBe` length s
