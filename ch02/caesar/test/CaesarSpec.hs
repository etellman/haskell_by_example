module CaesarSpec (spec) where

import Caesar (caesar, caesar135, indexOf, rotChar)
import Control.Exception (evaluate)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "indexOf" $ do
    it "finds the first element" $
      indexOf 'a' ['a' .. 'z'] `shouldBe` 0

    it "finds a middle element" $
      indexOf 'd' ['a' .. 'z'] `shouldBe` 3

    it "finds the last element" $
      indexOf 'z' ['a' .. 'z'] `shouldBe` 25

    it "returns the first of duplicates" $
      indexOf 'b' "abcb" `shouldBe` 1

    it "throws for a missing element" $
      evaluate (indexOf '1' ['a' .. 'z']) `shouldThrow` errorCall "element not found"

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

    it "works with integers" $
      property $
        forAll (choose (1, 100)) $ \n -> do
          forAll (choose (0, n)) $ \i -> do
            -- set up
            let xs = [0 .. n]

            -- exercise
            let actual = indexOf i xs

            -- verify
            actual `shouldBe` i

  describe "rotChar" $ do
    it "rotates letters" $
      property $ \m ->
        rotChar 3 m 'a' `shouldBe` 'd'

    it "rolls around with letters" $
      property $ \m ->
        rotChar 3 m 'z' `shouldBe` 'c'

    it "rotates numbers" $
      property $ \n ->
        rotChar n 2 '4' `shouldBe` '6'

    it "rolls around with numbers" $
      property $ \n ->
        rotChar n 7 '8' `shouldBe` '5'

    it "round-trips with rotations that add up to the alphabet length" $
      property $
        forAll arbitraryASCIIChar $ \c ->
          property $ \n m -> do
            -- exercise
            let actual = (rotChar n m . rotChar (26 - n) (10 - m)) c

            -- verify
            actual `shouldBe` c

    it "identity rotations don't do anything" $
      property $
        forAll arbitraryASCIIChar $ \c ->
          forAll (elements [0, 26]) $ \n ->
            forAll (elements [0, 10]) $ \m ->
              rotChar n m c `shouldBe` c

  describe "caesar" $ do
    it "rotates by 3 and 7" $
      caesar 3 7 "abc12" `shouldBe` "def89"

    it "rolls around" $
      caesar 5 3 "xyz89" `shouldBe` "cde12"

    it "encodes 'Hello, World 123!'" $
      caesar 3 2 "Hello, World 123!" `shouldBe` "Khoor, Zruog 345!"

    it "encodes an empty string" $
      property $ \n m ->
        caesar n m "" `shouldBe` ""

    it "round-trips with rotations that add up to the alphabet length" $
      property $ \(ASCIIString s) ->
        property $ \n m -> do
          -- exercise
          let actual = (caesar n m . caesar (26 - n) (10 - m)) s

          -- verify
          actual `shouldBe` s

    it "round-trips with negative of original rotations" $
      property $ \(ASCIIString s) ->
        property $ \n m -> do
          -- exercise
          let actual = (caesar n m . caesar (-n) (-m)) s

          -- verify
          actual `shouldBe` s

    it "0 and 26 are identity rotations" $
      property $ \(ASCIIString s) ->
        forAll (elements [0, 26]) $ \n ->
          forAll (elements [0, 10]) $ \m ->
            caesar n m s `shouldBe` s

    it "the length doesn't change" $
      property $ \(ASCIIString s) ->
        property $ \n m ->
          length (caesar n m s) `shouldBe` length s

  describe "caesar135" $ do
    it "encodes 'Hello, World 123!'" $
      caesar135 "Hello, World 123!" `shouldBe` "Uryyb, Jbeyq 678!"

    it "round trip is identity" $
      property $ \(ASCIIString s) ->
        (caesar135 . caesar135) s `shouldBe` s
