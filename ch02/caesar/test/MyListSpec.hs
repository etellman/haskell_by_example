module MyListSpec (spec) where

import Control.Exception (ErrorCall, evaluate)
import MyList (count, elementAt, indexOf)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "elementAt" $ do
    it "finds the first element" $
      elementAt ['a' .. 'z'] 0 `shouldBe` 'a'

    it "finds a middle element" $
      elementAt ['a' .. 'z'] 7 `shouldBe` 'h'

    it "finds the last element" $
      elementAt ['a' .. 'z'] 25 `shouldBe` 'z'

    it "reports an index too large" $
      property $
        forAll (listOf (arbitrary :: Gen Int)) $ \xs ->
          forAll (choose (length xs, length xs + 20)) $ \i ->
            evaluate (elementAt xs i) `shouldThrow` outOfRange

    it "reports a negative index" $
      property $
        forAll (listOf (arbitrary :: Gen Int)) $ \xs ->
          forAll (choose (-10, -1)) $ \i ->
            evaluate (elementAt xs i) `shouldThrow` outOfRange

    it "matches (!!)" $
      property $
        forAll (listOf1 (arbitrary :: Gen Int)) $ \xs ->
          forAll (choose (0, length xs - 1)) $ \i -> do
            -- exercise
            let actual = elementAt xs i

            -- verify
            actual `shouldBe` xs !! i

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
        forAll (choose (1, 100)) $ \n ->
          forAll (choose (0, n)) $ \i -> do
            -- set up
            let xs = [0 .. n]

            -- exercise
            let actual = indexOf i xs

            -- verify
            actual `shouldBe` i

  describe "count" $ do
    it "counts a list with duplicates" $ do
      -- set up
      let xs = [2, 3, 1, 3, 3, 7, 8, 3, 2] :: [Int]

      -- exercise and verify
      count 3 xs `shouldBe` 4


    it "counts in a list without duplicates" $
      property $
        forAll (choose (1, 100)) $ \n ->
          forAll (choose (0, n)) $ \i -> do
            -- set up
            let xs = [0 .. n] :: [Int]

            -- exercise
            let actual = count i xs

            -- verify
            actual `shouldBe` 1

    it "returns 0 if the value isn't present" $
      property $
        forAll (choose (1, 100)) $ \n ->
          forAll (choose (n + 1, n + 10)) $ \i -> do
            -- set up
            let xs = [0 .. n] :: [Int]

            -- exercise
            let actual = count i xs

            -- verify
            actual `shouldBe` 0

    it "matches the filter implementation" $
      property $
        forAll (listOf (choose (0, 20)) :: Gen [Int]) $ \xs ->
          forAll (choose (0, 20)) $ \i -> do
            -- exercise
            let actual = count i xs

            -- verify
            actual `shouldBe` length (filter (== i) xs)

outOfRange :: Selector ErrorCall
outOfRange = errorCall "elementAt: index out of range"
