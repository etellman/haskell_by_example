module MyListSpec (spec) where

import Control.Exception (ErrorCall, evaluate)
import MyList (elementAt)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "elementAt" $ do
    it "finds the first element" $ do
      elementAt ['a' .. 'z'] 0 `shouldBe` 'a'

    it "finds a middle element" $ do
      elementAt ['a' .. 'z'] 7 `shouldBe` 'h'

    it "finds the last element" $ do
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

outOfRange :: Selector ErrorCall
outOfRange = errorCall "elementAt: index out of range"
