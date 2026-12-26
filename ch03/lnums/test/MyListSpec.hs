module MyListSpec (spec) where

import Data.List (elemIndex)
import MyList (indexOf)
import Test.Hspec
import Test.QuickCheck

spec :: Spec
spec = do
  describe "indexOf" $ do
    it "finds the first element" $
      indexOf 'a' ['a' .. 'z'] `shouldBe` Just 0

    it "finds a middle element" $
      indexOf 'd' ['a' .. 'z'] `shouldBe` Just 3

    it "finds the last element" $
      indexOf 'z' ['a' .. 'z'] `shouldBe` Just 25

    it "returns the first of duplicates" $
      indexOf 'b' "abcb" `shouldBe` Just 1

    it "returns Nothing for a missing element" $
      indexOf '1' ['a' .. 'z'] `shouldBe` Nothing

    it "matches elemIndex" $
      forAll listAndValue $ \(xs, x) -> do
        -- exercise
        let actual = indexOf x xs

        -- verify
        actual `shouldBe` elemIndex x xs

    it "finds the first matching element" $
      forAll listAndValue $ \(xs, x) -> do
        -- exercise
        let actual = indexOf x xs

        -- verify
        case actual of
          Just i -> do
            xs !! i `shouldBe` x
            take i xs `shouldNotContain` [x]
          Nothing -> xs `shouldNotContain` [x]

-- | generates an arbitrary list and a value that is likely to be in the list but may not be
listAndValue :: Gen ([Int], Int)
listAndValue = do
  xs <- listOf (choose (0, 20))
  x <- choose (0, 25)
  pure (xs, x)
