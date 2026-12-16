{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-orphans #-}

module Main (main) where

import qualified Data.AVLSet as AVL
import qualified Data.Foldable as Foldable
import qualified Data.Set as Set
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..))

instance (Ord a, Arbitrary a) => Arbitrary (AVL.Set a) where
    arbitrary = AVL.fromList <$> arbitrary
    shrink values = AVL.fromList <$> shrink (AVL.toList values)

instance (Show a) => Show (AVL.Set a) where
    show = show . AVL.toList

main :: IO ()
main = hspec $ do
    describe "set public API" $ do
        it "constructs empty and singleton sets" $ do
            AVL.toList (AVL.empty :: AVL.Set Int) `shouldBe` []
            AVL.toList (AVL.singleton (7 :: Int)) `shouldBe` [7]

        it "inserts values once and returns them in ascending order" $ do
            AVL.toList (AVL.fromList ([4, 2, 4, 1, 3] :: [Int]))
                `shouldBe` [1, 2, 3, 4]

        it "checks membership" $ do
            let values = AVL.fromList ([2, 4, 6] :: [Int])
            AVL.member 4 values `shouldBe` True
            AVL.member 5 values `shouldBe` False

        it "deletes an existing or missing value" $ do
            let values = AVL.fromList ([1, 2, 3, 4, 5] :: [Int])
            AVL.toList (AVL.delete 3 values) `shouldBe` [1, 2, 4, 5]
            AVL.toList (AVL.delete 9 values) `shouldBe` [1, 2, 3, 4, 5]
            AVL.toList values `shouldBe` [1, 2, 3, 4, 5]

        it "filters values" $ do
            AVL.toList (AVL.filter even (AVL.fromList ([1 .. 8] :: [Int])))
                `shouldBe` [2, 4, 6, 8]

        it "maps values and removes duplicates produced by the mapping" $ do
            AVL.toList (AVL.map (`mod` 3) (AVL.fromList ([1 .. 6] :: [Int])))
                `shouldBe` [0, 1, 2]

        it "folds in ascending order" $ do
            let values = AVL.fromList ([3, 1, 2] :: [Int])
            AVL.foldr (:) [] values `shouldBe` [1, 2, 3]
            AVL.foldl (flip (:)) [] values `shouldBe` [3, 2, 1]
            Foldable.toList values `shouldBe` [1, 2, 3]

        it "unions sets and compares their public values" $ do
            let left = AVL.fromList ([1, 3] :: [Int])
                right = AVL.fromList ([2, 3] :: [Int])
            AVL.toList (AVL.union left right) `shouldBe` [1, 2, 3]
            compare left right `shouldBe` LT

        it "reports whether a set is balanced" $ do
            AVL.isBalanced AVL.empty `shouldBe` True
            AVL.isBalanced (AVL.fromList ([1 .. 100] :: [Int])) `shouldBe` True

    describe "Data.AVLSet properties" $ do
        prop "satisfies the left identity law" $ \(values :: AVL.Set Int) ->
            mempty <> values == values

        prop "satisfies the right identity law" $ \(values :: AVL.Set Int) ->
            values <> mempty == values

        prop "satisfies associativity" $
            \(first :: AVL.Set Int) (second :: AVL.Set Int) (third :: AVL.Set Int) ->
                (first <> second) <> third == first <> (second <> third)

        prop "insert and delete agree with Data.Set" $
            \(actual :: AVL.Set Int) (value :: Int) ->
                let expected = Set.fromList (AVL.toList actual)
                    inserted = AVL.insert value actual
                    referenceInserted = Set.insert value expected
                    deleted = AVL.delete value inserted
                    referenceDeleted = Set.delete value referenceInserted
                 in AVL.toList inserted == Set.toList referenceInserted
                        && AVL.toList deleted == Set.toList referenceDeleted

        prop "filter and map agree with Data.Set" $ \(actual :: AVL.Set Int) ->
            let expected = Set.fromList (AVL.toList actual)
             in AVL.toList (AVL.filter even actual)
                    == Set.toList (Set.filter even expected)
                    && AVL.toList (AVL.map (`mod` 5) actual)
                        == Set.toList (Set.map (`mod` 5) expected)

        prop "union and ordering agree with Data.Set" $
            \(left :: AVL.Set Int) (right :: AVL.Set Int) ->
                let expectedLeft = Set.fromList (AVL.toList left)
                    expectedRight = Set.fromList (AVL.toList right)
                    actualUnion = AVL.union left right
                    expectedUnion = Set.union expectedLeft expectedRight
                 in AVL.toList actualUnion == Set.toList expectedUnion
                        && compare left right == compare expectedLeft expectedRight

        prop "remains balanced after random insertions and deletions" $
            \(initial :: AVL.Set Int) (operations :: [(Bool, Int)]) ->
                let applyOperation values (shouldInsert, value) =
                        if shouldInsert
                            then AVL.insert value values
                            else AVL.delete value values
                    intermediateSets = scanl applyOperation initial operations
                 in all AVL.isBalanced intermediateSets
