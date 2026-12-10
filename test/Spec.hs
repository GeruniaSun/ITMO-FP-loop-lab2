{-# LANGUAGE ScopedTypeVariables #-}

module Main (main) where

import qualified Data.AVLSet as AVL
import qualified Data.Foldable as Foldable
import qualified Data.Set as Reference
import Test.Hspec
import Test.Hspec.QuickCheck (prop)
import Test.QuickCheck (Arbitrary (..))

main :: IO ()
main = hspec $ do
    describe "set public API" $ do
        it "constructs empty and singleton sets" $ do
            AVL.toAscList (AVL.empty :: AVL.Set Int) `shouldBe` []
            AVL.toAscList (AVL.singleton (7 :: Int)) `shouldBe` [7]

        it "inserts values once and returns them in ascending order" $ do
            AVL.toAscList (fromListSet [4, 2, 4, 1, 3] :: AVL.Set Int)
                `shouldBe` [1, 2, 3, 4]

        it "checks membership" $ do
            let values = fromListSet [2, 4, 6] :: AVL.Set Int
            AVL.member 4 values `shouldBe` True
            AVL.member 5 values `shouldBe` False

        it "deletes an existing or missing value" $ do
            let values = fromListSet [1, 2, 3, 4, 5] :: AVL.Set Int
            AVL.toAscList (AVL.delete 3 values) `shouldBe` [1, 2, 4, 5]
            AVL.toAscList (AVL.delete 9 values) `shouldBe` [1, 2, 3, 4, 5]
            AVL.toAscList values `shouldBe` [1, 2, 3, 4, 5]

        it "filters values" $ do
            AVL.toAscList (AVL.filter even (fromListSet [1 .. 8] :: AVL.Set Int))
                `shouldBe` [2, 4, 6, 8]

        it "maps values and removes duplicates produced by the mapping" $ do
            AVL.toAscList (AVL.map (`mod` 3) (fromListSet [1 .. 6] :: AVL.Set Int))
                `shouldBe` [0, 1, 2]

        it "folds in ascending order" $ do
            let values = fromListSet [3, 1, 2] :: AVL.Set Int
            AVL.foldr (:) [] values `shouldBe` [1, 2, 3]
            AVL.foldl (flip (:)) [] values `shouldBe` [3, 2, 1]
            Foldable.toList values `shouldBe` [1, 2, 3]

        it "unions sets and compares their public values" $ do
            let left = fromListSet [1, 3] :: AVL.Set Int
                right = fromListSet [2, 3] :: AVL.Set Int
            AVL.toAscList (AVL.union left right) `shouldBe` [1, 2, 3]
            compare left right `shouldBe` LT

    describe "Data.AVLSet properties" $ do
        prop "satisfies the left identity law" $ \(AnySet values) ->
            (appendMonoid identityMonoid values :: AVL.Set Int) == values

        prop "satisfies the right identity law" $ \(AnySet values) ->
            (appendMonoid values identityMonoid :: AVL.Set Int) == values

        prop "satisfies associativity" $ \(AnySet first) (AnySet second) (AnySet third) ->
            ((first <> second) <> third :: AVL.Set Int) == (first <> (second <> third))

        prop "insert and delete agree with Data.Set" $ \(values :: [Int]) (value :: Int) ->
            let actual = fromListSet values
                expected = Reference.fromList values
                inserted = AVL.insert value actual
                referenceInserted = Reference.insert value expected
                deleted = AVL.delete value inserted
                referenceDeleted = Reference.delete value referenceInserted
             in AVL.toAscList inserted == Reference.toAscList referenceInserted
                    && AVL.toAscList deleted == Reference.toAscList referenceDeleted

        prop "filter and map agree with Data.Set" $ \(values :: [Int]) ->
            let actual = fromListSet values
                expected = Reference.fromList values
             in AVL.toAscList (AVL.filter even actual)
                    == Reference.toAscList (Reference.filter even expected)
                    && AVL.toAscList (AVL.map (`mod` 5) actual)
                        == Reference.toAscList (Reference.map (`mod` 5) expected)

        prop "union and ordering agree with Data.Set" $ \(leftValues :: [Int]) (rightValues :: [Int]) ->
            let left = fromListSet leftValues
                right = fromListSet rightValues
                expectedLeft = Reference.fromList leftValues
                expectedRight = Reference.fromList rightValues
                actualUnion = AVL.union left right
                expectedUnion = Reference.union expectedLeft expectedRight
             in AVL.toAscList actualUnion == Reference.toAscList expectedUnion
                    && compare left right == compare expectedLeft expectedRight

fromListSet :: (Ord a) => [a] -> AVL.Set a
fromListSet = foldr AVL.insert AVL.empty

appendMonoid :: (Semigroup a) => a -> a -> a
appendMonoid = (<>)

identityMonoid :: (Monoid a) => a
identityMonoid = mempty

newtype AnySet = AnySet (AVL.Set Int)

instance Show AnySet where
    showsPrec precedence (AnySet values) =
        showParen
            (precedence > 10)
            (showString "AnySet " . shows (AVL.toAscList values))

instance Arbitrary AnySet where
    arbitrary = AnySet . fromListSet <$> arbitrary
    shrink (AnySet values) = AnySet . fromListSet <$> shrink (AVL.toAscList values)
