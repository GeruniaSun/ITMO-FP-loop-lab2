module Data.AVLSet (
    Set,
    empty,
    singleton,
    member,
    insert,
    delete,
    filter,
    map,
    foldl,
    foldr,
    toList,
    fromList,
    union,
    isBalanced,
)
where

import Prelude hiding (filter, foldl, foldr, map)
import qualified Prelude as P

data Set a = Tip | Bin Int a (Set a) (Set a)

empty :: Set a
empty = Tip

singleton :: a -> Set a
singleton value = node value Tip Tip

member :: (Ord a) => a -> Set a -> Bool
member _ Tip = False
member value (Bin _ current left right) =
    case P.compare value current of
        LT -> member value left
        EQ -> True
        GT -> member value right

insert :: (Ord a) => a -> Set a -> Set a
insert value Tip = singleton value
insert value tree@(Bin _ current left right) =
    case P.compare value current of
        LT -> balance current (insert value left) right
        EQ -> tree
        GT -> balance current left (insert value right)

delete :: (Ord a) => a -> Set a -> Set a
delete _ Tip = Tip
delete value (Bin _ current left right) =
    case P.compare value current of
        LT -> balance current (delete value left) right
        EQ -> merge left right
        GT -> balance current left (delete value right)

filter :: (a -> Bool) -> Set a -> Set a
filter _ Tip = Tip
filter predicate (Bin _ value left right) =
    let filteredLeft = filter predicate left
        filteredRight = filter predicate right
     in if predicate value
            then link filteredLeft value filteredRight
            else merge filteredLeft filteredRight

map :: (Ord b) => (a -> b) -> Set a -> Set b
map transform = foldlSet (\result value -> insert (transform value) result) empty

foldl :: (b -> a -> b) -> b -> Set a -> b
foldl = foldlSet

foldr :: (a -> b -> b) -> b -> Set a -> b
foldr = foldrSet

toList :: Set a -> [a]
toList = foldrSet (:) []

fromList :: (Ord a) => [a] -> Set a
fromList = P.foldr insert empty

union :: (Ord a) => Set a -> Set a -> Set a
union Tip right = right
union left Tip = left
union (Bin _ value leftA rightA) right =
    let (leftB, _, rightB) = splitMember value right
     in link (leftA `union` leftB) value (rightA `union` rightB)

isBalanced :: Set a -> Bool
isBalanced Tip = True
isBalanced (Bin treeHeight _ left right) =
    P.abs (height left - height right) <= 1
        && treeHeight == 1 + max (height left) (height right)
        && isBalanced left
        && isBalanced right

foldlSet :: (b -> a -> b) -> b -> Set a -> b
foldlSet _ initial Tip = initial
foldlSet combine initial (Bin _ value left right) =
    let afterLeft = foldlSet combine initial left
        afterValue = combine afterLeft value
     in foldlSet combine afterValue right

foldrSet :: (a -> b -> b) -> b -> Set a -> b
foldrSet _ initial Tip = initial
foldrSet combine initial (Bin _ value left right) =
    foldrSet combine (combine value (foldrSet combine initial right)) left

splitMember :: (Ord a) => a -> Set a -> (Set a, Bool, Set a)
splitMember _ Tip = (Tip, False, Tip)
splitMember target (Bin _ value left right) =
    case P.compare target value of
        LT ->
            let (smaller, found, middle) = splitMember target left
             in (smaller, found, link middle value right)
        EQ -> (left, True, right)
        GT ->
            let (middle, found, larger) = splitMember target right
             in (link left value middle, found, larger)

merge :: Set a -> Set a -> Set a
merge Tip right = right
merge left Tip = left
merge left right =
    case extractMin right of
        Nothing -> left
        Just (value, rest) -> link left value rest

extractMin :: Set a -> Maybe (a, Set a)
extractMin Tip = Nothing
extractMin (Bin _ value Tip right) = Just (value, right)
extractMin (Bin _ value left right) =
    case extractMin left of
        Nothing -> Just (value, right)
        Just (minimumValue, rest) -> Just (minimumValue, balance value rest right)

link :: Set a -> a -> Set a -> Set a
link left@(Bin _ leftValue leftLeft leftRight) value right
    | height left > height right + 1 =
        balance leftValue leftLeft (link leftRight value right)
link left value right@(Bin _ rightValue rightLeft rightRight)
    | height right > height left + 1 =
        balance rightValue (link left value rightLeft) rightRight
link left value right = node value left right

balance :: a -> Set a -> Set a -> Set a
balance value left right
    | height left > height right + 1 =
        case left of
            Bin _ leftValue leftLeft leftRight
                | height leftLeft >= height leftRight ->
                    node leftValue leftLeft (node value leftRight right)
                | otherwise ->
                    case leftRight of
                        Bin _ middleValue middleLeft middleRight ->
                            node
                                middleValue
                                (node leftValue leftLeft middleLeft)
                                (node value middleRight right)
                        Tip -> node leftValue leftLeft (node value leftRight right)
            Tip -> node value left right
    | height right > height left + 1 =
        case right of
            Bin _ rightValue rightLeft rightRight
                | height rightRight >= height rightLeft ->
                    node rightValue (node value left rightLeft) rightRight
                | otherwise ->
                    case rightLeft of
                        Bin _ middleValue middleLeft middleRight ->
                            node
                                middleValue
                                (node value left middleLeft)
                                (node rightValue middleRight rightRight)
                        Tip -> node rightValue (node value left rightLeft) rightRight
            Tip -> node value left right
    | otherwise = node value left right

node :: a -> Set a -> Set a -> Set a
node value left right = Bin (1 + max (height left) (height right)) value left right

height :: Set a -> Int
height Tip = 0
height (Bin treeHeight _ _ _) = treeHeight

instance (Ord a) => Eq (Set a) where
    left == right = compareSets left right == EQ

instance (Ord a) => Ord (Set a) where
    compare = compareSets

instance (Ord a) => Semigroup (Set a) where
    (<>) = union

instance (Ord a) => Monoid (Set a) where
    mempty = empty

instance Foldable Set where
    foldl = foldlSet
    foldr = foldrSet

compareSets :: (Ord a) => Set a -> Set a -> Ordering
compareSets left right = compareCursors (pushLeft left []) (pushLeft right [])

compareCursors :: (Ord a) => [Set a] -> [Set a] -> Ordering
compareCursors left right =
    case (nextValue left, nextValue right) of
        (Nothing, Nothing) -> EQ
        (Nothing, Just _) -> LT
        (Just _, Nothing) -> GT
        (Just (leftValue, leftRest), Just (rightValue, rightRest)) ->
            case P.compare leftValue rightValue of
                EQ -> compareCursors leftRest rightRest
                ordering -> ordering

pushLeft :: Set a -> [Set a] -> [Set a]
pushLeft Tip stack = stack
pushLeft tree@(Bin _ _ left _) stack = pushLeft left (tree : stack)

nextValue :: [Set a] -> Maybe (a, [Set a])
nextValue [] = Nothing
nextValue (Tip : rest) = nextValue rest
nextValue (Bin _ value _ right : rest) =
    Just (value, pushLeft right rest)
