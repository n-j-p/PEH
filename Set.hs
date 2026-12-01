module Set
    ( Set,
     empty, 
     sing,
     memSet,
     add,
     len,
     fromList
     ) where
newtype Set a = Set [a] deriving (Show)

-- Empty set
empty :: Set a
empty = Set []

-- Singleton set
sing :: a -> Set a
sing x = Set [x]

-- Test for membership:
memSet :: Ord a => Set a -> a -> Bool
-- no element is a member of the empty set:
memSet (Set []) y = False
-- Assume Set is ordered (i.e. construct it in this way),
-- then iterate through the set elements if y is larger
-- than the first element, return True if y is equal
-- and if is smaller than the first element, return False:
memSet (Set (x:xs)) y
    | x < y     = memSet (Set xs) y
    | x == y    = True
    | otherwise = False


-- Add one element
-- listInsert sequentially (recursively) adds an element to the 
-- right place, or doesn't add if the element is already in there.
add :: Ord a => Set a -> a -> Set a
add (Set xs) y = Set (listInsert xs y)
    where
        listInsert :: Ord a => [a] -> a -> [a]
        listInsert [] y = [y]
        listInsert (x:xs) y
            | x < y     = x : listInsert xs y
            | x == y    = x : xs
            | otherwise = y : x : xs

len :: Set a -> Int
len (Set []) = 0
len (Set s) = Prelude.length s

fromList :: Ord a => [a] -> Set a
fromList xs = foldl add empty xs

