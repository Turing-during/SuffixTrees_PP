data SuffixTree = Leaf Int | Node [(String, SuffixTree)] 
                deriving (Eq, Show)

------------------------------------------------------

isPrefix :: String -> String -> Bool
isPrefix "" _ = True
isPrefix _ "" = False
isPrefix (p:ps) (c:cs) = p == c && isPrefix ps cs

removePrefix :: String -> String -> String
removePrefix "" word = word
{-
removePrefix (p:ps) (c:cs) = removePrefix ps cs
-}
removePrefix (_:ps) (_:cs) = removePrefix ps cs

suffixes :: [a] -> [[a]]
suffixes [] = []
-- suffixes word@(c:cs) = word : suffixes cs
suffixes word@(_:cs) = word : suffixes cs

isSubstring :: String -> String -> Bool
isSubstring sub word = any (isPrefix sub) (suffixes word)

findSubstrings :: String -> String -> [Int]
findSubstrings sub word = [index | (index, suffix) <- zip [0..] (suffixes word), isPrefix sub suffix]

------------------------------------------------------

getIndices :: SuffixTree -> [Int]
getIndices (Leaf index) = [index]
-- getIndices (Node ((_, sufTree):xs)) = getIndices sufTree ++ getIndices (Node xs)
-- getIndices _ = []
getIndices (Node ts) = concatMap (getIndices . snd) ts

partition :: Eq a => [a] -> [a] -> ([a], [a], [a])
partition [] second = ([], [], second)
partition first [] = ([], first, [])
partition first@(x:xs) second@(y:ys) =
    if x == y
        then (x : prefix, first', second')
        else ([], first, second)
    where
        (prefix, first', second') = partition xs ys
{-
findSubstrings' :: String -> SuffixTree -> [Int]
findSubstrings' "" (Leaf i) = [i]
findSubstrings' _ (Leaf _) = []
findSubstrings' string (Node []) = []
findSubstrings' string (Node ((label, tree):ts))
    | prefix == "" && residual /= "" = findSubstrings' string (Node ts) 
    | otherwise = findSubstrings' residual tree ++ findSubstrings' string (Node ts)
    where
        (prefix, residual, _) = partition string label
        -}

findSubstrings' :: String -> SuffixTree -> [Int]
findSubstrings' string (Leaf i) = [i | string == ""]
findSubstrings' string (Node ts) = concatMap search ts
    where
        search :: (String, SuffixTree) -> [Int]
        search (label, tree)
            | resString == "" = getIndices tree
            | resLabel == "" = findSubstrings' resString tree
            | otherwise = []
            where
                (_, resString, resLabel) = partition string label

------------------------------------------------------

insert :: (String, Int) -> SuffixTree -> SuffixTree
insert (string, index) (Node ts) = Node (go ts)
    where
        go [] = [(string, Leaf index)]

        go ((label, tree) : rest)
            | prefix == "" = (label, tree) : go rest
            | prefix == label = (label, insert (residual, index) tree) : rest
            | otherwise = (prefix, Node [(residual', tree), (residual, Leaf index)]) : rest
            where
                (prefix, residual, residual') = partition string label
insert ("", index) (Leaf old) = Leaf old
insert(string, index) (Leaf old) = Node [("", Leaf old), (string, Leaf index)]
{-
insert (string, index) (Node []) = Node [(string, Leaf index)]
insert (string, index) (Node ((label, tree) : ts))
    | prefix == "" = Node ((label, tree) : insert (string, index) (Node ts))
    | prefix == label = insert (residual, index) tree
    | otherwise = Node ((prefix, Node [(residual, Leaf index), (residual', tree)]) : ts)
    where
        (prefix, residual, residual') = partition string label
        -}

-- This function is given
buildTree :: String -> SuffixTree 
buildTree s
  = foldl (flip insert) (Node []) (zip (suffixes s) [0..])

------------------------------------------------------
-- Part IV

longestRepeatedSubstring :: SuffixTree -> String
longestRepeatedSubstring 
  = undefined

------------------------------------------------------
-- Example strings and suffix trees...

s1 :: String
s1 
  = "banana"

s2 :: String
s2 
  = "mississippi"

t1 :: SuffixTree
t1 
  = Node [("banana", Leaf 0), 
          ("a", Node [("na", Node [("na", Leaf 1), 
                                   ("", Leaf 3)]), 
                     ("", Leaf 5)]), 
          ("na", Node [("na", Leaf 2), 
                       ("", Leaf 4)])]

t2 :: SuffixTree
t2 
  = Node [("mississippi", Leaf 0), 
          ("i", Node [("ssi", Node [("ssippi", Leaf 1), 
                                    ("ppi", Leaf 4)]), 
                      ("ppi", Leaf 7), 
                      ("", Leaf 10)]), 
          ("s", Node [("si", Node [("ssippi", Leaf 2), 
                                   ("ppi", Leaf 5)]), 
                      ("i", Node [("ssippi", Leaf 3), 
                                  ("ppi", Leaf 6)])]), 
          ("p", Node [("pi", Leaf 8), 
                      ("i", Leaf 9)])]


