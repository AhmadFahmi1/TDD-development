{-# LANGUAGE NoImplicitPrelude #-}
module BST
  ( BST(..)
  , empty, insert, lookup, delete
  , inOrder, displayEntries, displayTree
  , rotateLeft, rotateRight
  , countIf
  , isBST, height
  ) where

import Prelude
  ( Show(..), Eq(..), Ord(..)
  , Bool(..), Int, String
  , Num(..), (.), error
  , Maybe(..), otherwise, maybe , ($)
  , (++) , (+), replicate, unlines, map, all, (&&), max)

data BST k v
  = Empty
  | Node (BST k v) k v (BST k v)
  deriving (Eq, Show)

empty :: BST k v
empty = Empty


insert :: Ord k => k -> v -> BST k v -> BST k v
insert k v Empty = Node Empty k v Empty
insert k v (Node l k' v' r)
    | k < k'    = balance $ Node (insert k v l) k' v' r
    | k > k'    = balance $ Node l k' v' (insert k v r)
    | otherwise = Node l k v r
 

-- rebalance a tree if one side is two taller than the other.
balance :: BST k v -> BST k v
balance t@(Node l k v r)
  | hl == hr + 2
  , Node _ _ _ lr <- l           -- definitely non‑empty
  , height lr > height (leftSub l)
  = rotateRight (Node (rotateLeft l) k v r)

  | hr == hl + 2
  , Node rl _ _ _ <- r
  , height rl > height (rightSub r)
  = rotateLeft  (Node l k v (rotateRight r))

  | otherwise = t
  where
    hl = height l
    hr = height r

    leftSub  Empty            = Empty
    leftSub  (Node ll _ _ _)  = ll
    rightSub Empty            = Empty
    rightSub (Node _ _ _ rr)  = rr
balance t = t 



lookup :: Ord k => k -> BST k v -> Maybe v
lookup _ Empty
  = Nothing
lookup key (Node l k' v' r)
  | key <  k'    = lookup key l
  | key >  k'    = lookup key r
  | otherwise    = Just v'

delete :: Ord k => k -> BST k v -> BST k v
delete _ Empty = Empty
delete k (Node l k' v' r)
  | k < k'    = Node (delete k l) k' v' r
  | k > k'    = Node l k' v' (delete k r)
  | otherwise = fuse l r

  where
    fuse Empty t' = t'
    fuse t' Empty = t'
    fuse t1 t2    =
      let (kmin, vmin, t2') = extractMin t2
      in  Node t1 kmin vmin t2'

    extractMin (Node Empty kx vx rx) = (kx, vx, rx)
    extractMin (Node lx    kx vx rx) =
      let (km, vm, lx') = extractMin lx
      in  (km, vm, Node lx' kx vx rx)
inOrder :: BST k v -> [(k,v)]
inOrder Empty = []
inOrder (Node l k v r) = inOrder l ++ [(k,v)] ++ inOrder r

displayEntries :: (Show k, Show v) => BST k v -> String
displayEntries =
  unlines . map (\(k,v) -> show k ++ " -> " ++ show v) . inOrder

displayTree :: (Show k, Show v) => BST k v -> String
displayTree = go 0
  where
    go _ Empty = ""
    go n (Node l k v r) =
         go (n+4) r
      ++ replicate n ' ' ++ show k ++ " " ++ show v ++ "\n"
      ++ go (n+4) l

rotateLeft, rotateRight :: BST k v -> BST k v
rotateLeft (Node a x vx (Node b y vy c)) =
  Node (Node a x vx b) y vy c
rotateLeft t = t
rotateRight (Node (Node a x vx b) y vy c) =
  Node a x vx (Node b y vy c)
rotateRight t = t


countIf :: (v -> Bool) -> BST k v -> Int
countIf _ Empty = 0
countIf p (Node l _ v r) =
    (if p v then 1 else 0)
  + countIf p l
  + countIf p r


isBST :: Ord k => BST k v -> Bool
isBST = go Nothing Nothing
  where
    go _  _  Empty              = True
    go lo hi (Node l k _ r) =
         maybe True (< k) lo
      && maybe True (> k) hi
      && go lo (Just k) l
      && go (Just k) hi r

height :: BST k v -> Int
height Empty               = 0
height (Node l _ _ r)      = 1 + max (height l) (height r)


