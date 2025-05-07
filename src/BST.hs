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
  , Maybe(..), otherwise
  )

data BST k v
  = Empty
  | Node (BST k v) k v (BST k v)
  deriving (Eq, Show)

empty :: BST k v
empty = Empty

-- | Insert a key/value pair.  Overwrites on duplicate keys.
insert :: Ord k => k -> v -> BST k v -> BST k v
insert k v Empty
  = Node Empty k v Empty
insert k v (Node l k' v' r)
  | k <  k'    = Node (insert k v l) k' v' r
  | k >  k'    = Node l k' v' (insert k v r)
  | otherwise  = Node l k  v  r    -- overwrite value on equal key

-- | Look up a key in the tree.
lookup :: Ord k => k -> BST k v -> Maybe v
lookup _ Empty
  = Nothing
lookup key (Node l k' v' r)
  | key <  k'    = lookup key l
  | key >  k'    = lookup key r
  | otherwise    = Just v'

delete :: Ord k => k -> BST k v -> BST k v
delete = error "TODO: delete"

inOrder :: BST k v -> [(k,v)]
inOrder = error "TODO: inOrder"

displayEntries :: (Show k, Show v) => BST k v -> String
displayEntries = error "TODO: displayEntries"

displayTree :: (Show k, Show v) => BST k v -> String
displayTree = error "TODO: displayTree"

rotateLeft, rotateRight :: BST k v -> BST k v
rotateLeft  = error "TODO: rotateLeft"
rotateRight = error "TODO: rotateRight"

countIf :: (v -> Bool) -> BST k v -> Int
countIf = error "TODO: countIf"

isBST :: Ord k => BST k v -> Bool
isBST = error "TODO: isBST"

height :: BST k v -> Int
height = error "TODO: height"
