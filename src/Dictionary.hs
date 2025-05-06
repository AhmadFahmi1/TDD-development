{-# LANGUAGE NoImplicitPrelude #-}
module Dictionary
  ( Dictionary
  , empty, insert, lookup, delete
  , size, toList, fromList
  , countIf
  ) where

import Prelude
  ( Show(..), Eq(..), Ord(..)
  , Bool(..), Int, Maybe(..)
  , foldl, length, ($) )

import qualified BST as B

-- | Abstract dictionary (BST wrapper, but callers can’t see that).
newtype Dictionary k v = Dict (B.BST k v)
  deriving (Show, Eq)

empty :: Dictionary k v
empty = Dict B.empty

insert :: Ord k => k -> v -> Dictionary k v -> Dictionary k v
insert k v (Dict t) = Dict (B.insert k v t)

lookup :: Ord k => k -> Dictionary k v -> Maybe v
lookup k (Dict t) = B.lookup k t

delete :: Ord k => k -> Dictionary k v -> Dictionary k v
delete k (Dict t) = Dict (B.delete k t)

size :: Dictionary k v -> Int
size (Dict t) = length (B.inOrder t)

fromList :: Ord k => [(k,v)] -> Dictionary k v
fromList = foldl (\d (k,v) -> insert k v d) empty

toList :: Dictionary k v -> [(k,v)]
toList (Dict t) = B.inOrder t

countIf :: (v -> Bool) -> Dictionary k v -> Int
countIf p (Dict t) = B.countIf p t
