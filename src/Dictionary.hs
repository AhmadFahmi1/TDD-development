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

newtype Dictionary k v = Dict (B.BST k v)
  deriving (Show, Eq)

empty :: Dictionary k v                           ; empty = Dict (error "BST.empty")
insert :: Ord k => k -> v -> Dictionary k v -> Dictionary k v
insert _ _ _ = error "Dict.insert – stub"
lookup :: Ord k => k -> Dictionary k v -> Maybe v
lookup _ _ = error "Dict.lookup – stub"
delete :: Ord k => k -> Dictionary k v -> Dictionary k v
delete _ _ = error "Dict.delete – stub"
size :: Dictionary k v -> Int
size _ = 0
fromList :: Ord k => [(k,v)] -> Dictionary k v
fromList _ = error "Dict.fromList – stub"
toList :: Dictionary k v -> [(k,v)]
toList _ = []
countIf :: (v -> Bool) -> Dictionary k v -> Int
countIf _ _ = 0
