{-# LANGUAGE ScopedTypeVariables #-}
module BSTSpec (tests) where

import Prelude hiding (lookup)
import Test.Tasty
import Test.Tasty.HUnit
import BST


grp_empty :: TestTree
grp_empty = testGroup "empty"
  [ testCase "### BEGIN TEST - empty produces Empty" $
      empty @?= (Empty :: BST Int Int)

  , testCase "inOrder empty is []" $
      inOrder (empty :: BST Int Int) @?= []

  , testCase "lookup on empty is Nothing" $
      lookup 1 (empty :: BST Int Int) @?= Nothing
  ]


tests :: TestTree
tests = testGroup "BST" [ grp_empty ]
