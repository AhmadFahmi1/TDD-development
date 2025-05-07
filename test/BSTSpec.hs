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
tests = testGroup "BST"
  [ grp_empty
  , grp_insert
  ]


grp_insert :: TestTree
grp_insert = testGroup "insert"
  [ testCase "insert at root" $
      let t = insert 1 "a" empty
      in  lookup 1 t @?= Just "a"

  , testCase "overwrite existing key" $
      let t = insert 1 "b" $ insert 1 "a" empty
      in  lookup 1 t @?= Just "b"

  , testCase "ordered property root < right" $
      let t = insert 2 'b' $ insert 1 'a' empty
      in  case t of
            Node _ k _ _ -> k @?= 1
            _            -> assertFailure "not a Node"

  , testCase "### BEGIN TEST - bulk insert builds expected size" $
      let pairs = [(1,()),(2,()),(3,()),(4,())]
      in  length (inOrder (foldr (uncurry insert) empty pairs)) @?= 4
  ]

