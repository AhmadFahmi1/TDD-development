{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
module BSTSpec (tests) where

import Prelude hiding (lookup)
import Data.List (isPrefixOf)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import BST

---------------------------------------------------------------------
tests :: TestTree
tests = testGroup "BST"
  [ grp_empty
  , grp_insert
  , grp_lookup
  , grp_delete
  , grp_inOrder
  , grp_rotateLeft
  , grp_rotateRight
  , grp_displayEntries
  , grp_displayTree
  , grp_countIf
  , grp_isBST
  , grp_height
  ]

---------------------------------------------------------------------
grp_empty = testGroup "empty"
  [ testCase "### BEGIN TEST - empty produces Empty" $
      empty @?= (Empty :: BST Int Int)
  , testCase "inOrder empty is []" $
      inOrder (empty :: BST Int Int) @?= []
  , testCase "lookup on empty is Nothing" $
      lookup 1 (empty :: BST Int Int) @?= Nothing
  ]

---------------------------------------------------------------------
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

---------------------------------------------------------------------
grp_lookup = testGroup "lookup"
  [ testCase "left branch" $
      let t = foldr (uncurry insert) empty [(2,"root"),(1,"L")]
      in  lookup 1 t @?= Just "L"

  , testCase "right branch" $
      let t = foldr (uncurry insert) empty [(2,"root"),(3,"R")]
      in  lookup 3 t @?= Just "R"

  , testCase "missing key" $
      lookup 99 (insert 1 () empty) @?= Nothing
  ]

---------------------------------------------------------------------
grp_delete = testGroup "delete"
  [ testCase "delete leaf" $
      let t  = insert 1 () empty
      in  lookup 1 (delete 1 t) @?= Nothing

  , testCase "delete node with one child" $
      let t0 = foldr (uncurry insert) empty [(2,'b'),(1,'a')]
      in  length (inOrder (delete 1 t0)) @?= 1

  , testCase "delete node with two children keeps BST property" $
      let t0 = foldr (uncurry insert) empty [(2,'b'),(1,'a'),(3,'c')]
      in  isBST (delete 2 t0) @? "broken BST property"
  ]

---------------------------------------------------------------------
grp_inOrder = testGroup "inOrder"
  [ testCase "ascending order" $
      let t = foldr (uncurry insert) empty [(2,()),(1,()),(3,())]
      in  map fst (inOrder t) @?= [1,2,3]

  , testProperty "### BEGIN TEST - inOrder length <= node count" $
      \(xs :: [(Int,Char)]) ->
        let t = foldr (uncurry insert) empty xs
        in  length (inOrder t) <= length xs

  , testCase "### BEGIN TEST - inOrder empty list property" $
      inOrder (empty :: BST Int Char) @?= []
  ]

---------------------------------------------------------------------
grp_rotateLeft = testGroup "rotateLeft"
  [ testCase "rotateLeft preserves inOrder sequence" $
      let t = foldr (uncurry insert) empty [(1,'a'),(2,'b'),(3,'c')]
      in  inOrder t @?= inOrder (rotateLeft t)

  , testCase "rotateLeft no-op with leaf" $
      rotateLeft (insert 1 () empty) @?= insert 1 () empty
  ]

---------------------------------------------------------------------
grp_rotateRight = testGroup "rotateRight"
  [ testCase "rotateRight preserves inOrder sequence" $
      let t = foldr (uncurry insert) empty [(3,'c'),(2,'b'),(1,'a')]
      in  inOrder t @?= inOrder (rotateRight t)

  , testCase "rotateRight no-op with leaf" $
      rotateRight (insert 1 () empty) @?= insert 1 () empty
  ]

---------------------------------------------------------------------
grp_displayEntries = testGroup "displayEntries"
  [ testCase "contains arrow" $
      "->" `elem` words (displayEntries (insert 1 'x' empty)) @? "missing arrow"

  , testCase "### BEGIN TEST - includes key" $
      "1" `elem` words (displayEntries (insert 1 'x' empty)) @? "missing key"

  , testCase "### BEGIN TEST - newline terminated" $
      last (displayEntries (insert 1 'x' empty)) @?= '\n'
  ]

---------------------------------------------------------------------
grp_displayTree = testGroup "displayTree"
  [ testCase "single node format" $
      displayTree (insert 1 "root" empty) @?= "1 \"root\"\n"

  , testCase "### BEGIN TEST - has at least one indented line (right child)" $
      let t  = foldr (uncurry insert) empty [(1,"a"),(2,"b")]
          indented = any (isPrefixOf "    ") (lines (displayTree t))
      in  assertBool "no indented line found" indented
  ]

---------------------------------------------------------------------
grp_countIf = testGroup "countIf"
  [ testCase "predicate matches two" $
      let t = foldr (uncurry insert) empty [(1,5),(2,8),(3,10)]
      in  countIf (>6) t @?= 2

  , testCase "none match" $
      countIf (>100) (insert 1 1 empty) @?= 0

  , testCase "### BEGIN TEST - all match" $
      let t = foldr (uncurry insert) empty [(1,5),(2,8)]
      in  countIf (const True) t @?= 2
  ]

---------------------------------------------------------------------
grp_isBST = testGroup "isBST"
  [ testProperty "insert always produces a BST" $
      \(xs :: [(Int,Int)]) ->
        let t = foldr (uncurry insert) empty xs
        in  isBST t === True

  , testCase "### BEGIN TEST - hand-built invalid tree fails" $
      let bad = Node (Node Empty 2 () Empty) 1 () Empty
      in  assertBool "should be invalid" (not (isBST bad))

  , testCase "### BEGIN TEST - Empty is BST" $
      assertBool "" (isBST (empty :: BST Int Char))
  ]

---------------------------------------------------------------------
grp_height = testGroup "height"
  [ testCase "single node height == 1" $
      height (insert 1 () empty) @?= 1

  , testCase "### BEGIN TEST - balanced tree height" $
      let t = foldr (uncurry insert) empty [(2,()),(1,()),(3,())]
      in  height t @?= 2

  , testCase "### BEGIN TEST - degenerate height n" $
      let t = foldl (\acc k -> insert k () acc) empty [1::Int .. 5]
      in  height t @?= 5
  ]

