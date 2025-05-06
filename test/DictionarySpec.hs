{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
module DictionarySpec (tests) where
import Prelude hiding (lookup)
import Test.Tasty
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Dictionary

---------------------------------------------------------------------
tests :: TestTree
tests = testGroup "Dictionary"
  [ grp_empty
  , grp_insert
  , grp_lookup
  , grp_delete
  , grp_size
  , grp_fromToList
  , grp_countIf
  ]

---------------------------------------------------------------------
grp_empty = testGroup "empty"
  [ testCase "### BEGIN TEST - empty size 0" $
      size (empty :: Dictionary Int Int) @?= 0

  , testCase "lookup empty Nothing" $
      lookup 1 (empty :: Dictionary Int Int) @?= Nothing

  , testCase "toList empty is []" $
      toList (empty :: Dictionary Int Int) @?= []
  ]

---------------------------------------------------------------------
grp_insert = testGroup "insert"
  [ testCase "insert then lookup" $
      let d = insert "x" 1 empty
      in  lookup "x" d @?= Just 1

  , testCase "overwrite" $
      let d = insert 1 'b' $ insert 1 'a' empty
      in  lookup 1 d @?= Just 'b'

  , testCase "### BEGIN TEST - size++" $
      let d0 = empty
          d1 = insert 1 () d0
      in  size d1 @?= 1
  ]

---------------------------------------------------------------------
grp_lookup = testGroup "lookup"
  [ testCase "missing key" $
      lookup "zzz" (insert "x" 1 empty) @?= Nothing

  , testCase "### BEGIN TEST - multiple keys" $
      let d = foldr (uncurry insert) empty [(1,'a'),(2,'b')]
      in  lookup 2 d @?= Just 'b'

  , testCase "### BEGIN TEST - polymorphic keys" $
      let d = insert (1,2) "tuple" empty
      in  lookup (1,2) d @?= Just "tuple"
  ]

---------------------------------------------------------------------
grp_delete = testGroup "delete"
  [ testCase "delete existing" $
      let d0 = insert 1 () empty
      in  size (delete 1 d0) @?= 0

  , testCase "delete missing" $
      delete 42 (empty :: Dictionary Int ()) @?= empty

  , testCase "### BEGIN TEST - delete keeps rest intact" $
      let d0 = foldr (uncurry insert) empty [(1,'a'),(2,'b')]
          d1 = delete 1 d0
      in  lookup 2 d1 @?= Just 'b'
  ]

---------------------------------------------------------------------
grp_size = testGroup "size"
  [ testCase "size matches insert count" $
      let d = foldr (uncurry insert) empty [(1,()),(2,())]
      in  size d @?= 2

  , testCase "### BEGIN TEST - size after overwrite" $
      let d = insert 1 'b' $ insert 1 'a' empty
      in  size d @?= 1

  , testCase "### BEGIN TEST - size zero after deletes" $
      let d = insert 1 () empty
      in  size (delete 1 d) @?= 0
  ]

---------------------------------------------------------------------
grp_fromToList = testGroup "fromList / toList"
  [ testCase "round trip" $
      let xs = [(1,'a'),(2,'b')]
      in  toList (fromList xs) @?= xs

  , testCase "duplicates last-one-wins" $
      let xs = [(1,'a'),(1,'b')]
      in  lookup 1 (fromList xs) @?= Just 'b'

  , testCase "### BEGIN TEST - fromList size" $
      size (fromList [(1,'a'),(2,'b')]) @?= 2
  ]

---------------------------------------------------------------------
grp_countIf = testGroup "countIf"
  [ testCase "predicate true for two" $
      let d = fromList [(1,5),(2,8),(3,10)]
      in  countIf (>6) d @?= 2

  , testCase "none satisfy" $
      countIf (>100) (insert 1 1 empty) @?= 0

  , testCase "### BEGIN TEST - all satisfy" $
      let d = fromList [(1,5),(2,8)]
      in  countIf (const True) d @?= 2
  ]
