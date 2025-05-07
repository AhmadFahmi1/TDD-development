{-# LANGUAGE ScopedTypeVariables #-}
{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use camelCase" #-}
module DictionarySpec (tests) where

import Prelude hiding (lookup)
import Test.Tasty
import Test.Tasty.HUnit
import Dictionary (Dictionary, empty, size, lookup, toList)

grp_empty :: TestTree
grp_empty = testGroup "empty"
  [ testCase "### BEGIN TEST - empty size 0" $
      size (empty :: Dictionary Int Int) @?= 0

  , testCase "lookup empty Nothing" $
      lookup 1 (empty :: Dictionary Int Int) @?= Nothing

  , testCase "toList empty is []" $
      toList (empty :: Dictionary Int Int) @?= []
  ]

tests :: TestTree
tests = testGroup "Dictionary" [ grp_empty ]
