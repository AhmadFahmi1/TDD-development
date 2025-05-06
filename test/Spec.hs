module Main (main) where

import System.IO  (hSetEncoding, stdout, stderr, utf8)
import Test.Tasty (defaultMain, testGroup)

import qualified BSTSpec
import qualified DictionarySpec
import qualified DictionaryProps

main :: IO ()
main = do
  hSetEncoding stdout utf8   -- Windows console fix
  hSetEncoding stderr utf8
  defaultMain $
    testGroup "all-tests"
      [ BSTSpec.tests
      , DictionarySpec.tests
      , DictionaryProps.props
      ]
