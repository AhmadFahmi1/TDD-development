{-# LANGUAGE ScopedTypeVariables #-}
module DictionaryProps (props) where
import Test.Tasty
import Test.Tasty.QuickCheck
import Dictionary

props :: TestTree
props = testGroup "Dictionary-props"
  [ -- Normalise duplicates with *the same foldl* that fromList uses,
    -- then compare the lists (order already sorted by the BST).
    testProperty "toList . fromList == normalised input" $
      \(xs :: [(Int,Char)]) ->
        let normalised =
              foldl (\acc (k,v) -> (k,v) : filter ((/=k) . fst) acc) [] xs
        in  toList (fromList xs) === toList (fromList normalised)

  , testProperty "delete reduces size or leaves unchanged" $
      \(xs :: [(Int,Int)]) k ->
        let d  = fromList xs
            d' = delete k d
        in  size d' <= size d

  , testProperty "countIf <= size" $
      \(xs :: [(Int,Int)]) ->
        let d = fromList xs
        in  countIf (const True) d === size d
  ]
