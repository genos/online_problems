module Main (main) where

import Data.Foldable (traverse_)
import Data.IntMap.Strict (assocs, fromListWith)
import Data.List (sortOn)
import Data.Ord (Down (..))

sortedByCount :: [String] -> [Int]
sortedByCount =
  fmap fst
    . sortOn (Down . snd)
    . assocs
    . fromListWith (+)
    . fmap ((,1 :: Int) . read)

part1, part2 :: [Int] -> Int
part1 = product . take 3
part2 = product . take 3 . reverse

main :: IO ()
main = do
  xs <- sortedByCount . lines <$> readFile "input.txt"
  traverse_ (print . ($ xs)) [part1, part2]
