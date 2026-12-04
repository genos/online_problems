module Main (main) where

import Data.Foldable (traverse_)
import Data.List (nub, transpose)
import Data.List.Split (chunksOf)

data Color = Q | R | O | Y | G | B | V deriving (Eq)

type Barcode = [Color]

parse :: String -> [Barcode]
parse = fmap (fmap f) . lines
  where
    f '?' = Q
    f 'r' = R
    f 'o' = O
    f 'y' = Y
    f 'g' = G
    f 'b' = B
    f 'v' = V
    f x = error $ "Bad character " <> [x]

shortest :: Barcode -> Int
shortest b = minimum [n | n <- [1 .. length b], all ok . transpose $ chunksOf n b]
  where
    ok = ((||) <$> (== 0) <*> (== 1)) . length . nub . filter (/= Q)

part1, part2 :: [Barcode] -> Int
part1 = sum . fmap shortest
part2 = shortest . concat

main :: IO ()
main = do
  codes <- parse <$> readFile "input.txt"
  traverse_ (print . ($ codes)) [part1, part2]
