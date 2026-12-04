module Main (main) where

import Data.Foldable (traverse_)
import Data.List (nub, transpose)
import Data.List.Split (chunksOf)

data Color = Irrelevant | R | O | Y | G | B | V deriving (Eq)

type Barcode = [Color]

parse :: String -> [Barcode]
parse = fmap (fmap f) . lines
  where
    f '?' = Irrelevant
    f 'r' = R
    f 'o' = O
    f 'y' = Y
    f 'g' = G
    f 'b' = B
    f 'v' = V
    f _ = error "Bad character"

clears :: Barcode -> Bool
clears = ((||) <$> (== 0) <*> (== 1)) . length . nub . filter (/= Irrelevant)

cycleLen :: Barcode -> Int
cycleLen b = minimum [n | n <- [1 .. length b], all clears . transpose $ chunksOf n b]

part1, part2 :: [Barcode] -> Int
part1 = sum . fmap cycleLen
part2 = cycleLen . concat

main :: IO ()
main = do
  codes <- parse <$> readFile "input.txt"
  traverse_ (print . ($ codes)) [part1, part2]
