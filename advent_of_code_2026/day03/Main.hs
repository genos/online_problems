module Main (main) where

import Data.Foldable (traverse_)
import Data.Set (Set)
import Data.Set qualified as S
import Linear.V2

type XY = V2 Int

data Map = Map {_trees :: Set XY, _size :: {-# UNPACK #-} !Int}

parse :: String -> Map
parse s = Map ts sz
  where
    ts = S.fromList [V2 x y | (y, l) <- zip [0 ..] ls, (x, t) <- zip [0 ..] l, t == '#']
    sz = length ls
    ls = lines s

solve :: (Int -> [[XY]]) -> Map -> Int
solve candidates (Map ts sz) = sum . fmap count $ S.toList ts
  where
    count xy = sum [sqrs xy n | n <- [1 .. sz]]
    sqrs xy n = length . filter (sqr xy) $ candidates n
    sqr xy = all ((`S.member` ts) . (xy +))

part1, part2 :: Map -> Int
part1 = solve $ \n -> [[V2 0 n, V2 n 0, V2 n n]]
part2 = solve $ \n -> [[V2 a b, V2 (-b) a, V2 (a - b) n] | a <- [0 .. n - 1], let b = n - a]

main :: IO ()
main = do
  m <- parse <$> readFile "input.txt"
  traverse_ (print . ($ m)) [part1, part2]
