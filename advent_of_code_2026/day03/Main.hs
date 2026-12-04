module Main (main) where

import Control.Lens ((^.))
import Data.Foldable (traverse_)
import Data.Set (Set)
import Data.Set qualified as S
import Linear.V2

type XY = V2 Word

data Map = Map {_trees :: Set XY, _columns :: [Word], _rows :: [Word]}

parse :: String -> Map
parse s = Map ts cs rs
  where
    ts = S.fromList [V2 x y | (y, l) <- zip [0 ..] $ lines s, (x, t) <- zip [0 ..] l, t == '#']
    cs = [S.findMin xs .. S.findMax xs]
    rs = [S.findMin ys .. S.findMax ys]
    xs = S.map (^. _x) ts
    ys = S.map (^. _y) ts

solve :: (Map -> XY -> Word -> Bool) -> Map -> Int
solve sqr m@(Map ts cs rs) = sum . fmap count $ S.toList ts
  where
    count p@(V2 x y) = length [n | n <- [1 .. min (maximum cs - x) (maximum rs - y)], sqr m p n]

part1 :: Map -> Int
part1 = solve sqr
  where
    sqr (Map ts _ _) p n = and [xy `S.member` ts | xy <- (p +) <$> [V2 0 0, V2 0 n, V2 n 0, V2 n n]]

main :: IO ()
main = do
  m <- parse <$> readFile "input.txt"
  traverse_ (print . ($ m)) [part1]
