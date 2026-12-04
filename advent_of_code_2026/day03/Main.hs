module Main (main) where

import Control.Lens ((^.))
import Data.Foldable (traverse_)
import Data.Set (Set)
import Data.Set qualified as S
import Linear.V2

type XY = V2 Int

data Map = Map {_trees :: Set XY, _columns :: [Int], _rows :: [Int]}

parse :: String -> Map
parse s = Map ts cs rs
  where
    ts = S.fromList [V2 x y | (y, l) <- zip [0 ..] $ lines s, (x, t) <- zip [0 ..] l, t == '#']
    cs = [S.findMin xs .. S.findMax xs]
    rs = [S.findMin ys .. S.findMax ys]
    xs = S.map (^. _x) ts
    ys = S.map (^. _y) ts

solve :: (Int -> [XY]) -> Map -> Int
solve candidates (Map ts rs cs) = sum . fmap count $ S.toList ts
  where
    count xy = length [n | n <- [1 .. minD xy], sqr xy n]
    minD (V2 x y) = min (maximum cs - x) (maximum rs - y)
    sqr xy n = and [p `S.member` ts | p <- (xy +) <$> candidates n]

part1 :: Map -> Int
part1 = solve $ \n -> [V2 0 0, V2 0 n, V2 n 0, V2 n n]

main :: IO ()
main = do
  m <- parse <$> readFile "input.txt"
  traverse_ (print . ($ m)) [part1]
