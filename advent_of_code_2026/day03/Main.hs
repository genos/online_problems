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

minD :: Map -> XY -> Word
minD (Map _ cs rs) (V2 x y) = min (maximum cs - x) (maximum rs - y)

-- sqr :: Map -> XY -> (Map -> XY -> [XY]) -> Bool
-- sqr m@(Map ts _ _) xy f = and [p `S.member` ts | p <- f m xy]

solve :: (Map -> XY -> Word -> Bool) -> Map -> Int
solve f m@(Map ts _ _) = sum . fmap count $ S.toList ts
  where
    count xy = length [n | n <- [1 .. minD m xy], f m xy n]

part1 :: Map -> Int
part1 = solve f
  where
    f (Map ts _ _) xy n = and [p `S.member` ts | p <- (xy +) <$> [V2 0 0, V2 0 n, V2 n 0, V2 n n]]

main :: IO ()
main = do
  m <- parse <$> readFile "input.txt"
  traverse_ (print . ($ m)) [part1]
