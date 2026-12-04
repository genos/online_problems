module Main (main) where

import Control.Lens ((^.))
import Data.Set (Set)
import Data.Set qualified as S
import Linear.V2

type XY = V2 Word

data Map = Map {_trees :: Set XY, _columns :: [Word], _rows :: [Word]}

parse :: String -> Map
parse s = Map ts cs rs
  where
    ts = S.fromList [V2 x y | (y, l) <- zip [0 ..] $ lines s, (x, t) <- zip [0 ..] l, t == '#']
    cs = [c .. c']
    rs = [r .. r']
    c = S.findMin $ S.map (^. _x) ts
    c' = S.findMax $ S.map (^. _x) ts
    r = S.findMax $ S.map (^. _y) ts
    r' = S.findMax $ S.map (^. _y) ts

sqr :: Map -> XY -> Word -> Bool
sqr (Map ts _ _) p n = and [xy `S.member` ts | xy <- (p +) <$> [V2 0 0, V2 0 n, V2 n 0, V2 n n]]

numSqr :: Map -> XY -> Int
numSqr m@(Map _ cs rs) p@(V2 x y) = length [n | n <- [1 .. k], sqr m p n]
  where
    k = fromIntegral $ min maxC maxR
    maxC = maximum cs - x
    maxR = maximum rs - y

part1 :: Map -> Int
part1 m = sum . fmap (numSqr m) $ S.toList $ _trees m

main :: IO ()
main = do
  m <- parse <$> readFile "input.txt"
  print $ part1 m
