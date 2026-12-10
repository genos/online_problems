module Main (main) where

-- import Data.Foldable (traverse_)
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Linear.V2

data Tile = O | D | V | H | CF | C7 | CL | CJ deriving (Eq)

c2T :: Char -> Tile
c2T = \case
  '#' -> O
  '.' -> D
  '|' -> V
  '-' -> H
  'F' -> CF
  '7' -> C7
  'L' -> CL
  'J' -> CJ
  c -> error $ "Bad char: " <> [c]

instance Show Tile where
  show = \case
    O -> "#"
    D -> "."
    V -> "|"
    H -> "-"
    CF -> "F"
    C7 -> "7"
    CL -> "L"
    CJ -> "J"

data Grid = Grid {_tiles :: Map (V2 Int) Tile, _xMax :: {-# UNPACK #-} !Int, _yMax :: {-# UNPACK #-} !Int}

instance Show Grid where
  show (Grid ts xM yM) = show xM <> "×" <> show yM <> "\n" <> g
    where
      g = unlines [concatMap show [ts M.! V2 x y | x <- [0 .. xM]] | y <- [0 .. yM]]

parse :: String -> Grid
parse s = Grid tiles xM yM
  where
    tiles = M.fromList [(V2 x y, c2T c) | (y, line) <- zip [0 ..] $ lines s, (x, c) <- zip [0 ..] line]
    xys = M.keys tiles
    xM = maximum $ (\(V2 x _) -> x) <$> xys
    yM = maximum $ (\(V2 _ y) -> y) <$> xys

-- part1, part2 :: Grid -> Int
-- part1 = undefined
-- part2 = undefined

main :: IO ()
main = do
  input <- parse <$> readFile "input.txt"
  print input

-- traverse_ (print . ($ input)) [part1, part2]
