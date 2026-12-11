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

data Grid = Grid
  { _tiles :: Map (V2 Int) Tile,
    _xMax :: {-# UNPACK #-} !Int,
    _yMax :: {-# UNPACK #-} !Int
  }
  deriving (Eq)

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

fixed :: (Eq a) => (a -> a) -> a -> a
fixed f x = let x' = f x in if x' == x then x else fixed f x'

tryFill :: Grid -> V2 Int -> Maybe Tile
tryFill g@(Grid ts xM yM) c@(V2 x y)
  -- not in grid
  | not $ c `M.member` ts = Nothing
  -- corners
  | c == V2 0 0 = Just CF
  | c == V2 xM 0 = Just C7
  | c == V2 0 yM = Just CL
  | c == V2 xM yM = Just CJ
  | otherwise =
      let l = ts M.!? V2 (pred x) y
          r = ts M.!? V2 (succ x) y
          b = ts M.!? V2 x (pred y)
          t = ts M.!? V2 x (succ y)
       in case (l, r, b, t) of
            -- left wall
            (Nothing, Just O, _, _) -> Just V
            (Nothing, Just D, _, _) -> Nothing
            (Nothing, Just V, _, _) -> Just V
            (Nothing, Just H, _, _) -> undefined
            (Nothing, Just CF, _, _) -> undefined
            (Nothing, Just C7, _, _) -> undefined
            (Nothing, Just CL, _, _) -> Just V
            (Nothing, Just CJ, _, _) -> undefined
            -- right wall
            (Just CF, Just C7, _, _) -> Just H

-- corners

-- part1, part2 :: Grid -> Int
-- part1 = undefined
-- part2 = undefined

main :: IO ()
main = do
  input <- parse <$> readFile "input.txt"
  print input

-- traverse_ (print . ($ input)) [part1, part2]
