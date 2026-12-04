module Main (main) where

import Data.Foldable (traverse_)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)

data Color = R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded)

numColors :: Int
numColors = 6

type Program = [Color]

parse :: String -> Program
parse = fmap $ \case
  'r' -> R
  'o' -> O
  'y' -> Y
  'g' -> G
  'b' -> B
  'v' -> V
  x -> error $ "Bad character: " <> [x]

data Robot = Robot
  { _dist :: {-# UNPACK #-} !Int,
    _curr :: {-# UNPACK #-} !Color
  }

solve :: (Program -> Program) -> Program -> Int
solve f = _dist . foldl' step (Robot 0 R) . f
  where
    step (Robot dist curr) c =
      let k = if curr == c then numColors else (fromEnum c - fromEnum curr) `mod` numColors
       in Robot (dist + k) c

part1 :: Program -> Int
part1 = solve id

part2 :: Program -> Int
part2 = solve $ \p ->
  let ns = M.fromListWith (+) $ fmap (,1) p
   in concat [replicate (fromMaybe 0 $ ns M.!? c) c | c <- R : reverse [succ minBound ..]]

main :: IO ()
main = do
  program <- parse <$> readFile "input.txt"
  traverse_ (print . ($ program)) [part1, part2]
