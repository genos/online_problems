module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Char (toLower)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.IO qualified as T

data Color = R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded, Show)

colors :: [Color]
colors = [minBound ..]

type Program = [Color]

parse_ :: Text -> Program
parse_ = either (error "Bad parse") id . A.parseOnly (A.many1' color)
  where
    color = A.choice [A.char x $> c | (x, c) <- zip str [minBound ..]]
    str = toLower <$> concatMap show colors

data Robot = Robot
  { _dist :: {-# UNPACK #-} !Int,
    _curr :: {-# UNPACK #-} !Color
  }

solve :: (Program -> Program) -> Program -> Int
solve f = _dist . foldl' step (Robot 0 R) . f
  where
    step (Robot dist curr) c = Robot (dist + k) c
      where
        k = if curr == c then n else (fromEnum c - fromEnum curr) `mod` n
        n = length colors

part1 :: Program -> Int
part1 = solve id

part2 :: Program -> Int
part2 = solve sorted
  where
    sorted prog =
      let ns = M.fromListWith (+) $ fmap (,1) prog
          (r, cs) = splitAt 1 colors
       in concat [replicate (fromMaybe 0 $ ns M.!? c) c | c <- r ++ reverse cs]

main :: IO ()
main = do
  program <- parse_ <$> T.readFile "input.txt"
  traverse_ (print . ($ program)) [part1, part2]
