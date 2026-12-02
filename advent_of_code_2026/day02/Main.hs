module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text.IO qualified as T

data Color = R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded, Show)

numColors :: Int
numColors = 1 + fromEnum (maxBound :: Color)

type Program = [Color]

parse_ :: Text -> Program
parse_ = either (error "Bad parse") id . A.parseOnly (A.many1' color)
  where
    color = A.choice [A.char x $> c | (x, c) <- zip "roygbv" [minBound .. maxBound]]

data Robot = Robot
  { _dist :: {-# UNPACK #-} !Int,
    _curr :: {-# UNPACK #-} !Int
  }
  deriving (Show)

step :: Robot -> Color -> Robot
step (Robot dist curr) c = Robot (dist + n) c'
  where
    c' = fromEnum c
    n = if curr == c' then numColors else (c' - curr) `mod` numColors

part1 :: Program -> Int
part1 = _dist . foldl' step (Robot 0 0)

main :: IO ()
main = do
  program <- parse_ <$> T.readFile "input.txt"
  print $ part1 program
