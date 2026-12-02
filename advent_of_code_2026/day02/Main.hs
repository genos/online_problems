module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text.IO qualified as T

numColors :: Int
numColors = length "roygbv"

type Program = [Int]

parse_ :: Text -> Program
parse_ = either (error "Bad parse") id . A.parseOnly (A.many1' color)
  where
    color = A.choice [A.char x $> c | (x, c) <- zip "roygbv" [0 ..]]

data Robot = Robot {_d :: {-# UNPACK #-} !Int, _c :: {-# UNPACK #-} !Int}

part1 :: Program -> Int
part1 = _d . foldl' step (Robot 0 0)
  where
    step (Robot d c) i =
      let n = if c == i then numColors else (i - c) `mod` numColors
       in Robot (d + n) i

main :: IO ()
main = do
  program <- parse_ <$> T.readFile "input.txt"
  print $ part1 program
