module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Char (toLower)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Map.Strict (Map)
import Data.Map.Strict qualified as M
import Data.Maybe (fromMaybe)
import Data.Text (Text)
import Data.Text.IO qualified as T

data Color = R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded, Show)

colorStr :: String
colorStr = toLower <$> concatMap show [minBound :: Color ..]

numColors :: Int
numColors = length colorStr

type Program = [Color]

parse_ :: Text -> Program
parse_ = either (error "Bad parse") id . A.parseOnly (A.many1' color)
  where
    color = A.choice [A.char x $> c | (x, c) <- zip colorStr [minBound ..]]

data Robot = Robot {_d :: {-# UNPACK #-} !Int, _c :: {-# UNPACK #-} !Color}

execute :: Program -> Int
execute = _d . foldl' step (Robot 0 R)
  where
    step (Robot d c) s =
      let n = if c == s then numColors else (fromEnum s - fromEnum c) `mod` numColors
       in Robot (d + n) s

part1 :: Program -> Int
part1 = execute

sorted :: Program -> Program
sorted prog =
  let cs = counts prog
   in concat [replicate (fromMaybe 0 $ cs M.!? c) c | c <- [R, V, B, G, Y, O]]

counts :: Program -> Map Color Int
counts = M.fromListWith (+) . fmap (,1)

part2 :: Program -> Int
part2 = execute . sorted

main :: IO ()
main = do
  program <- parse_ <$> T.readFile "input.txt"
  traverse_ (print . ($ program)) [part1, part2]
