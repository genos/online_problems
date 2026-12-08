{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T

data Parameters = Params
  {_seed :: {-# UNPACK #-} !Text, _start :: {-# UNPACK #-} !Int, _len :: {-# UNPACK #-} !Int}

parse :: Text -> Parameters
parse = either (error "Bad parse") id . A.parseOnly params
  where
    params = Params <$> (a <* "\n") <*> (b <* "\n") <*> c
    a = "Seed: " *> A.takeTill (== '\n')
    b = "Password start: " *> A.decimal
    c = "Password length: " *> A.decimal

part1 :: Parameters -> Text
part1 (Params seed start len) = go 0 seed
  where
    go n p
      | T.length p > start + len = T.take len $ T.drop (pred start) p
      | otherwise =
          let n' = succ n
              end = T.reverse . T.take n' $ T.drop n p
           in go n' $ T.append p end

-- with help from PatolomaioFalagi on Reddit
part2 :: Parameters -> Text
part2 (Params seed start len) =
  T.pack [get $ i + 10 ^ (14 :: Int) | i <- [start .. start + len - 1]]
  where
    n = T.length seed
    get i
      | i <= n = T.index seed $ pred i
      | otherwise =
          let i' = i - n
              j = ceiling @Double (sqrt (0.25 + fromIntegral (2 * i')) - 0.5)
           in get $ j - i' + j * succ j `div` 2

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (T.putStrLn . ($ input)) [part1, part2]
