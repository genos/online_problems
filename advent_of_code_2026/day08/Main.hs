{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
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

slice :: Int -> Int -> Text -> Text
slice start len = T.take len . T.drop start

part1 :: Parameters -> Text
part1 (Params seed start len) = go (0 :: Int) seed
  where
    go n p
      | T.length p >= start + len = slice (pred start) len p
      | otherwise =
          let n' = succ n
              c = slice n n' p
              p' = T.append p $ T.reverse c
           in go n' p'

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  T.putStrLn $ part1 input
