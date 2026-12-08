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

part1 :: Parameters -> Text
part1 (Params seed start len) = go (0 :: Int) seed
  where
    go n p
      | n > start = T.take len $ T.drop (pred start) p
      | otherwise =
          let n' = succ n
              end = T.reverse . T.take n' $ T.drop n p
              p' = T.append p end
           in go n' p'

main :: IO ()
main = do
  input <- parse <$> T.readFile "test.txt"
  T.putStrLn $ part1 input
