{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Text (Text)
-- import Data.Text qualified as T
import Data.Text.IO qualified as T

data Parameters = Params
  { _seed :: {-# UNPACK #-} !Text,
    _start :: {-# UNPACK #-} !Int,
    _length :: {-# UNPACK #-} !Int
  }
  deriving (Show)

parse :: Text -> Parameters
parse = either (error "Bad parse") id . A.parseOnly params
  where
    params = Params <$> (a <* "\n") <*> (b <* "\n") <*> c
    a = "Seed: " *> A.takeTill (== '\n')
    b = "Password start: " *> A.decimal
    c = "Password length: " *> A.decimal

main :: IO ()
main = do
  input <- parse <$> T.readFile "test.txt"
  print input
