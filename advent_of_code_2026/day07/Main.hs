{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative ((<|>))
import Data.Attoparsec.Text qualified as A
import Data.Char (isSpace)
import Data.Foldable (traverse_)
import Data.HashMap.Strict (HashMap)
import Data.HashMap.Strict qualified as H
import Data.Text (Text)
import Data.Text.IO qualified as T
import Linear.V2

data Position = At (V2 Int) | Offset (V2 Int) Text | Between Text Text deriving (Show)

parse :: Text -> HashMap Text Position
parse = either (error "Bad parse") H.fromList . A.parseOnly (line `A.sepBy1` A.char '\n')
  where
    line = (,) <$> name <*> position
    name = A.takeTill isSpace
    position = at <|> offset <|> between
    at = (\x y -> At (V2 x y)) <$> (" is at " *> A.decimal) <*> (A.char ',' *> A.decimal)
    offset =
      (\x y t -> Offset (V2 x y) t)
        <$> (" is " *> num)
        <*> (A.char ',' *> num)
        <*> (" from " *> name)
    between = Between <$> (" is between " *> name) <*> (" and " *> name)
    num = (A.char '+' *> A.decimal) <|> A.signed A.decimal

locate :: Text -> HashMap Text Position -> V2 Int
locate k h = case h H.! k of
  At xy -> xy
  Offset xy t -> xy + locate t h
  Between a b -> (`div` 2) <$> locate a h + locate b h

part1 :: HashMap Text Position -> V2 Int
part1 = locate "SHOVEL"

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1]
