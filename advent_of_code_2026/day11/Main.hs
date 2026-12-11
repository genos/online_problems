{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative ((<|>))
import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Text (Text)
import Data.Text.IO qualified as T

data Instruction = Imm Op | Cond Op Pred

data Op = Add Int | Sub Int

data Pred = LT_ Int | GT_ Int

parse :: Text -> [Instruction]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1'` "\n")
  where
    line = "acc = " *> (Cond <$> op <*> (" if " *> pred_) <|> Imm <$> op)
    op = (Add <$> ("acc + " *> A.signed A.decimal)) <|> (Sub <$> (A.signed A.decimal <* " - acc"))
    pred_ = LT_ <$> ("acc < " *> A.signed A.decimal) <|> GT_ <$> ("acc > " *> A.signed A.decimal)

part1 :: [Instruction] -> Int
part1 = foldl' f 2026
  where
    f acc = \case
      Imm op -> imm acc op
      Cond op p -> cond acc op p
    imm acc = \case
      Add n -> acc + n
      Sub n -> n - acc
    cond acc op = \case
      LT_ n | acc < n -> imm acc op
      GT_ n | acc > n -> imm acc op
      _ -> acc

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1]
