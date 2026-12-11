{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative ((<|>))
import Data.Attoparsec.Text qualified as A
import Data.Functor (($>))
import Data.Text (Text)
import Data.Text.IO qualified as T

data Instruction = I {_op :: {-# UNPACK #-} !Op, _cond :: Maybe Cond}

data Op = Add Int | Sub Int

data Cond = LT_ Int | GT_ Int

parse :: Text -> [Instruction]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1'` "\n")
  where
    line = I <$> ("acc = " *> (add <|> sub)) <*> ((" if acc " *> (Just <$> cond)) <|> pure Nothing)
    add = "acc + " $> Add <*> num
    sub = Sub <$> num <* " - acc"
    cond = ("<" $> LT_ <|> ">" $> GT_) <*> (" " *> num)
    num = A.signed A.decimal

part1 :: [Instruction] -> Int
part1 = foldl' f 2026
  where
    f acc (I o c) = case c of
      Nothing -> g acc o
      Just (LT_ n) | acc < n -> g acc o
      Just (GT_ n) | acc > n -> g acc o
      _ -> acc
    g acc = \case
      Add v -> acc + v
      Sub v -> v - acc

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  print $ part1 input
