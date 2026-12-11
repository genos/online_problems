{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative (optional, (<|>))
import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.Text (Text)
import Data.Text.IO qualified as T

data Instruction = I {_op :: {-# UNPACK #-} !Op, _cond :: Maybe Cond} deriving (Show)

data Op = Add Int | Sub Int deriving (Show)

data Cond = LT_ Int | GT_ Int deriving (Show)

parse :: Text -> [Instruction]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1'` "\n")
  where
    line = I <$> ("acc = " *> (add <|> sub)) <*> optional (" if acc " *> cond)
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

inv :: Op -> Int -> Int
inv (Add n) y = y - n
inv (Sub n) y = n - y

preimage :: Instruction -> Int -> IntSet
preimage (I op Nothing) y = IS.singleton $ inv op y
preimage (I op (Just c)) y =
  let x = inv op y
      applies = case c of LT_ n -> (< n); GT_ n -> (> n)
      x' = if applies x then IS.singleton x else IS.empty
      y' = if not (applies y) then IS.singleton y else IS.empty
   in x' <> y'

part2 :: [Instruction] -> Int
part2 = IS.size . foldl' f (IS.singleton 2026) . reverse
  where
    f ys i = IS.foldl' (\xs y -> xs `IS.union` preimage i y) IS.empty ys

main :: IO ()
main = do
  input <- parse <$> T.readFile "test.txt"
  traverse_ (print . ($ input)) [part1, part2]
