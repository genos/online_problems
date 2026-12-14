{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative (optional, (<|>))
import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.List (sort)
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
      Just (LT_ n) | acc >= n -> acc
      Just (GT_ n) | acc <= n -> acc
      _ -> case o of
        Add v -> acc + v
        Sub v -> v - acc

-- with help from
-- https://github.com/LinAGKar/advent-of-code-2026-rust/blob/master/day11/src/main.rs
part2 :: [Instruction] -> Int
part2 = sum . fmap (\(lo, hi) -> hi - lo + 1) . foldl' f [(2026, 2026)] . reverse
  where
    f ys (I o c) = merge . sort $ concatMap (g o c) ys
    g o c (y_lo, y_hi) =
      let (x_lo, x_hi) = case o of
            Add n -> (y_lo - n, y_hi - n)
            Sub n -> (n - y_hi, n - y_lo)
       in case c of
            Nothing -> [(x_lo, x_hi)]
            Just (LT_ n) -> [(y_lo `max` n, y_hi) | y_hi >= n] <> [(x_lo, x_hi `min` pred n) | x_lo < n]
            Just (GT_ n) -> [(y_lo, y_hi `min` n) | y_lo <= n] <> [(x_lo `max` succ n, x_hi) | x_hi > n]
    merge [] = []
    merge [x] = [x]
    merge ((lo_1, hi_1) : (lo_2, hi_2) : xs)
      | hi_1 + 1 == lo_2 = (lo_1, hi_2) : merge xs
      | otherwise = (lo_1, hi_1) : (lo_2, hi_2) : merge xs

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1, part2]
