{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.IntSet (IntSet)
import Data.IntSet qualified as IS
import Data.List (unfoldr)
import Data.Text (Text)
import Data.Text.IO qualified as T
import Data.Tuple (swap)

data Button = App Int | Mul Int | Div Int | Conv Int Int | Oct | Bksp

parse :: Text -> [Button]
parse = either (error "Bad parse") id . A.parseOnly (button `A.sepBy1` A.space)
  where
    -- `conv` needs to come before `app` in `choice`!
    button = A.char '[' *> A.choice [conv, app, mul, div_, oct, bksp] <* A.char ']'
    app = App <$> A.decimal
    mul = Mul <$> (A.char '*' *> A.decimal)
    div_ = Div <$> (A.char '/' *> A.decimal)
    conv = Conv <$> A.decimal <*> (A.string "->" *> A.decimal)
    oct = Oct <$ A.string "oct"
    bksp = Bksp <$ A.string "bksp"

push :: Int -> Button -> Int
push n = \case
  App k -> 10 * n + k
  Mul k -> n * k
  Div k -> n `div` k
  Conv x y -> num . fmap (\k -> if k == x then y else k) $ rdig 10 n
  Oct -> num $ rdig 8 n
  Bksp -> n `div` 10

rdig :: Int -> Int -> [Int]
rdig _ 0 = [0]
rdig b n = unfoldr (\k -> if k == 0 then Nothing else Just . swap $ k `divMod` b) n

num :: [Int] -> Int
num = foldr (\a b -> 10 * b + a) 0

step :: (Int -> Button -> [Int]) -> [Button] -> IntSet -> IntSet
step f bs ns = ns `IS.union` IS.fromList ([n' | n <- IS.toList ns, b <- bs, n' <- f n b])

part1 :: [Button] -> Int
part1 bs = IS.foldl' (+) 0 . step f bs . step f bs . step f bs $ IS.singleton 0
  where
    f n b = [push n b]

part2 :: [Button] -> Int
part2 bs = IS.foldl' (+) 0 . go $ IS.singleton 0
  where
    go ns = let ns' = step f bs ns in if ns' == ns then ns else go ns'
    f n b = [n' | let n' = push n b, n' <= 9999]

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1, part2]
