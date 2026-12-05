{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.IntSet qualified as IS
import Data.List (unfoldr)
import Data.Maybe (catMaybes)
import Data.Text (Text)
import Data.Text.IO qualified as T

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
rdig b n =
  unfoldr
    (\k -> if k == 0 then Nothing else let (q, r) = k `divMod` b in Just (r, q))
    n

num :: [Int] -> Int
num = foldr (\a b -> 10 * b + a) 0

part1 :: [Button] -> Int
part1 = IS.foldl' (+) 0 . upTo (3 :: Int)
  where
    upTo k bs
      | k <= 0 = IS.singleton 0
      | otherwise =
          let ns = upTo (pred k) bs
           in ns `IS.union` IS.fromList [push n b | n <- IS.toList ns, b <- bs]

part2 :: [Button] -> Int
part2 bs = IS.foldl' (+) 0 $ go (IS.singleton 0)
  where
    go ns = let ns' = step ns in if ns' == ns then ns else go ns'
    step ns = ns `IS.union` IS.fromList (catMaybes [push' n b | n <- IS.toList ns, b <- bs])
    push' n b = let n' = push n b in if n' <= 9999 then Just n' else Nothing

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1, part2]
