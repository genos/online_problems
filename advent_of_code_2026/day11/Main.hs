{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Control.Applicative ((<|>))
import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Functor (($>))
-- import Data.SBV
import Data.Text (Text)
import Data.Text.IO qualified as T

data Instruction = I Imm | C Cond deriving Show

data Imm = Imm {_op :: {-# UNPACK #-} !Op, _val :: {-# UNPACK #-} !Int} deriving Show

data Cond = Cond {_imm :: !Imm, _cmp :: {-# UNPACK #-} !Cmp, _thresh :: {-# UNPACK #-} !Int} deriving Show

data Op = Add | Sub deriving Show

data Cmp = LT_ | GT_ deriving Show

parse :: Text -> [Instruction]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1'` "\n")
  where
    line = "acc = " *> (C <$> cond <|> (I <$> imm))
    cond = Cond <$> imm <*>  cmp <*> A.signed A.decimal
    imm =
      (Imm <$> ("acc + " $> Add) <*> A.signed A.decimal)
        <|> (Imm Sub <$> (A.signed A.decimal <* " - acc"))
    cmp = " if acc " *> (("<" $> LT_) <|> (">" $> GT_)) <* " "

part1 :: [Instruction] -> Int
part1 = foldl' f 2026
  where
    f acc = \case
      I (Imm o v) -> imm acc v o
      C (Cond (Imm o v) c t) -> case c of
        LT_ | acc < t -> imm acc v o
        GT_ | acc > t -> imm acc v o
        _ -> acc
    imm acc v = \case
      Add -> acc + v
      Sub -> v - acc

-- immS :: Op -> SInteger -> SInteger -> SBool
-- immS (Add n) curr next = next .== curr + fromIntegral n
-- immS (Sub n) curr next = next .== fromIntegral n - curr

-- condS :: Op -> Pred -> SInteger -> SInteger -> SBool
-- condS op (LT_ n) curr next = ite (curr .< fromIntegral n) (immS op curr next) $ curr .== next
-- condS op (GT_ n) curr next = ite (curr .> fromIntegral n) (immS op curr next) $ curr .== next

-- part2 :: [Instruction] -> IO [Maybe Integer]

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ (print . ($ input)) [part1]
