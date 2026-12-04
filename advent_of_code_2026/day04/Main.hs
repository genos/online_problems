module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.List (nub, transpose)
import Data.List.Split (chunksOf)
import Data.Text (Text)
import Data.Text.IO qualified as T

data Color = Irrelevant | R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded, Show)

type Barcode = [Color]

parse_ :: Text -> [Barcode]
parse_ = either (error "Bad parse") id . A.parseOnly (barcode `A.sepBy1'` A.char '\n')
  where
    barcode = A.many1' color
    color = A.choice [A.char x $> c | (x, c) <- zip "?roygbv" [minBound ..]]

clears :: Barcode -> Bool
clears = (`elem` [0, 1]) . length . nub . filter (/= Irrelevant)

cycleLen :: Barcode -> Int
cycleLen b = minimum [n | n <- [1 .. length b], all clears . transpose $ chunksOf n b]

part1, part2 :: [Barcode] -> Int
part1 = sum . fmap cycleLen
part2 = cycleLen . concat

main :: IO ()
main = do
  codes <- parse_ <$> T.readFile "input.txt"
  traverse_ (print . ($ codes)) [part1, part2]
