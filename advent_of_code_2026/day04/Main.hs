module Main (main) where

import Control.Applicative ((<|>))
import Data.Attoparsec.Text qualified as A
import Data.Char (toLower)
import Data.Foldable (traverse_)
import Data.Functor (($>))
import Data.Maybe (isNothing)
import Data.Text (Text)
import Data.Text.IO qualified as T

data Color = R | O | Y | G | B | V deriving (Eq, Ord, Enum, Bounded, Show)

colors :: [Color]
colors = [minBound ..]

type Barcode = [Maybe Color]

parse_ :: Text -> [Barcode]
parse_ = either (error "Bad parse") id . A.parseOnly (barcode `A.sepBy1'` A.char '\n')
  where
    barcode = A.many1' $ (A.char '?' $> Nothing) <|> (Just <$> color)
    color = A.choice [A.char x $> c | (x, c) <- zip str [minBound ..]]
    str = toLower <$> concatMap show colors

repeats :: [Color] -> [Color] -> Bool
repeats _ [] = True
repeats start rest = and (zipWith (==) start rest) && repeats start (drop (length start) rest)

passes :: [Color] -> Int -> Bool
passes cs n = let (h, t) = splitAt n cs in repeats h t

cycleLen :: [Color] -> Int
cycleLen cs = minimum [n | n <- [1 .. length cs], passes cs n]

possibilities :: Barcode -> [[Color]]
possibilities = traverse $ \case
  Just c -> [c]
  Nothing -> colors

part1 :: [Barcode] -> Int
part1 = sum . fmap minimize
  where
    minimize codes
      | all isNothing codes = 1
      | otherwise = minimum $ cycleLen <$> possibilities codes

main :: IO ()
main = do
  codes <- parse_ <$> T.readFile "input.txt"
  traverse_ (print . ($ codes)) [part1]
