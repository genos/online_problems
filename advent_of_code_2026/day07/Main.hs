{-# LANGUAGE OverloadedStrings #-}

module Main (main) where

import Data.Attoparsec.Text qualified as A
import Data.Char (isSpace)
import Data.Foldable (for_, traverse_)
import Data.HashMap.Lazy qualified as H
import Data.HashSet qualified as S
import Data.SBV
import Data.Text (Text)
import Data.Text qualified as T
import Data.Text.IO qualified as T
import Data.Traversable (for)
import Linear.V2

data Position = At (V2 Int) | Offset (V2 Int) Text | Between Text Text

parse :: Text -> [(Text, Position)]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1` "\n")
  where
    line = (,) <$> name <*> A.choice [at, offset, between]
    name = A.takeTill isSpace
    at = (\x y -> At (V2 x y)) <$> (" is at " *> A.decimal) <*> ("," *> A.decimal)
    offset = (\x y t -> Offset (V2 x y) t) <$> (" is " *> num) <*> ("," *> num) <*> (" from " *> name)
    between = Between <$> (" is between " *> name) <*> (" and " *> name)
    num = A.choice ["+" *> A.decimal, A.signed A.decimal]

part1 :: [(Text, Position)] -> V2 Int
part1 = locate "SHOVEL" . H.fromList
  where
    locate k h = case h H.! k of
      At xy -> xy
      Offset xy t -> xy + locate t h
      Between a b -> (`div` 2) <$> locate a h + locate b h

names :: [(Text, Position)] -> [Text]
names = S.toList . S.insert "X" . foldl' f S.empty
  where
    f ns (n, p) = S.insert n $ case p of
      At _ -> ns
      Offset _ t -> S.insert t ns
      Between a b -> S.insert a $ S.insert b ns

sV2R :: String -> Symbolic (V2 SReal)
sV2R q = V2 <$> sReal (q <> "_x") <*> sReal (q <> "_y")

(.==.) :: (EqSymbolic a) => V2 a -> V2 a -> SBool
V2 x1 y1 .==. V2 x2 y2 = x1 .== x2 .&& y1 .== y2

answer :: [String] -> [(Text, Position)] -> IO [Maybe (V2 Integer)]
answer qs tp = do
  r <- sat $ do
    var <- H.fromList <$> for (names tp) (\n -> (n,) <$> sV2R (T.unpack n))
    for_ tp $ \(n, pos) -> do
      let v = var H.! n
      case pos of
        At xy -> constrain $ v .==. fmap fromIntegral xy
        Offset xy t -> constrain $ v .==. (var H.! t + (fromIntegral <$> xy))
        Between a b -> constrain $ v .==. ((/ 2) <$> (var H.! a) + (var H.! b))
    for_ qs $ \q -> do
      xInt <- sInteger $ q <> "_x_int"
      yInt <- sInteger $ q <> "_y_int"
      constrain $ V2 xInt yInt .==. fmap sRealToSIntegerFloor (var H.! T.pack q)
  pure [V2 <$> getModelValue (q <> "_x_int") r <*> getModelValue (q <> "_y_int") r | q <- qs]

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  print $ part1 input
  traverse_ print =<< answer ["SHOVEL", "X"] input
