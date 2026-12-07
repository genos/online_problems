{-# LANGUAGE OverloadedStrings #-}
{-# OPTIONS_GHC -Wno-orphans #-}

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
import Linear.V2

data Position = At (V2 Integer) | Offset (V2 Integer) Text | Between Text Text

parse :: Text -> [(Text, Position)]
parse = either (error "Bad parse") id . A.parseOnly (line `A.sepBy1` "\n")
  where
    line = (,) <$> nm <*> A.choice [at, off, btn]
    nm = A.takeTill isSpace
    at = (\x y -> At (V2 x y)) <$> (" is at " *> A.decimal) <*> ("," *> A.decimal)
    off = (\x y t -> Offset (V2 x y) t) <$> (" is " *> num) <*> ("," *> num) <*> (" from " *> nm)
    btn = Between <$> (" is between " *> nm) <*> (" and " *> nm)
    num = A.choice ["+" *> A.decimal, A.signed A.decimal]

-- helpful orphan instance
instance (EqSymbolic a) => EqSymbolic (V2 a) where
  V2 x1 y1 .== V2 x2 y2 = x1 .== x2 .&& y1 .== y2

answer :: [String] -> [(Text, Position)] -> IO [Maybe (V2 Integer)]
answer qs nps = do
  result <- sat $ do
    let names = S.toList . S.insert "X" $ foldl' f S.empty nps
        f ns (n, p) = S.insert n $ case p of
          At _ -> ns
          Offset _ t -> S.insert t ns
          Between a b -> S.insert a $ S.insert b ns
    var <-
      H.fromList
        <$> traverse
          ( \n ->
              let n' = T.unpack n
               in (n,) <$> (V2 <$> sInteger (n' <> "_x") <*> sInteger (n' <> "_y"))
          )
          names
    for_ nps $ \(n, p) -> do
      let v = var H.! n
      case p of
        At xy -> constrain $ v .== fmap fromIntegral xy
        Offset xy t -> constrain $ v .== (var H.! t + (fromIntegral <$> xy))
        Between a b -> constrain $ v .== ((`sDiv` 2) <$> (var H.! a) + (var H.! b))
  pure [V2 <$> getModelValue (q <> "_x") result <*> getModelValue (q <> "_y") result | q <- qs]

main :: IO ()
main = do
  input <- parse <$> T.readFile "input.txt"
  traverse_ print =<< answer ["SHOVEL", "X"] input
