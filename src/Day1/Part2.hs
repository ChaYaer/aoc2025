{-# LANGUAGE TupleSections #-}

module Day1.Part2 where

import Control.Applicative ((<|>))
import Data.Bool (bool)
import Data.Functor (($>), (<&>))
import Text.ParserCombinators.ReadP

data Dial
  = L Int
  | R Int

pDigit :: ReadP Int
pDigit =
  choice
    [ char '0' $> 0
    , char '1' $> 1
    , char '2' $> 2
    , char '3' $> 3
    , char '4' $> 4
    , char '5' $> 5
    , char '6' $> 6
    , char '7' $> 7
    , char '8' $> 8
    , char '9' $> 9
    ]

pNumber :: ReadP Int
pNumber = foldl1 (\r a -> r * 10 + a) <$> many1 pDigit

pDial :: ReadP Dial
pDial = ((char 'L' *> pNumber) <&> L) <|> ((char 'R' *> pNumber) <&> R)

dial :: Int -> [Dial] -> [(Int, Int)]
dial = scanl go . (,0)
 where
  go (start, _) (L x) = ((start - x) `mod` 100, let (q, r) = x `divMod` 100 in q + bool 0 1 (start /= 0 && start - r <= 0))
  go (start, _) (R x) = ((start + x) `mod` 100, let (q, r) = x `divMod` 100 in q + bool 0 1 (start + r >= 100))

solution :: ReadP Int
solution = sum . fmap snd . dial 50 <$> sepBy pDial (char '\n')

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
