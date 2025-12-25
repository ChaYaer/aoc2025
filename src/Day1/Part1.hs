module Day1.Part1 where

import Control.Applicative ((<|>))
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

dial :: Int -> [Dial] -> [Int]
dial = scanl go
 where
  go start (L x) = (start - x) `mod` 100
  go start (R x) = (start + x) `mod` 100

solution :: ReadP Int
solution = length . filter (== 0) . dial 50 <$> sepBy pDial (char '\n')

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
