module Day2.Part1 where

import Data.Functor (($>))
import Text.ParserCombinators.ReadP

data Range = Range Integer Integer

pDigit :: ReadP Integer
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

pNumber :: ReadP Integer
pNumber = foldl1 (\r a -> r * 10 + a) <$> many1 pDigit

pRange :: ReadP Range
pRange = Range <$> pNumber <*> (char '-' *> pNumber)

generateInvalidNumbers :: Integer -> [Integer]
generateInvalidNumbers x = [repeatNumber n | n <- [x ..]]

digitSize :: Integer -> Integer
digitSize 0 = 0
digitSize n = digitSize (n `div` 10) + 1

higherHalf :: Integer -> Integer
higherHalf n
  | even p = n `div` (10 ^ (p `div` 2))
  | otherwise = 10 ^ (p `div` 2)
 where
  p = digitSize n

repeatNumber :: Integer -> Integer
repeatNumber n = let p = digitSize n in n + n * (10 ^ p)

invalidNumbersWithinRange :: Range -> [Integer]
invalidNumbersWithinRange (Range s e) = takeWhile (<= e) $ dropWhile (< s) $ generateInvalidNumbers $ higherHalf s

solution :: ReadP Integer
solution = sum . concatMap invalidNumbersWithinRange <$> sepBy pRange (char ',')

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
