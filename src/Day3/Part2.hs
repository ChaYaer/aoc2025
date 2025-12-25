{-# LANGUAGE TemplateHaskell #-}

module Day3.Part2 where

import Control.Lens
import Data.Functor (($>))
import Text.ParserCombinators.ReadP

newtype Bank = Bank {_joltages :: [Int]}

makeLenses ''Bank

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

pBank :: ReadP Bank
pBank = many1 pDigit <&> Bank

num :: [Int] -> Int
num = foldl (\b a -> b * 10 + a) 0

joltsOfBank :: Bank -> Int
joltsOfBank = num . views joltages (joltsOfJoltages 12)

joltsOfJoltages :: Int -> [Int] -> [Int]
joltsOfJoltages len = foldr go []
 where
  go :: Int -> [Int] -> [Int]
  go x r | length r < len = x : r
  go x r = makeItLarger x r

makeItLarger :: Int -> [Int] -> [Int]
makeItLarger _ [] = []
makeItLarger x (h : t) | x < h = h : t
makeItLarger x (h : t) = x : makeItLarger h t

solution :: ReadP Int
solution = sum . fmap joltsOfBank <$> sepBy1 pBank (char '\n')

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
