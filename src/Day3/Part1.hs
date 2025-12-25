{-# LANGUAGE TemplateHaskell #-}

module Day3.Part1 where

import Control.Arrow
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

arr2 :: (Arrow a) => (b -> c -> d) -> a (b, c) d
arr2 = arr . uncurry

biggestBefore :: [Int] -> [Int]
biggestBefore = scanl max 0

joltsOfBank :: Bank -> Int
joltsOfBank = views joltages (biggestBefore &&& id >>> arr2 zip >>> fmap (\(a, b) -> a * 10 + b)) >>> maximum

solution :: ReadP Int
solution = sum . fmap joltsOfBank <$> sepBy1 pBank (char '\n')

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
