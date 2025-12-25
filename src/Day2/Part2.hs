module Day2.Part2 where

import Data.Foldable
import Data.Functor (($>))
import Data.Semigroup
import Data.Set (Set, empty, fromList, union)
import qualified Data.Set as S
import Text.ParserCombinators.ReadP

type Number = Integer

data Range = Range Number Number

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

pNumber :: ReadP Number
pNumber = toNumber <$> many1 pDigit

pRange :: ReadP Range
pRange = Range <$> pNumber <*> (char '-' *> pNumber)

withinRange :: Range -> Number -> Bool
withinRange (Range s e) x = x >= s && x <= e

allDigits :: [Int]
allDigits = [0, 1, 2, 3, 4, 5, 6, 7, 8, 9]

leadingDigits :: [Int]
leadingDigits = [1, 2, 3, 4, 5, 6, 7, 8, 9]

toNumber :: [Int] -> Integer
toNumber = foldl (\b a -> b * 10 + fromIntegral a) 0

generateNumbers :: Int -> [Number]
generateNumbers size = toNumber <$> [h : t | h <- leadingDigits, t <- generateNumbers' (size - 1)]

generateNumbers' :: Int -> [[Int]]
generateNumbers' 0 = [[]]
generateNumbers' 1 = (: []) <$> allDigits
generateNumbers' size = [h : t | h <- allDigits, t <- generateNumbers' (size - 1)]

numberSize :: Number -> Int
numberSize 0 = 0
numberSize n = 1 + numberSize (n `div` 10)

factors :: Int -> [Int]
factors n = [k | k <- [1 .. n], n `mod` k == 0]

repeatNumber :: Int -> Number -> Number
repeatNumber n x = read . concat . replicate n $ show x

generateInvalidNumbers :: Int -> Set Number
generateInvalidNumbers size = fromList $ concat [repeatNumber f <$> generateNumbers size' | f <- factors size, f >= 2, let size' = size `div` f]

invalidNumbersWithinRange :: Range -> Set Number
invalidNumbersWithinRange r@(Range s e) = S.filter (withinRange r) $ foldr (union . generateInvalidNumbers) empty [ss .. se]
 where
  ss = numberSize s
  se = numberSize e

solution :: ReadP Integer
solution = getSum . foldMap ((fold . S.map Sum) . invalidNumbersWithinRange) <$> sepBy pRange (char ',')

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
