module Day9.Part1 where

import Control.Monad (void)
import Data.Functor (($>))
import Text.ParserCombinators.ReadP
import Prelude

data Point = Point Int Int deriving (Eq, Ord, Show)

eol :: ReadP ()
eol = void (char '\n')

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

pPoint :: ReadP Point
pPoint = Point <$> pNumber <*> (char ',' *> pNumber)

area :: Point -> Point -> Int
area (Point x0 y0) (Point x1 y1) = (abs (x1 - x0) + 1) * (abs (y1 - y0) + 1)

cartesianProduct :: [a] -> [(a, a)]
cartesianProduct [] = []
cartesianProduct (x : xs) = [(x, y) | y <- xs] ++ cartesianProduct xs

solution :: ReadP Int
solution = maximum . fmap (uncurry area) . cartesianProduct <$> endBy1 pPoint eol

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
