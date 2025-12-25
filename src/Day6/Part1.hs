module Day6.Part1 where

import Control.Monad (void)
import Data.Functor (($>))
import Data.List (transpose)
import Text.ParserCombinators.ReadP

data Operator = S | P deriving (Show)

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

pOperator :: ReadP Operator
pOperator =
  choice
    [ char '+' $> S
    , char '*' $> P
    ]

pSpace :: ReadP Char
pSpace = char ' '

eol :: ReadP ()
eol = void (char '\n')

pLine :: ReadP [Integer]
pLine = sepBy1 pNumber pSpace

pOprands :: ReadP [[Integer]]
pOprands = endBy1 pLine eol

calc :: Operator -> [Integer] -> Integer
calc S = sum
calc P = product

solution :: ReadP Integer
solution = do
  ns <- transpose <$> pOprands
  ps <- sepBy1 pOperator pSpace
  eol
  return $ sum $ zipWith calc ps ns

stripAndMerge :: String -> String
stripAndMerge [] = []
stripAndMerge (' ' : cs) = stripAndMerge cs
stripAndMerge ('\n' : ' ' : cs) = stripAndMerge ('\n' : cs)
stripAndMerge ('\n' : cs) = '\n' : stripAndMerge cs
stripAndMerge (c : ' ' : ' ' : cs) = stripAndMerge (c : ' ' : cs)
stripAndMerge (c : ' ' : '\n' : cs) = c : stripAndMerge ('\n' : cs)
stripAndMerge (c : ' ' : c' : cs) = c : ' ' : stripAndMerge (c' : cs)
stripAndMerge (c : c' : cs) = c : stripAndMerge (c' : cs)
stripAndMerge (c : cs) = c : stripAndMerge cs

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution $ stripAndMerge input
