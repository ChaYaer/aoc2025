{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day10.Part2 (solve) where

import Control.Applicative ((<|>))
import Control.Lens hiding (Empty)
import Control.Monad (void)
import Data.Bool (bool)
import Data.Functor (($>))
import Data.List (sortOn, transpose)
import Data.Maybe (mapMaybe)
import Day10.LinearSystem
import Text.ParserCombinators.ReadP

type Button = [Int]

type Joltages = [Int]

data Machine = Machine {_lights :: (), _buttons :: [Button], _joltages :: Joltages} deriving (Show)

makeLenses ''Machine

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

pLights :: ReadP ()
pLights = void $ between (char '[') (char ']') (many1 pLight)
 where
  pLight :: ReadP Bool
  pLight = (char '.' $> False) <|> (char '#' $> True)

pNumber :: ReadP Int
pNumber = foldl1 (\r a -> r * 10 + a) <$> many1 pDigit

pButton :: ReadP Button
pButton = between (char '(') (char ')') (sepBy1 pNumber (char ','))

pJoltages :: ReadP Joltages
pJoltages = between (char '{') (char '}') (sepBy1 pNumber (char ','))

pMachine :: ReadP Machine
pMachine = Machine <$> (pLights <* char ' ') <*> endBy1 pButton (char ' ') <*> pJoltages

makeLinearSystem :: Machine -> LinearSystem
makeLinearSystem machine = LinearSystem allEquations (views buttons length machine)
 where
  initialCoefficients = replicate (views joltages length machine) 0
  allCoefficients = views buttons (transpose . fmap coefficientsOfButton) machine
  allResults = view joltages machine
  allEquations = zipWith Equation allCoefficients allResults
  coefficientsOfButton = foldr (\i -> set (ix i) 1) initialCoefficients

maxButtonPressCount :: Joltages -> Button -> Int
maxButtonPressCount js bs = minimum $ fmap (js !!) bs

peekSolutionWithLeastSum :: Machine -> Int
peekSolutionWithLeastSum machine = sum $ bruteForce ss (views homogeneousSolutions (fmap fst) ss)
 where
  sys = makeLinearSystem machine
  ss = solveLinearSystem sys
  freeVariableIsolated :: Solution -> Int -> Bool
  freeVariableIsolated solutionSet v = views homogeneousSolutions (maybe undefined (all (== 0) . tail . dropWhile (== 0)) . lookup v) solutionSet
  bruteForce :: Solution -> [Int] -> [Int]
  bruteForce solutionSet freeVariables = head . sortOn sum $ filter (all (>= 0)) (mapMaybe (generateParticularSolution solutionSet) (combinations freeVariables))
   where
    combinations [] = return []
    combinations (v : vs) = do
      let button = views buttons (!! v) machine
      c <- bool [0 .. maxButtonPressCount (view joltages machine) button] [0] (freeVariableIsolated solutionSet v)
      cs <- combinations vs
      return (c : cs)

solution :: ReadP Int
solution = sum . fmap peekSolutionWithLeastSum <$> endBy1 pMachine eol

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
