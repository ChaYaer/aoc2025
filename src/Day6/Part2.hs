module Day6.Part2 where

import Data.List (transpose)
import Data.Maybe (fromJust)
import Text.ParserCombinators.ReadP

data Operator = S | P deriving (Show)

calc :: Operator -> [Integer] -> Integer
calc S = sum
calc P = product

safeRead :: (Read a) => String -> Maybe a
safeRead s
  | [(x, "")] <- reads s = Just x
  | otherwise = Nothing

lines' :: (Eq a) => a -> [a] -> [[a]]
lines' _ [] = []
lines' x s =
  cons
    ( case break (== x) s of
        (l, s') ->
          ( l
          , case s' of
              [] -> []
              _ : s'' -> lines' x s''
          )
    )
 where
  cons ~(h, t) = h : t

makeOperands :: [String] -> [[Integer]]
makeOperands = fmap (fmap fromJust) . lines' Nothing . fmap (safeRead . strip) . transpose

makeOperators :: String -> [Operator]
makeOperators [] = []
makeOperators ('+' : xs) = S : makeOperators xs
makeOperators ('*' : xs) = P : makeOperators xs
makeOperators (_ : xs) = makeOperators xs

solution :: ReadP Integer
solution = readS_to_P $ \input ->
  let input' = lines' '\n' input
      operands = makeOperands (init input')
      operators = makeOperators (last input')
   in [(sum $ zipWith calc operators operands, [])]

strip :: String -> String
strip = takeWhile (/= ' ') . dropWhile (== ' ')

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
