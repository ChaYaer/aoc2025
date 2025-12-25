{-# LANGUAGE TemplateHaskell #-}

module Day5.Part2 where

import Control.Arrow
import Control.Lens hiding (Empty)
import Data.Functor (($>))
import Data.List (sortBy)
import Text.ParserCombinators.ReadP

data Range = Range {_lo :: Integer, _hi :: Integer} deriving (Eq, Show) -- [lo, hi]

makeLenses ''Range

arr2 :: (Arrow a) => (b -> c -> d) -> a (b, c) d
arr2 = arr . uncurry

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

mergeTwoOrderedRanges :: Range -> Range -> Maybe Range
mergeTwoOrderedRanges (Range l0 h0) (Range l1 h1)
  | h0 < l1 = Nothing
  | otherwise = Just $ Range l0 (max h0 h1)

mergeOrderedRanges :: [Range] -> [Range]
mergeOrderedRanges [] = []
mergeOrderedRanges [r] = [r]
mergeOrderedRanges (r0 : r1 : rs) = maybe (r0 : mergeOrderedRanges (r1 : rs)) (mergeOrderedRanges . (: rs)) (mergeTwoOrderedRanges r0 r1)

pRanges :: ReadP [Range]
pRanges = endBy1 pRange (char '\n')

lengthOfRange :: Range -> Integer
lengthOfRange = (view hi &&& view lo) >>> arr2 (-) >>> arr (+ 1)

solution :: ReadP Integer
solution = do
  rs <- pRanges
  _ <- char '\n'
  _ <- endBy1 pNumber (char '\n')
  return $ sum $ fmap lengthOfRange $ mergeOrderedRanges $ sortBy comp rs
 where
  comp (Range l0 _) (Range l1 _) = compare l0 l1

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
