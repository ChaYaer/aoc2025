{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE DeriveGeneric #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day12.Part1 where

import Control.Applicative ((<|>))
import Control.Lens hiding (Empty)
import Control.Monad (void)
import Data.Functor (($>))
import Text.ParserCombinators.ReadP

type Spot = ()

type GiftList = [(Int, Int)]

data Size = Size {_width :: Int, _height :: Int} deriving (Eq, Show)

type Gift = ()

newtype Grid = Grid {_gridSize :: Size} deriving (Eq, Show)

makeLenses ''Size
makeLenses ''Grid

eol :: ReadP ()
eol = void (char '\n')

pSpot :: ReadP Spot
pSpot = char '#' $> () <|> char '.' $> ()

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

pGift :: ReadP Gift
pGift = do
  _ <- pNumber
  _ <- char ':'
  eol
  spots <- endBy1 (many1 pSpot) eol
  return ()

pGrid :: ReadP (Grid, GiftList)
pGrid = do
  w <- pNumber
  _ <- char 'x'
  h <- pNumber
  let spots = replicate h $ replicate w False
  _ <- string ": "
  gifts <- sepBy1 pNumber (char ' ')
  return (Grid (makeSize spots), filter ((/= 0) . snd) $ zip [0 ..] gifts)

makeSize :: [[a]] -> Size
makeSize [] = Size 0 0
makeSize xss@(xs : _) = Size (length xs) (length xss)

canFitGifts :: (Grid, GiftList) -> Bool
canFitGifts (grid, giftList) = giftCount * 9 <= gridArea
 where
  giftCount = sum $ snd <$> giftList
  gridArea = (grid ^. gridSize . width) * (grid ^. gridSize . height)

solution :: ReadP Int
solution = do
  gifts <- endBy1 pGift eol
  grids <- endBy1 pGrid eol
  return (length . filter id $ canFitGifts <$> grids)

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
