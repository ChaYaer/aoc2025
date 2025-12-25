{-# LANGUAGE TemplateHaskell #-}

module Day4.Part2 where

import Control.Arrow
import Control.Lens hiding (Empty)
import Data.Functor (($>))
import Data.Map hiding (filter, foldr, mapMaybe, null, size)
import Data.Maybe (mapMaybe)
import Text.ParserCombinators.ReadP
import Prelude hiding (lines)

data Spot
  = Paper
  | Empty
  deriving (Eq)

data Pos = Pos {_row :: Int, _col :: Int} deriving (Eq, Ord, Show)

data Size = Size {_height :: Int, _width :: Int}

data Grid = Grid {_size :: Size, _spots :: Map Pos Spot}

makeLenses ''Pos
makeLenses ''Size
makeLenses ''Grid

pSpot :: ReadP Spot
pSpot =
  choice
    [ char '.' $> Empty
    , char '@' $> Paper
    ]

pLine :: ReadP [(Int, Spot)]
pLine = zip [0 ..] <$> many1 pSpot

pGrid :: ReadP Grid
pGrid = do
  lines <- sepBy1 pLine (char '\n')
  let sps = fromList $ concat $ zipWith (fmap . first . Pos) [0 ..] lines
  return $ Grid (Size (length lines) (length $ head lines)) sps

shiftPos :: Pos -> (Int, Int) -> Pos
shiftPos p (r, c) = p & row %~ (+ r) & col %~ (+ c)

canBeAccessedPositions :: Grid -> [Pos]
canBeAccessedPositions grid = filter canBeAccessed . filter bePaper $ positions
 where
  positions :: [Pos]
  positions = [Pos r c | r <- [0 .. (view (size . height) grid - 1)], c <- [0 .. (view (size . width) grid - 1)]]
  neighbors :: Pos -> [Spot]
  neighbors p = mapMaybe ((flip (views spots) grid . flip (!?)) . shiftPos p) [(1, negate 1), (0, negate 1), (negate 1, negate 1), (negate 1, 0), (negate 1, 1), (0, 1), (1, 1), (1, 0)]
  canBeAccessed :: Pos -> Bool
  canBeAccessed = (< 4) . length . filter (== Paper) . neighbors
  bePaper :: Pos -> Bool
  bePaper p = views spots ((== Paper) . (! p)) grid

removePapers :: Grid -> [Pos] -> Grid
removePapers = foldr (over spots . flip insert Empty)

removePapers' :: Grid -> Int -> Int
removePapers' g r = if null ps then r else removePapers' (removePapers g ps) (r + length ps)
 where
  ps = canBeAccessedPositions g

solution :: ReadP Int
solution = flip removePapers' 0 <$> pGrid

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
