{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day7.Part2 where

import Control.Lens hiding (Empty)
import Control.Monad (void)
import Control.Monad.RWS
import Data.Functor (($>))
import Data.Map hiding (filter, size)
import Text.ParserCombinators.ReadP

data Spot
  = Spliter
  | Source
  | Empty
  deriving (Eq, Show)

data Pos = Pos {_row :: Int, _col :: Int} deriving (Eq, Ord, Show)

newtype Grid = Grid {_spots :: Map Pos Spot} deriving (Show)

makeLenses ''Pos
makeLenses ''Grid

eol :: ReadP ()
eol = void (char '\n')

pSpot :: ReadP Spot
pSpot =
  choice
    [ char '^' $> Spliter
    , char 'S' $> Source
    , char '.' $> Empty
    ]

makeIndexes :: [[a]] -> [[(Pos, a)]]
makeIndexes = zipWith (\r -> zipWith (\c -> (Pos r c,)) [0 ..]) [0 ..]

getSourcePos :: Grid -> Pos
getSourcePos = fst . head . filter ((== Source) . snd) . views spots toList

pGrid :: ReadP Grid
pGrid = do
  sps <- endBy1 (many1 pSpot) eol
  return $ Grid (fromList $ concat $ makeIndexes sps)

type M = RWS Grid () (Map Pos Int)

timeLineCount :: Pos -> M Int
timeLineCount p =
  uses id (!? p) >>= \case
    Just x -> return x
    Nothing -> do
      views spots (!? p) >>= \case
        Nothing -> modifying id (insert p 1) >> return 1 -- What if p exceeds bound of col?
        Just Spliter -> do
          x0 <- timeLineCount (p & col %~ flip (-) 1)
          x1 <- timeLineCount (p & col %~ flip (+) 1)
          let x = x0 + x1
          modifying id (insert p x)
          return x
        Just _ -> do
          x <- timeLineCount (p & row %~ (+ 1))
          modifying id (insert p x)
          return x

solution :: ReadP Int
solution = do
  grid <- pGrid
  let p = getSourcePos grid
  let (x, _) = evalRWS (timeLineCount p) grid empty
  return x

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
