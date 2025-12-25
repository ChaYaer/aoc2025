{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day7.Part1 where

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
  deriving (Show)

data Pos = Pos {_row :: Int, _col :: Int} deriving (Eq, Ord, Show)

data Size = Size {_height :: Int, _width :: Int} deriving (Show)

data Grid = Grid {_size :: Size, _spots :: Map Pos Spot} deriving (Show)

makeLenses ''Pos
makeLenses ''Size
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

makeSize :: [[a]] -> Size
makeSize [] = Size 0 0
makeSize (xs : xxs) = Size (1 + length xxs) (length xs)

pGrid :: ReadP Grid
pGrid = do
  sps <- endBy1 (many1 pSpot) eol
  return $ Grid (makeSize sps) (fromList $ concat $ makeIndexes sps)

type M = RWS Grid () (Map Pos Bool)

spotAt :: Pos -> M (Maybe Spot)
spotAt p = views spots (!? p)

beSpliter :: Pos -> M Bool
beSpliter p =
  spotAt p >>= \case
    Just Spliter -> return True
    _ -> return False

beActivatedSpliter :: Pos -> M Bool
beActivatedSpliter p =
  spotAt p >>= \case
    Nothing -> return False
    Just Source -> return False
    Just Empty -> return False
    Just Spliter -> spotActivated p

spotActivated :: Pos -> M Bool
spotActivated p =
  uses id (!? p) >>= \case
    Just b -> return b
    Nothing -> do
      views spots (!? p) >>= \case
        Nothing -> modifying id (insert p False) >> return False
        Just Source -> modifying id (insert p True) >> return True
        Just Spliter -> do
          b0 <- spotActivated (p & row %~ flip (-) 1)
          b1 <- beSpliter (p & row %~ flip (-) 1)
          let b = not b1 && b0
          modifying id (insert p b)
          return b
        Just Empty -> do
          b00 <- spotActivated (p & row %~ flip (-) 1)
          b01 <- beSpliter (p & row %~ flip (-) 1)
          let b0 = not b01 && b00
          b1 <- beActivatedSpliter (p & col %~ flip (-) 1)
          b2 <- beActivatedSpliter (p & col %~ flip (+) 1)
          let b = b0 || b1 || b2
          modifying id (insert p b)
          return b

activatedSpliterCounter :: Grid -> Int
activatedSpliterCounter grid = length . filter id . fst $ evalRWS (traverse beActivatedSpliter positions) grid empty
 where
  positions = [Pos r c | r <- [0 .. (view (size . height) grid - 1)], c <- [0 .. (view (size . width) grid - 1)]]

solution :: ReadP Int
solution = activatedSpliterCounter <$> pGrid

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
