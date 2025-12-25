{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day8.Part2 where

import Control.Arrow
import Control.Lens hiding (Empty)
import Control.Monad (unless, void)
import Control.Monad.State
import Data.Functor (($>))
import Data.List (sortOn)
import Data.Map
import qualified Data.Set as S
import Text.ParserCombinators.ReadP
import Prelude hiding (map)

data Point = Point Int Int Int deriving (Eq, Ord, Show)

data DisjointSet = DisjointSet {_parents :: Map Point Point, _roots :: S.Set Point} deriving (Show)

makeLenses ''DisjointSet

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
pPoint = Point <$> pNumber <*> (char ',' *> pNumber) <*> (char ',' *> pNumber)

multiplyXs :: Point -> Point -> Int
multiplyXs (Point x0 _ _) (Point x1 _ _) = x0 * x1

squaredDistance :: Point -> Point -> Int
squaredDistance (Point x0 y0 z0) (Point x1 y1 z1) = (x1 - x0) ^ (2 :: Integer) + (y1 - y0) ^ (2 :: Integer) + (z1 - z0) ^ (2 :: Integer)

cartesianProduct :: [a] -> [(a, a)]
cartesianProduct [] = []
cartesianProduct (x : xs) = [(x, y) | y <- xs] ++ cartesianProduct xs

sortOnDistance :: [(Point, Point)] -> [(Point, Point)]
sortOnDistance = sortOn (uncurry squaredDistance)

type M = State DisjointSet

arr2 :: (Arrow arrow) => (a -> b -> c) -> arrow (a, b) c
arr2 = arr . uncurry

makeDisjointSet :: [Point] -> DisjointSet
makeDisjointSet = (const [] &&& id) >>> (fromList *** S.fromList) >>> arr2 DisjointSet

findM :: Point -> M Point
findM p =
  uses parents (!? p) >>= \case
    Nothing -> return p
    Just p' -> findM p'

unionM :: Point -> Point -> M ()
unionM p1 p2 = do
  r1 <- findM p1
  r2 <- findM p2
  unless
    (r1 == r2)
    ( do
        modifying parents (insert r2 r1)
        modifying roots (S.delete r2)
    )

connectAll :: [(Point, Point)] -> M (Point, Point)
connectAll [] = error "Impossible"
connectAll [(p1, p2)] = return (p1, p2)
connectAll ((p1, p2) : ps) = do
  unionM p1 p2
  uses roots S.size >>= \case
    1 -> return (p1, p2)
    _ -> connectAll ps

solution :: ReadP Int
solution = do
  points <- endBy1 pPoint eol
  let ((p1, p2), _) = runState (connectAll (sortOnDistance $ cartesianProduct points)) (makeDisjointSet points)
  return $ multiplyXs p1 p2

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
