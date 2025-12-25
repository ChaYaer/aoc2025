{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day8.Part1 where

import Control.Arrow
import Control.Lens hiding (Empty)
import Control.Monad (void)
import Control.Monad.State
import Data.Functor (($>))
import Data.List (sortOn)
import Data.Set hiding (cartesianProduct, foldr, take)
import Text.ParserCombinators.ReadP
import Prelude hiding (map)

data Point = Point Int Int Int deriving (Eq, Ord, Show)

newtype DisjointSet = DisjointSet {_circuits :: Set (Set Point)} deriving (Show)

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

squaredDistance :: Point -> Point -> Int
squaredDistance (Point x0 y0 z0) (Point x1 y1 z1) = (x1 - x0) ^ (2 :: Integer) + (y1 - y0) ^ (2 :: Integer) + (z1 - z0) ^ (2 :: Integer)

cartesianProduct :: [a] -> [(a, a)]
cartesianProduct [] = []
cartesianProduct (x : xs) = [(x, y) | y <- xs] ++ cartesianProduct xs

sortOnDistance :: [(Point, Point)] -> [(Point, Point)]
sortOnDistance = sortOn (uncurry squaredDistance)

unionFirstNPairs :: Int -> [(Point, Point)] -> M ()
unionFirstNPairs n = void . traverse (uncurry unionM) . take n

type M = State DisjointSet

dup :: a -> (a, a)
dup = id &&& id

arr2 :: (Arrow arrow) => (a -> b -> c) -> arrow (a, b) c
arr2 = arr . uncurry

makeDisjointSet :: [Point] -> DisjointSet
makeDisjointSet = fmap singleton >>> fromList >>> DisjointSet

unionCircuits :: Set (Set Point) -> Set Point
unionCircuits = foldr union empty

unionM :: Point -> Point -> M ()
unionM p1 p2 = do
  (s, r) <- uses circuits (partition ((member p1 &&& member p2) >>> arr2 (||)))
  assign circuits (r & insert (unionCircuits s))

solution :: Int -> ReadP Int
solution n = do
  points <- endBy1 pPoint eol
  let disjointSet = execState (unionFirstNPairs n . sortOnDistance . cartesianProduct $ points) (makeDisjointSet points)
  let sizes = views circuits (map size) disjointSet
  let a = product . take 3 . toDescList $ sizes
  return a

solve :: Int -> FilePath -> IO Int
solve n filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S (solution n) input
