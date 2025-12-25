{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day9.Part2 where

import Control.Arrow
import Control.Lens hiding (Empty)
import Control.Monad (void)
import Data.Bool
import Data.Functor (($>))
import Data.List (sortOn)
import Data.Ord (Down (..))
import Text.ParserCombinators.ReadP
import Prelude hiding (map)

data Point = Point {_x :: Int, _y :: Int} deriving (Eq, Ord, Show)

type Vector = Point

data Rectangle = Rectangle {_leftTop :: Point, _rightBottom :: Point} deriving (Show) -- lt rb

data EdgeAttitude
  = Horizontal
  | Vertical
  deriving (Show)

data EdgeType
  = LeftWall
  | RightWall
  | Ceiling
  | Floor
  deriving (Show)

data Edge = Edge {_typeOfEdge :: EdgeType, _endPoints :: (Point, Point)} deriving (Show)

data OrderOfVertices = ClockWise | CounterClockWise deriving (Show)

newtype Polygon = Polygon {_vertices :: [Point]} deriving (Show)

data RectangleCornerType
  = RightTop
  | LeftTop
  | LeftBottom
  | RightBottom

makeLenses ''Point
makeLenses ''Edge
makeLenses ''Polygon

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
pPoint = Point <$> pNumber <*> (char ',' *> pNumber)

pPolygon :: ReadP Polygon
pPolygon = Polygon <$> endBy1 pPoint eol

-- | note : y axis is flipped in this puzzle
orderOfVertices :: Polygon -> OrderOfVertices
orderOfVertices = views vertices (dup >>> first head >>> first (,0) >>> arr2 (foldr (\p0 (p1, a) -> (p0, a + cross p0 p1))) >>> snd >>> (bool CounterClockWise ClockWise . (> 0)))

cross :: Vector -> Vector -> Int
cross (Point x0 y0) (Point x1 y1) = x0 * y1 - x1 * y0

edgesOfPolygon :: Polygon -> [Edge]
edgesOfPolygon polygon = views vertices (cylicPair >>> fmap (uncurry calcAttitude &&& id) >>> fmap (uncurry (makeEdge order))) polygon
 where
  order = orderOfVertices polygon

calcAttitude :: Point -> Point -> EdgeAttitude
calcAttitude (Point x0 y0) (Point x1 y1) | x0 == x1 = Vertical
calcAttitude (Point x0 y0) (Point x1 y1) | y0 == y1 = Horizontal
calcAttitude (Point x0 y0) (Point x1 y1) = error "Impossible Edge!"

makeEdge :: OrderOfVertices -> EdgeAttitude -> (Point, Point) -> Edge
makeEdge CounterClockWise Horizontal ps@(Point x0 y0, Point x1 y1) | x0 > x1 = Edge Ceiling ps
makeEdge CounterClockWise Horizontal ps@(Point x0 y0, Point x1 y1) | x0 < x1 = Edge Floor ps
makeEdge ClockWise Horizontal ps@(Point x0 y0, Point x1 y1) | x0 > x1 = Edge Floor ps
makeEdge ClockWise Horizontal ps@(Point x0 y0, Point x1 y1) | x0 < x1 = Edge Ceiling ps
makeEdge CounterClockWise Vertical ps@(Point x0 y0, Point x1 y1) | y0 > y1 = Edge RightWall ps
makeEdge CounterClockWise Vertical ps@(Point x0 y0, Point x1 y1) | y0 < y1 = Edge LeftWall ps
makeEdge ClockWise Vertical ps@(Point x0 y0, Point x1 y1) | y0 > y1 = Edge LeftWall ps
makeEdge ClockWise Vertical ps@(Point x0 y0, Point x1 y1) | y0 < y1 = Edge RightWall ps
makeEdge _ _ _ = error "Impossinle Edge"

areaOfRectangle :: Rectangle -> Int
areaOfRectangle (Rectangle (Point x0 y0) (Point x1 y1)) = (abs (x1 - x0) + 1) * (abs (y1 - y0) + 1)

makeRectangle :: Point -> Point -> Rectangle
makeRectangle (Point x0 y0) (Point x1 y1) = Rectangle (Point l u) (Point r b)
 where
  l = min x0 x1
  r = max x0 x1
  u = min y0 y1
  b = max y0 y1

type EdgesOfRectangle = (Edge, Edge, Edge, Edge)

edgesOfRectangle :: Rectangle -> EdgesOfRectangle
edgesOfRectangle (Rectangle (Point l u) (Point r b)) =
  ( Edge Ceiling (Point r u, Point l u)
  , Edge LeftWall (Point l u, Point l b)
  , Edge Floor (Point l b, Point r b)
  , Edge RightWall (Point r b, Point r u)
  )

edgeOverlap :: Edge -> Edge -> Bool
edgeOverlap e0@(Edge _ (p00, p01)) e1@(Edge _ (p10, p11)) = case (o0, o1) of
  (Horizontal, Horizontal) -> rangeOverlap (p00 ^. x, p01 ^. x) (p10 ^. x, p11 ^. x)
  (Vertical, Vertical) -> rangeOverlap (p00 ^. y, p01 ^. y) (p10 ^. y, p11 ^. y)
  (_, _) -> error "Nothing to compare"
 where
  o0 = views endPoints (uncurry calcAttitude) e0
  o1 = views endPoints (uncurry calcAttitude) e1

edgeAlign :: Edge -> Edge -> Bool
edgeAlign e0@(Edge _ (p00, p01)) e1@(Edge _ (p10, p11)) = case (o0, o1) of
  (Horizontal, Horizontal) -> p00 ^. y == p10 ^. y
  (Vertical, Vertical) -> p00 ^. x == p10 ^. x
  (_, _) -> error "Nothing to compare"
 where
  o0 = views endPoints (uncurry calcAttitude) e0
  o1 = views endPoints (uncurry calcAttitude) e1

rangeOverlap :: (Ord a) => (a, a) -> (a, a) -> Bool
rangeOverlap (l0, r0) (l1, r1) = go (min l0 r0, max l0 r0) (min l1 r1, max l1 r1)
 where
  go (l0', r0') (l1', r1') | r0' <= l1' = False
  go (l0', r0') (l1', r1') | r1' <= l0' = False
  go (l0', r0') (l1', r1') = True

edgeBetween :: Edge -> (Edge, Edge) -> Bool
edgeBetween e@(Edge _ (p, _)) (e0@(Edge _ (p0, _)), e1@(Edge _ (p1, _))) = case (o, o0, o1) of
  (Horizontal, Horizontal, Horizontal) -> valueBetween (p ^. y) (p0 ^. y, p1 ^. y)
  (Vertical, Vertical, Vertical) -> valueBetween (p ^. x) (p0 ^. x, p1 ^. x)
  (_, _, _) -> error "Nothing to compare"
 where
  o = views endPoints (uncurry calcAttitude) e
  o0 = views endPoints (uncurry calcAttitude) e0
  o1 = views endPoints (uncurry calcAttitude) e1

valueBetween :: (Ord a) => a -> (a, a) -> Bool
valueBetween a (l, r) = go (min l r) (max l r)
 where
  go l' r' = a > l' && a < r'

edgeMakeRectangleInvalid :: EdgesOfRectangle -> Edge -> Bool
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge Ceiling _) | edgeAlign e b && edgeOverlap e b = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge LeftWall _) | edgeAlign e r && edgeOverlap e r = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge Floor _) | edgeAlign e t && edgeOverlap e t = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge RightWall _) | edgeAlign e l && edgeOverlap e l = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge Ceiling _) | edgeBetween e (t, b) && edgeOverlap e t = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge LeftWall _) | edgeBetween e (l, r) && edgeOverlap e l = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge Floor _) | edgeBetween e (t, b) && edgeOverlap e t = True
edgeMakeRectangleInvalid (t, l, b, r) e@(Edge RightWall _) | edgeBetween e (l, r) && edgeOverlap e l = True
edgeMakeRectangleInvalid (u, l, b, r) e = False

rectangleCorners :: Rectangle -> [(RectangleCornerType, Point)]
rectangleCorners (Rectangle (Point l t) (Point r b)) = [(RightTop, rt), (LeftTop, lt), (LeftBottom, lb), (RightBottom, rb)]
 where
  rt = Point r t
  lt = Point l t
  lb = Point l b
  rb = Point r b

polygonEdgesAt :: Polygon -> Point -> Maybe (Edge, Edge)
polygonEdgesAt polygon p = case edges of
  [e0, e1] -> Just (e0, e1)
  _ -> Nothing
 where
  edges = filter edgeAt $ edgesOfPolygon polygon
  edgeAt :: Edge -> Bool
  edgeAt (Edge _ (p0, p1)) = p0 == p || p1 == p

rectangleCornerInvalid :: Polygon -> RectangleCornerType -> Point -> Bool
rectangleCornerInvalid polygon cornerType corner = flip (maybe False) edges $
  \(e0, e1) -> case (cornerType, e0 ^. typeOfEdge, e1 ^. typeOfEdge) of
    (RightTop, LeftWall, Floor) -> True
    (RightTop, Floor, LeftWall) -> True
    (LeftTop, RightWall, Floor) -> True
    (LeftTop, Floor, RightWall) -> True
    (LeftBottom, RightWall, Ceiling) -> True
    (LeftBottom, Ceiling, RightWall) -> True
    (RightBottom, LeftWall, Ceiling) -> True
    (RightBottom, Ceiling, LeftWall) -> True
    (_, _, _) -> False
 where
  edges = polygonEdgesAt polygon corner

rectangleInvalid :: Polygon -> Rectangle -> Bool
rectangleInvalid polygon rectangle = any (edgeMakeRectangleInvalid edges') edges || any (uncurry (rectangleCornerInvalid polygon)) corners
 where
  edges = edgesOfPolygon polygon
  edges' = edgesOfRectangle rectangle
  corners = rectangleCorners rectangle

cartesianProduct :: [a] -> [(a, a)]
cartesianProduct [] = []
cartesianProduct (a : as) = [(a, a') | a' <- as] ++ cartesianProduct as

cylicPair :: [a] -> [(a, a)]
cylicPair [] = []
cylicPair li@(a : as) = zip li (as ++ [a])

dup :: a -> (a, a)
dup = id &&& id

arr2 :: (Arrow arrow) => (a -> b -> c) -> arrow (a, b) c
arr2 = arr . uncurry

solution :: ReadP Int
solution = do
  polygon <- pPolygon
  let rectangles = views vertices (sortOn (Down . areaOfRectangle) . fmap (uncurry makeRectangle) . cartesianProduct) polygon
  let result = areaOfRectangle . head $ filter (not . rectangleInvalid polygon) rectangles
  return result

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
