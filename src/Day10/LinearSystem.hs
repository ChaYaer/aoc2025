{-# LANGUAGE BangPatterns #-}
{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TemplateHaskell #-}
{-# LANGUAGE TupleSections #-}

module Day10.LinearSystem (LinearSystem (..), Equation (..), Solution (..), homogeneousSolutions, solveLinearSystem, generateParticularSolution, checkSolution) where

import Control.Arrow
import Control.Lens hiding (Empty)
import Data.Bool (bool)
import Data.List (sortOn)
import Data.Maybe (fromMaybe, mapMaybe)
import Data.Ord (Down (..))
import Debug.Trace (traceShowId)

data Equation = Equation {_coefficients :: [Int], _result :: Int} deriving (Show)

data LinearSystem = LinearSystem {_equations :: [Equation], _numberOfVariables :: Int} deriving (Show)

data Solution = Solution {_particularSolutions :: [Int], _homogeneousSolutions :: [(Int, [Int])], _factors :: [Int]} deriving (Show)

type Repr = Maybe (Int, (Int, Int, [(Int, Int)]))

makeLenses ''Equation
makeLenses ''LinearSystem
makeLenses ''Solution

data PivotIndex
  = NoPivot
  | PivotIndex Int
  deriving (Eq)

instance Ord PivotIndex where
  compare NoPivot NoPivot = EQ
  compare NoPivot (PivotIndex _) = GT
  compare (PivotIndex _) NoPivot = LT
  compare (PivotIndex x) (PivotIndex y) = compare x y

normalizePivot :: Equation -> Equation
normalizePivot e@(Equation cs r) = case pivotIndex e of
  NoPivot -> e
  PivotIndex i -> let f = signum (cs !! i) in Equation (fmap (`div` f) cs) (r `div` f)

equationEmpty :: Equation -> Bool
equationEmpty (Equation cs r) = all (== 0) (r : cs)

simplifyEquation :: Equation -> Equation
simplifyEquation e@(Equation cs _) | all (== 0) cs = e
simplifyEquation e@(Equation cs r) = let f = foldr gcd r cs in Equation ((`div` f) <$> cs) (r `div` f)

equationToRepr :: Equation -> Repr
equationToRepr e@(Equation cs r) = case pivotIndex e of
  NoPivot -> Nothing
  PivotIndex i ->
    let ics = fmap (over _2 negate) . filter ((/= 0) . snd) . drop (i + 1) $ zip [0 ..] cs
        f = cs !! i
     in Just (i, (f, r, ics))

substitudeEquationBy :: Equation -> [Repr] -> Equation
substitudeEquationBy e@(Equation cs r) rs =
  foldr
    ( \i e' ->
        let _ = traceShowId e'
            repr = (rs !! i)
         in e' |* maybe 1 (view (_2 . _1)) repr |-| reprToEquation repr (views coefficients length e') |* views coefficients (!! i) e'
    )
    e
    [0 .. length cs - 1]

reprToEquation :: Repr -> Int -> Equation
reprToEquation Nothing n = Equation (replicate n 0) 0
reprToEquation (Just (i, (f, p, hs))) n = Equation cs p
 where
  cs = (\i' -> bool f (maybe 0 negate (lookup i' hs)) (i' /= i)) <$> [0 .. (n - 1)]

pivotIndex :: Equation -> PivotIndex
pivotIndex (Equation cs _) | all (== 0) cs = NoPivot
pivotIndex (Equation cs _) = PivotIndex . length $ takeWhile (== 0) cs

equationMultiply :: Equation -> Int -> Equation
equationMultiply e x = e & coefficients %~ fmap (* x) & result %~ (* x)

equationSub :: Equation -> Equation -> Equation
equationSub e1 e2 = e1 & coefficients %~ zipWith (flip (-)) (view coefficients e2) & result %~ flip (-) (view result e2)

(|*) :: Equation -> Int -> Equation
(|*) = equationMultiply

infixl 7 |*

(|-|) :: Equation -> Equation -> Equation
(|-|) = equationSub

infixl 6 |-|

eliminatePivot :: Equation -> Equation -> Equation
eliminatePivot e0@(Equation es0 _) e1@(Equation es1 _) = case pivotIndex e0 of
  NoPivot -> e1
  PivotIndex i ->
    let p0 = (es0 !! i) -- p0 /= 0
        p1 = (es1 !! i)
        e' = (e1 |* p0) |-| (e0 |* p1)
     in e'

eliminateFromTopToBottom :: ([Equation] -> [Equation]) -> [Equation] -> [Equation]
eliminateFromTopToBottom _ [] = []
eliminateFromTopToBottom sort (e : es) = e : eliminateFromTopToBottom sort (sort $ fmap (simplifyEquation . eliminatePivot e) es)

forwardEliminate :: LinearSystem -> LinearSystem
forwardEliminate = let sort = sortOn pivotIndex in over equations (sort >>> eliminateFromTopToBottom sort)

backSubstitute :: LinearSystem -> LinearSystem
backSubstitute = let sort = sortOn (Down . pivotIndex) in over equations (sort >>> eliminateFromTopToBottom sort >>> sortOn pivotIndex)

solveLinearSystem :: LinearSystem -> Solution
solveLinearSystem = forwardEliminate >>> backSubstitute >>> makeSolution

makeSolution :: LinearSystem -> Solution
makeSolution sys = Solution ps (filter (not . null . snd) hs) fs
 where
  sys' = over equations (fmap normalizePivot) sys
  reprs = views equations (mapMaybe equationToRepr) sys'
  nvs = view numberOfVariables sys'
  ps = [maybe 0 (view _2) (lookup i reprs) | i <- [0 .. (nvs - 1)]]
  hs = [(i,) $ maybe [maybe (bool 0 1 (i' == i)) ((fromMaybe 0 . lookup i) . view _3) (lookup i' reprs) | i' <- [0 .. (nvs - 1)]] (const []) (lookup i reprs) | i <- [0 .. (nvs - 1)]]
  fs = [maybe 1 (view _1) (lookup i reprs) | i <- [0 .. (nvs - 1)]]

generateParticularSolution :: Solution -> [Int] -> Maybe [Int]
generateParticularSolution (Solution ps hs fs) vs = bool Nothing (Just $ fmap fst qrs) (all ((== 0) . snd) qrs)
 where
  qrs = zipWith (flip quotRem) fs $ foldr (zipWith (+)) (replicate (length ps) 0) $ ps : zipWith (\(_, xs) v -> fmap (* v) xs) hs vs

checkSolution :: Solution -> LinearSystem -> Bool
checkSolution solutionSet system = views equations (all (equationEmpty . (`substitudeEquationBy` reprs))) system
 where
  reprs :: [Repr]
  reprs = [maybe (Just (i, (views factors (!! i) solutionSet, views particularSolutions (!! i) solutionSet, views homogeneousSolutions (fmap (second (!! i))) solutionSet))) (const Nothing) (views homogeneousSolutions (lookup i) solutionSet) | i <- [0 .. view numberOfVariables system - 1]]
