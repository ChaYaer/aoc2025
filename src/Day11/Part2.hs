{-# LANGUAGE LambdaCase #-}
{-# LANGUAGE TupleSections #-}

module Day11.Part2 where

import Control.Lens hiding (Empty)
import Control.Monad (void)
import Control.Monad.RWS
import Data.Char (isAlpha)
import Data.Map hiding (filter)
import Data.Monoid (Ap (..), Sum (..))
import Debug.Trace (traceShowId)
import Text.ParserCombinators.ReadP

type Server = String

type Wire = (Server, [Server])

type Wires = Map Server [Server]

data PathState
  = NoPath
  | PathWithNone
  | PathWithDAC
  | PathWithFFT
  | PathWithBoth
  deriving (Eq, Show)

promotePathState :: Server -> PathState -> PathState
promotePathState _ NoPath = NoPath
promotePathState _ PathWithBoth = PathWithBoth
promotePathState "dac" PathWithNone = PathWithDAC
promotePathState "dac" PathWithFFT = PathWithBoth
promotePathState "dac" PathWithDAC = PathWithDAC
promotePathState "fft" PathWithNone = PathWithFFT
promotePathState "fft" PathWithDAC = PathWithBoth
promotePathState "fft" PathWithFFT = PathWithFFT
promotePathState _ PathWithNone = PathWithNone
promotePathState _ PathWithDAC = PathWithDAC
promotePathState _ PathWithFFT = PathWithFFT

eol :: ReadP ()
eol = void (char '\n')

pServer :: ReadP Server
pServer = count 3 (satisfy isAlpha)

pWire :: ReadP Wire
pWire = do
  i <- pServer
  _ <- string ": "
  os <- sepBy1 pServer (char ' ')
  return (i, os)

-- | Monadic version of 'foldMap'
foldMapM :: (Applicative m, Foldable t, Monoid b) => (a -> m b) -> t a -> m b
foldMapM f = getAp <$> foldMap (Ap . f)

pathNumberBetweenWithoutVisiting :: Wires -> (Server, Server) -> Server -> Sum Int
pathNumberBetweenWithoutVisiting wires (source, target) exclusion | source == target = Sum 1
pathNumberBetweenWithoutVisiting wires (source, target) exclusion | source == exclusion = Sum 0
pathNumberBetweenWithoutVisiting wires (source, target) exclusion = foldMap (flip (pathNumberBetweenWithoutVisiting wires) exclusion . (,target)) (wires ! source)

type M = RWS Wires () (Map (Server, Server, Server) Integer)

downStreams :: Server -> M [Server]
downStreams s = let _ = traceShowId s in views id (! s)

pathNumberBetweenWithoutVisitingM :: (Server, Server) -> Server -> M (Sum Integer)
pathNumberBetweenWithoutVisitingM (source, target) exclusion | source == target = return (Sum 1)
pathNumberBetweenWithoutVisitingM (source, target) exclusion | source == exclusion = return (Sum 0)
pathNumberBetweenWithoutVisitingM (source, target) exclusion =
  uses id (!? (source, target, exclusion)) >>= \case
    Just i -> return $ Sum i
    Nothing -> do
      ns <- downStreams source
      x <- foldMapM (flip pathNumberBetweenWithoutVisitingM exclusion . (,target)) ns
      modifying id (insert (source, target, exclusion) (getSum x))
      return x

pathNumberGoThroughDACAndFFTBoth :: M Integer
pathNumberGoThroughDACAndFFTBoth = do
  (Sum svrToDac) <- pathNumberBetweenWithoutVisitingM ("svr", "dac") "fft"
  (Sum svrToFft) <- pathNumberBetweenWithoutVisitingM ("svr", "fft") "dac"
  (Sum dacToFft) <- pathNumberBetweenWithoutVisitingM ("dac", "fft") "out"
  (Sum fftToDac) <- pathNumberBetweenWithoutVisitingM ("fft", "dac") "out"
  (Sum dacToOutput) <- pathNumberBetweenWithoutVisitingM ("dac", "out") "fft"
  (Sum fftToOutput) <- pathNumberBetweenWithoutVisitingM ("fft", "out") "dac"
  return $ (svrToDac * dacToFft * fftToOutput) + (svrToFft * fftToDac * dacToOutput)

findPathOut :: Wires -> Server -> [PathState]
findPathOut _ "out" = return PathWithNone
findPathOut ws s = do
  n <- ws ! s
  ps <- findPathOut ws n
  return $ promotePathState s ps

solution :: ReadP Integer
solution = view _1 . flip (runRWS pathNumberGoThroughDACAndFFTBoth) empty . fromList . (("out", []) :) <$> endBy1 pWire eol

solve :: FilePath -> IO Integer
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
