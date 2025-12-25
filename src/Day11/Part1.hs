module Day11.Part1 where

import Control.Monad (void)
import Data.Char (isAlpha)
import Data.Map
import Text.ParserCombinators.ReadP

type Server = String

type Wire = (Server, [Server])

type Wires = Map Server [Server]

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

findPathOut :: Wires -> Server -> [[Server]]
findPathOut _ "out" = return ["out"]
findPathOut ws s = do
  n <- ws ! s
  ps <- findPathOut ws n
  return $ s : ps

solution :: ReadP Int
solution = length . flip findPathOut "you" . fromList <$> endBy1 pWire eol

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
