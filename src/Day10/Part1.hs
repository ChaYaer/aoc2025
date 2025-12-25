module Day10.Part1 where

import Control.Applicative ((<|>))
import Control.Arrow
import Control.Monad (void)
import Data.Bits
import Data.Bool (bool)
import Data.Functor (($>))
import Text.ParserCombinators.ReadP

newtype Lights = Lights (Xor Int) deriving (Eq, Show)

newtype Button = Button (Xor Int) deriving (Show)

data Machine = Machine {_lights :: Lights, _buttons :: [Button], _rest :: ()} deriving (Show)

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

pLights :: ReadP Lights
pLights = between (char '[') (char ']') (makeLights <$> many1 pLight)
 where
  pLight :: ReadP Bool
  pLight = (char '.' $> False) <|> (char '#' $> True)
  makeLights :: [Bool] -> Lights
  makeLights = Lights . Xor . fst . foldl (\(r, i) b -> (bool r (setBit r i) b, i + 1)) (0, 0)

pNumber :: ReadP Int
pNumber = foldl1 (\r a -> r * 10 + a) <$> many1 pDigit

pButton :: ReadP Button
pButton = between (char '(') (char ')') (makeButton <$> sepBy1 pNumber (char ','))
 where
  makeButton = Button . Xor . foldl setBit 0

pRest :: ReadP ()
pRest = between (char '{') (char '}') (void (sepBy1 pNumber (char ',')))

pMachine :: ReadP Machine
pMachine = Machine <$> (pLights <* char ' ') <*> endBy1 pButton (char ' ') <*> pRest

initLights :: Lights
initLights = Lights $ Xor 0

pushButton :: Button -> Lights -> Lights
pushButton (Button b) (Lights l) = Lights $ l `mappend` b

canLightOn :: Lights -> [Button] -> Bool
canLightOn = curry (second (foldr pushButton initLights) >>> arr2 (==))

configurationsCanStartMachine :: Machine -> [[Button]]
configurationsCanStartMachine (Machine ls bs _) = filter (canLightOn ls) $ powerSet bs

cartesianProduct :: [a] -> [(a, a)]
cartesianProduct [] = []
cartesianProduct (x : xs) = [(x, y) | y <- xs] ++ cartesianProduct xs

powerSet :: [a] -> [[a]]
powerSet [] = [[]]
powerSet (x : xs) = let xs' = powerSet xs in xs' <> ((x :) <$> xs')

dup :: a -> (a, a)
dup = id &&& id

arr2 :: (Arrow arrow) => (a -> b -> c) -> arrow (a, b) c
arr2 = arr . uncurry

solution :: ReadP Int
solution = sum . fmap (minimum . fmap length . configurationsCanStartMachine) <$> endBy1 pMachine eol

solve :: FilePath -> IO Int
solve filePath = do
  input <- readFile filePath
  return . fst . last $ readP_to_S solution input
