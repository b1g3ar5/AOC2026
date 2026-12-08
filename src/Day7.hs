{-# OPTIONS_GHC -Wno-orphans #-}

module Day7(day7) where

import Utils hiding (Coord(..), scale)
import qualified Data.Map as M

-- This took me ages with a lot of excursions into more complicated solvers
-- and reductions that made things very complicated - there was a lot of deleted code
-- Now it's quite neat.

type Coord = (Rational, Rational) -- So I don't have to worry about Int division

instance Num Coord where
  (+) :: Coord -> Coord -> Coord
  (x1, y1) + (x2, y2) = (x1+x2, y1+y2)
  (-) :: Coord -> Coord -> Coord
  (x1, y1) - (x2, y2) = (x1-x2, y1-y2)
  (*) :: Coord -> Coord -> Coord
  (x1, y1) * (x2, y2) = (x1*x2, y1*y2)
  abs :: Coord -> Coord
  abs (x, y) = (abs x, abs y)
  signum :: Coord -> Coord
  signum (x, y) = (signum x, signum y)
  fromInteger :: Integer -> Coord
  fromInteger i = (fromInteger i, 0)


type Id = String
-- Fact was good enough for part1 but not for part2
data Fact = At Id Coord | Offset Id Id Coord | Between Id Id Id deriving (Show, Eq)
-- We need linear equations - lhs = linear comination of variables
--                          - rhs = a number
data Eqn = Eqn {vars :: M.Map Id Rational, rhs :: Rational} deriving (Eq, Show)
type Substitutions = M.Map Id Eqn

parseFact :: String -> Fact
parseFact s
  | ws!!2 == "between" = Between (ws!!0) (ws!!5) (ws!!3)
  | ws!!2 == "at" = At (ws!!0) (fromInteger $ read $ cs!!0, fromInteger $ read $ cs!!1)
  | otherwise = Offset (ws!!0) (ws!!4) ((fromInteger $ read $ ds!!0, fromInteger $ read $ ds!!1))
  where
    ws = words s
    cs = splitOn ',' $ filter (/='+') $ ws!!3
    ds = splitOn ',' $ filter (/='+') $ ws!!2  


toEqn :: (Coord -> Rational) -> Fact -> Eqn
toEqn f (At v c) = Eqn (M.singleton v 1) (f c)
toEqn f (Offset a b c) = Eqn (M.fromList [(a,1), (b,-1)]) (f c)
toEqn _ (Between a b c) = Eqn (M.fromList [(a,2), (b,-1), (c,-1)]) 0

-- Get rid of zerp
clean :: Eqn -> Eqn
clean (Eqn vs r) = Eqn (M.filter (/=0) vs) r

scale :: Rational -> Eqn -> Eqn
scale coeff (Eqn vs r) = Eqn (M.map (*coeff) vs) (r*coeff)

normalise :: Id -> Eqn -> Eqn
normalise v e = scale (1/cv) e 
  where
   cv = (vars e) M.! v

-- M.unionWith is useful here
addScaled :: Rational -> Eqn -> Eqn -> Eqn
addScaled k (Eqn e1 r1) e2 = Eqn (M.unionWith (+) e1 ke2) (r1+kr2)
  where
    Eqn ke2 kr2 = scale k e2

-- substitute v from pivot eqn into the other equation
-- e' = e - (coeff of v in e) * pivotNormalised
substitute :: Id -> Eqn -> Eqn -> Eqn
substitute v pivot e@(Eqn es _) = clean $ addScaled (-cv) e p1
  where
    cv = M.findWithDefault 0 v es
    p1 = normalise v pivot


-- Eliminate one equation by putting it in the Substitutions

-- Firstly substitute in the equation all the variables already in the Substitutions
-- Take one of the remaining variables (ie. it wasn't substituted yet)
-- Substitute the new variable in all the existing Substitutions
-- Add the new variable and it's equation to the Substitutions

-- If there wer no variable left to choose it's either an error (r/=0) or redundant
eliminate :: Substitutions -> Eqn -> Substitutions
eliminate pmp e
  | M.null (vars e') = if rhs e' == 0 then pmp else error ("Inconsistent I think - if no vars rhs should be 0")
  | otherwise = M.insert v newE (M.map (substitute v newE) pmp)
  where
    e' = foldl' (\acc pv -> substitute pv (pmp M.! pv) acc) (clean e)
                (filter (`M.member` pmp) (M.keys (vars e)))
    v  = fst (M.findMin (vars e'))
    newE = normalise v e'
    

-- Moves eqns into the Substitutions
-- Hopefully at the end the Substitutions that we need are just assignments
solve :: [Eqn] -> Substitutions
solve = foldl' eliminate M.empty

day7 :: IO ()
day7 = do
  ss <- getLines 7

  let facts = parseFact <$> ss
      xeqn = toEqn fst <$> facts
      yeqn = toEqn snd <$> facts
      -- Once all eqns are in the pivots
      px = solve xeqn
      py = solve yeqn
      solution  id = (floor $ rhs $ px M.! id, floor $ rhs $ py M.! id)

  putStrLn $ "Day7: part1: " ++ show (solution "SHOVEL")
  putStrLn $ "Day7: part2: " ++ show (solution "X")

  return ()

