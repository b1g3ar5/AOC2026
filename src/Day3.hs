module Day3(day3) where

import Utils
import qualified Data.Set as S
      
findSquares :: Bool ->S.Set Coord -> Int
findSquares b s
  | S.size s < 4 = 0 
  | otherwise = (sum $ squares x <$> S.toList xs) + findSquares b xs
  where
    Just (x, xs) = S.minView s
    squares :: Coord -> Coord -> Int
    -- Extra constraint if lines must be horizontal or vertical
    squares p1@(x1,y1) p2@(x2,y2) = sum [1 | if b then x1==x2 || y1==y2 else True
                                           , (p1+d) `S.member` xs
                                           , (p2+d) `S.member` xs]
      where
        d = clockTurn (x2-x1, y2-y1)


day3 :: IO ()
day3 = do
  ss <- getLines 3
  let xs = S.fromList $ fst <$> filter snd (parseGridWith (=='#') ss)

  putStrLn $ "Day3: part1: " ++ show (findSquares True xs)
  putStrLn $ "Day3: part2: " ++ show (findSquares False xs)

  return ()


