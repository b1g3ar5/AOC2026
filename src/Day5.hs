module Day5(day5) where

import Utils 
import qualified Data.Set as S


toDigits :: Int -> [Int]
toDigits i = reverse $ go i
  where
    go :: Int -> [Int]
    go i
      | i<10 = [i]
      | otherwise = r : go q
      where
        (q,r) = i `quotRem` 10

fromDigits :: [Int] -> Int
fromDigits (xs) = go $ reverse xs
  where
    go [] = 0
    go (x:xs) = x + 10 * go xs

toOct :: Int -> Int
toOct i = fromDigits $ reverse $ go i
  where
    go :: Int -> [Int]
    go i
      | i<8 = [i]
      | otherwise = r : go q
      where
        (q,r) = i `quotRem` 8


-- The allowed functions
zto9, bksp, oto9, div2, oct, j3, j2, t9, t5 :: Int -> Int
zto9 i = fromDigits $ (\j -> if (j == 0) then 9 else j) <$> toDigits i
bksp i = i `div` 10
oto9 i = fromDigits $ (\j -> if (j == 1) then 9 else j) <$> toDigits i
div2 i = i `div` 2
oct i = toOct i
j3 i = 10*i+3
j2 i = 10*i+2
t9 i = 9*i
t5 i = 5*i


--[0->9] [bksp] [1->9] [/2] [oct] [3] [2] [*9] [*5]
fns :: [Int -> Int]
fns = [zto9, bksp, oto9, div2, oct, j3, j2, t9, t5]

reachable3 :: [Int -> Int] -> S.Set Int
reachable3 f = S.fromList [f3 $ f2 $ f1 0 | f1 <- f, f2 <- f, f3 <- f]

-- bfs tracks numbers seen, so only new numbers will be added to the 
-- pipeline and so it will be quite quick.
reachable :: [Int -> Int] -> [Int]
reachable fns = bfs next [0]
  where
    next :: Int -> [Int]
    next i = filter (<10000) $ (\f -> f i) <$> fns


day5 :: IO ()
day5 = do
  putStrLn $ "Day5: part1: " ++ show (sum $ reachable3 fns)
  putStrLn $ "Day5: part2: " ++ show (sum $ reachable fns)

  return ()
