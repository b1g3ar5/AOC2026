module Day2(day2) where

import Utils
import qualified Data.Map as M

cix :: Char -> Int
cix 'r' = 0
cix 'o' = 1
cix 'y' = 2
cix 'g' = 3
cix 'b' = 4
cix 'v' = 5
cix c = error $ "cix: unknown color: " ++ [c]

diff :: Char -> Char -> Int
diff a b = m + if m==0 then 6 else 0
  where
    m = ((cix b) - (cix a)) `mod` 6

dist :: String -> Int
dist xs = fst $ foldl (\(n,c) d -> (n + (diff c d),d)) (0,'r') xs

day2 :: IO ()
day2 = do
  ss <- getLines 2

  let xs :: String
      xs = ss!!0
      mp = M.fromList $ (\g -> (head g, length g)) <$> group (sort xs)
      ys = foldl (\acc c -> acc ++ replicate (M.findWithDefault 0 c mp) c) [] "rvbgyo"

  putStrLn $ "Day2: part1: " ++ show (dist xs)
  putStrLn $ "Day2: part2: " ++ show (dist ys)

  return ()

