module Day4(day4) where

import Utils

consistent :: String -> Bool
consistent [] = True
consistent ('?':xs) = consistent xs
consistent (x:xs) = all (==x) $ filter (/='?') xs

-- Takes chunks, transposes them, checks they are all equal
period :: String -> Int
period s = until fits (+1) 1
  where
    fits n = all consistent $ transpose $ chunksOf n s

day4 :: IO ()
day4 = do
  ss <- getLines 4

  putStrLn $ "Day4: part1: " ++ show (sum $ period <$> ss)
  putStrLn $ "Day4: part2: " ++ show (period $ concat ss)
