module Day10(day10) where

import Utils


parse :: String -> String
parse = id


day10 :: IO ()
day10 = do
  ss <- getLines 10
  let xs = parse <$> ss

  putStrLn $ "Day10: part1: " ++ show (length xs)
  putStrLn $ "Day10: part2: " ++ show ""

  return ()
