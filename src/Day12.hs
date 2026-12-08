module Day12(day12) where

import Utils


parse :: String -> String
parse = id


day12 :: IO ()
day12 = do
  ss <- getLines 12
  let xs = parse <$> ss

  putStrLn $ "Day12: part1: " ++ show (length xs)
  putStrLn $ "Day12: part2: " ++ show ""

  return ()
