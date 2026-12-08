module Day11(day11) where

import Utils


parse :: String -> String
parse = id


day11 :: IO ()
day11 = do
  ss <- getLines 11
  let xs = parse <$> ss

  putStrLn $ "Day11: part1: " ++ show (length xs)
  putStrLn $ "Day11: part2: " ++ show ""

  return ()
