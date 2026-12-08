module Day9(day9) where

import Utils


parse :: String -> String
parse = id


day9 :: IO ()
day9 = do
  ss <- getLines 9
  let xs = parse <$> ss

  putStrLn $ "Day9: part1: " ++ show (length xs)
  putStrLn $ "Day9: part2: " ++ show ""

  return ()
