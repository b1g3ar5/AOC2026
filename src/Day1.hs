module Day1(day1) where

import Utils


day1 :: IO ()
day1 = do
  ss <- getLines 1
  let xs :: [Int]
      xs = read <$> ss
      top3product f = product . (head <$>) <$> take 3 . sortOn f . group . sort

  putStrLn $ "Day1: part1: " ++ show ( top3product (Down . length) xs)
  putStrLn $ "Day1: part2: " ++ show ( top3product length xs)

  return ()

