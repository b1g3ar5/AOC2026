module Day8(day8) where

-- Data
seed :: String
seed = "nrjgmfpv"
seedLen, start1, start2, len :: Int
seedLen = 8
start1 = 1492
start2 = 100000000000000 + start1
len = 16

mkPassword1 :: Int -> String -> String
mkPassword1 dp s = go 1 s
  where
    go n s
      | length s >= (dp + len) = take len $ drop dp s
      | otherwise = go (n+1) $ s ++ reverse (take n $ drop (n-1) s)


-- The string length is N = (length of seed) + n*(n+1)/2 where
-- n is the minium n such that N > start + (length of password)
-- Near enough n = sqrt(2*start) 
-- So the last bunch of letters was of length n from (n-1)->2*n in the previous string
-- To avoid ealing with cases where the password might stray into another section
-- I defer to mkPassword1
mkPassword2 :: Int -> String -> String
mkPassword2 start s
  | start < 500 = mkPassword1 start s
  | otherwise = reverse $ mkPassword2 nextStart s
      where
        n = ceiling $ sqrt $ fromIntegral $ start * 2
        -- next = (n-1) + (length of string now) - (end of password)
        nextStart = n-1 + (n*(n+1)`div`2 + seedLen) - (start + len)

day8 :: IO ()
day8 = do
  putStrLn $ "Day8: part1: " ++ show (mkPassword1 (start1-1) seed)
  putStrLn $ "Day8: part2: " ++ show (mkPassword2 (start2-1) seed)
  return ()


