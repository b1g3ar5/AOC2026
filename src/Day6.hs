module Day6(day6) where

import Utils hiding (bfs)
import qualified Data.IntMap as M

parseLine :: String -> (Int, [Int])
parseLine s = (read $ ps!!0, read <$> words ((\c -> if c==',' then ' ' else c) <$> ps!!1))
  where
    ps = splitOn '-' s

augment :: (Int, [Int]) -> [(Int, [Int])]
augment (j,ks) = (j,ks): ((\k -> (k,[j])) <$> ks)

parse :: [String] -> M.IntMap [Int]
parse ls = foldl' (\mp (i,xs) -> M.insertWith (++) i xs mp) M.empty $ concat $ augment . parseLine <$> ls

isCorner :: [Int] -> Bool
isCorner = (==2) . length 

-- Build a distance map from the corner - it's a bfs
mkDistanceMap :: M.IntMap [Int] -> Int -> M.IntMap Int
mkDistanceMap g s = go (M.singleton s 0) [s]
  where
    go seen [] = seen
    go seen pts = go newSeen nxt
      where
        nxt = nubOrd [ j | i <- pts, j <- g M.! i, j `M.notMember` seen ]
        newDist = seen M.! head pts + 1 -- dist to corner is 1 more
        newSeen = foldr (\j -> M.insert j newDist) seen nxt

side :: M.IntMap [Int] -> Int
side g = round (sqrt (fromIntegral (M.size g) :: Double))

-- Build coords from distances
-- distA = x + y,  distB = (n-1-x) + y   =>  solve for x and y.
toGrid :: M.IntMap [Int] -> M.IntMap Coord
toGrid g = M.intersectionWith toCoord distA distB
  where
    n  = side g
    cs = M.keys $ M.filter isCorner g
    a  = head cs
    distA = mkDistanceMap g a
    b  = head [ c | c <- cs, distA M.! c == n - 1 ]
    distB = mkDistanceMap g b
    -- Works out the Coord from the distances to the corners
    toCoord da db = ((da - db + n - 1) `div` 2, (da + db - (n - 1)) `div` 2)


-- Middle is dist n-1 from all corners
findMiddle :: M.IntMap [Int] -> Int
findMiddle g = head [ k | (k, dist) <- M.toList (M.unionsWith max dists), dist == n - 1 ]
  where
    n = side g
    dists = mkDistanceMap g <$> M.keys (M.filter isCorner g)


-- The 8 rotations/reflections of the grid.
transformations :: [Coord -> Coord]
transformations = [ f . s | f <- [id, \(x, y) -> (y, x)] -- flip or not
                  , s <- [ \(x, y) -> (sx * x, sy * y) | sx <- [1, -1], sy <- [1, -1] ] ]


-- Find the rotation/reflection + shift that puts every anchor light where it belongs.
fitGrid :: M.IntMap Coord -> [(Int, Coord)] -> M.IntMap Coord
fitGrid _ [] = error $ "None of the transformations worked"
fitGrid g targets@((i0, (tx, ty)) : _) = head
  [ movedG | s <- transformations
           , let (ax, ay) = s (g M.! i0)
                 -- move each point by the error in the first target
                 move p = let (px, py) = s p in (px - ax + tx, py - ay + ty)
                 movedG = M.map move g
           , all (\(i, c) -> movedG M.! i == c) targets ] -- all targets correct!

day6 :: IO ()
day6 = do
  ss <- getLines 6

  let xs :: M.IntMap [Int]
      xs = parse ss
      g = toGrid xs
      targets :: [Coord]
      targets = [(47,30), (29,59), (56,35)]
      fitted = fitGrid g (zip [1, 2, 3] targets)
  
  putStrLn $ "Day6: part1: " ++ show (findMiddle xs)
  putStrLn $ "Day6: part2: " ++ show (fitted M.! 2026)

  return ()
