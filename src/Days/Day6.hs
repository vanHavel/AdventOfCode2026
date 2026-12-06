module Days.Day6 where 

import Utils
import AStar
import Grid

import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.List.Split

coords :: [Position]
coords = [(47, 30), (29, 59), (56, 35)]

buildMap :: [String] -> Map Int (Set Int)
buildMap [] = Map.empty
buildMap (s:ss) = 
  let [left, rest] = splitOn "-" s
      rights = map read $ splitOn "," rest
      rec = buildMap ss
      leftIn = Map.insertWith Set.union (read left) (Set.fromList rights) rec
  in foldl (\m i -> Map.insertWith Set.union i (Set.singleton $ read left) m) leftIn rights 
  
bfs :: Map Int (Set Int) -> Map Int Int -> [Int] -> Int -> Map Int Int
bfs _ dists [] _ = dists
bfs adj dists frontier stage = 
  let recorded = foldl (\m i -> Map.insert i stage m) dists frontier
      step = Set.fromList [v | u <- frontier, v <- Set.toList $ adj Map.! u]
      new = Set.toList $ Set.filter (\u -> not $ Map.member u recorded) step
  in bfs adj recorded new (succ stage)
  
solve1 :: Map Int (Set Int) -> Int
solve1 adj = 
  let corners = Map.keys $ Map.filter (\s -> (length s) == 2) adj
      cornerDists = map (\c -> bfs adj Map.empty [c] 0) corners
      center = head $ [u | u <- Map.keys adj, allEqual $ map (\dists -> dists Map.! u) cornerDists]
  in center
  
isTopLeft :: Int -> Map Int Int -> Bool
isTopLeft c dists =
  let [d1, d2, d3] = map (\u -> dists Map.! u) [1, 2, 3]
      [diag1, diag2, diag3] = map (\(a, b) -> a + b) coords
  in d1 - d2 == diag1 - diag2 && d2 - d3 == diag2 - diag3
      
  
solve2 :: Map Int (Set Int) -> Position
solve2 adj = 
  let corners = Map.keys $ Map.filter (\s -> (length s) == 2) adj
      cornerDists = map (\c -> bfs adj Map.empty [c] 0) corners
      (topLeft, topLeftDists) = head $ [(c, dists) | (c, dists) <- zip corners cornerDists, isTopLeft c dists]
      topLeftPos = head $ [(y, x) | y <- [0..100], x <- [0..100], all (\(i, c) -> manhattan (y, x) c == topLeftDists Map.! i) (zip [1..3] coords)]
      targetDists = bfs adj Map.empty [2026] 0
      candidates = [(y, x) | y <- [0..100], x <- [0..100], all (\(i, c) -> manhattan (y, x) c == targetDists Map.! i) (zip [1..3] coords)]
      targetPos = head $ filter (\pos -> manhattan pos topLeftPos == topLeftDists Map.! 2026) candidates
  in targetPos

run :: String -> (String, String)
run s = 
    let adj = buildMap $ lines s
    in (show $ solve1 adj, show $ solve2 adj)