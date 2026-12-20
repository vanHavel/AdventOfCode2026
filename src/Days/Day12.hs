module Days.Day12 where

import Utils
import Grid

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Array
import Data.List.Split

type Grid = Array Position Char

parse :: String -> (Char, Grid, Grid)
parse s = 
  let [header, rec, mund] = splitOn "\n\n" s
      ident = head $ tail $ dropWhile (/= '"') header
      recGrid = parseGrid $ lines rec
      mundGrid = parseGrid $ lines mund
  in (ident, recGrid, mundGrid)
  
mundaneDists :: Grid -> Map (Direction, Direction) (Maybe Int)
mundaneDists grid = 
  let n = width grid
      mid = div n 2
      points = Map.fromList [(U, (0, mid)), (D, (pred n, mid)), (L, (mid, 0)), (R, (mid, pred n))]
  in Map.fromList [((d1, d2), Map.lookup (points Map.! d2) ds) | d1 <- allDirs, let ds = bfs grid [(points Map.! d1)] 0 Map.empty, d2 <- allDirs]
  
bfs :: Grid -> [Position] -> Int -> Map Position Int -> Map Position Int
bfs grid frontier stage dists = 
  if frontier == [] then dists
  else let updated = foldl (\m f -> Map.insert f stage m) dists frontier
           next = [n | f <- frontier, n <- neighbors f, inBounds (bounds grid) n, '.' == grid ! n, Map.notMember n updated]
       in bfs grid next (succ stage) updated

run :: String -> (String, String)
run s =
    let rooms = Map.fromList [(ident, (rec, mund)) | (ident, rec, mund) <- map parse $ splitOn "\n\n\n" s]
        dists = Map.fromList [(ident, mundaneDists mund) | (ident, (_, mund)) <- Map.toList rooms]
    in (show $ dists Map.! 's', show $ rooms Map.! 's')
