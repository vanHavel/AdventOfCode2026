module Days.Day12 where

import Utils
import Grid
import AStar

import Data.Map (Map)
import qualified Data.Map as Map
import Data.Set (Set)
import qualified Data.Set as Set
import Data.Array
import Data.List.Split
import Data.Maybe

type Grid = Array Position Char
type RoomDists = Map (Direction, Direction) (Maybe Int)

parse :: String -> (Char, Grid, Grid)
parse s = 
  let [header, rec, mund] = splitOn "\n\n" s
      ident = head $ tail $ dropWhile (/= '"') header
      recGrid = parseGrid $ lines rec
      mundGrid = parseGrid $ lines mund
  in (ident, recGrid, mundGrid)
  
mundaneDists :: Grid -> RoomDists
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
       
levelDists :: Map Char (Grid, Grid) -> Map Char RoomDists -> Map Char RoomDists
levelDists rooms dists = Map.mapWithKey update dists
  where update c _ = Map.fromList [((source, sink), if dist == -1 then Nothing else Just dist) | source <- allDirs, sink <- allDirs, 
                                 let start = (points Map.! source, source), let end = (points Map.! sink, sink),
                                 let dist = aStarSearch start end (const 0) (succFun (fst $ rooms Map.! c) dists)]
        n = width $ fst $ head $ Map.elems rooms
        mid = div n 2
        points = Map.fromList [(U, (0, mid)), (D, (pred n, mid)), (L, (mid, 0)), (R, (mid, pred n))]
        succFun room dists (pos, dir) = Set.fromList $ internal ++ step 
          where costMap = dists Map.! (room ! pos)
                internal = [((pos, ndir), d) | ndir <- allDirs, ndir /= dir, Just d <- [costMap Map.! (dir, ndir)]]
                step = [((n, inverse dir), 1) | let n = move pos dir, inBounds (bounds room) n]

run :: String -> (String, String)
run s =
    let rooms = Map.fromList [(ident, (rec, mund)) | (ident, rec, mund) <- map parse $ splitOn "\n\n\n" s]
        mDists = Map.fromList [(ident, mundaneDists mund) | (ident, (_, mund)) <- Map.toList rooms]
        level9 = (iterate (levelDists rooms) mDists) !! 9
        answer = (level9 Map.! 'T') Map.! (L,R)
    in (show $ answer, "Merry Christmas!")
