module Days.Day10 where

import Utils
import Grid
import AStar

import Data.Array
import Data.List
import Data.List.Split
import qualified Data.Set as Set
import Data.Set (Set)
import qualified Data.Map as Map
import Data.Map (Map)
import Data.Function
import Control.Parallel.Strategies

type Grid = Array Position Char
type State = Position

solve :: Grid -> Int
solve grid = aStarSearch robot goal h s
    where robot = head $ posWhere (\val -> val == '@') grid
          goal = head $ posWhere (\val -> val == 'S') grid
          h bot = manhattan bot goal
          s bot = Set.fromList $ [(n, 1) | n <- neighbors bot, inBounds (bounds grid) n, (grid ! n) /= '#']
          
broadSolve :: Grid -> Int
broadSolve grid = aStarSearch bots goal h s
  where bots = sortBy (compare `on` snd) $ posWhere (\val -> val == '@') grid
        goal = sortBy (compare `on` snd) $ posWhere (\val -> val == 'S') grid
        dists = bfs grid goal 1 (Map.fromList [(g, 0) | g <- goal])
        h bots = maximum $ [dists Map.! pos | pos <- bots]
        s bots = Set.fromList $ [(map (saveMove dir) bots, 1) | dir <- allDirs]
        saveMove dir pos = let target = move pos dir in if grid ! target /= '#' then target else pos
        
bfs :: Grid -> [Position] -> Int -> Map Position Int -> Map Position Int
bfs _ [] _ dists = dists
bfs grid frontier stage dists = 
  let ns = [n | pos <- frontier, dir <- allDirs, let n = move pos dir, 
                inBounds (bounds grid) n, (grid ! n) /= '#', not $ Map.member n dists]
  in bfs grid ns (succ stage) $ foldl (\m n -> Map.insert n stage m) dists ns

run :: String -> (String, String)
run s =
    let sections = map vsplit $ splitOn "\n\n" s
        sums = map (sum . map solve) sections
        grids = map (parseGrid . lines) $ splitOn "\n\n" s
        solutions = parMap rdeepseq broadSolve grids
    in (show $ product sums, show $ product solutions)

vsplit :: String -> [Grid]
vsplit s = 
  let ts = transpose $ lines s
      n = length (head ts)
      divider = take n $ repeat '#'
      subs = splitWhen (== divider) ts
  in map (parseGrid . transpose) $ filter (/= []) subs