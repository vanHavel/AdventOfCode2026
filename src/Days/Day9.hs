module Days.Day9 where

import Utils
import Grid
import UnionFind

import Data.Array
import Data.Array.ST
import Control.Monad.ST
import qualified Data.Map as Map

trace :: Direction -> Direction -> Char
trace U D = '|'
trace L R = '-'
trace D L = '7'
trace D R = 'F'
trace U L = 'J'
trace U R = 'L'
trace a b = trace b a

connects :: Char -> [Direction]
connects '|' = [U, D]
connects '-' = [L, R]
connects 'F' = [D, R]
connects 'J' = [U, L]
connects 'L' = [U, R]
connects '7' = [L, D]
connects _ = []

cost :: Char -> Int
cost '|' = 2
cost '-' = 3
cost 'F' = 5
cost 'J' = 13
cost 'L' = 11
cost '7' = 7
cost _ = 0

gridCost :: Array Position Char -> Int
gridCost grid = foldl' (+) 0 $ map (\((y,x), c) -> (cost c) * (1 + y + 1000 * x)) $ assocs grid

neighborhood :: Array Position Char -> Position -> [(Direction, Bool)]
neighborhood grid pos = [(dir, connected) | dir <- allDirs, let n = move pos dir, inBounds (bounds grid) n, 
                                            let nval = grid ! n,
                                            let connected = elem (inverse dir) (connects nval),
                                            nval == '.' || connected]
                                                    
update :: Array Position Char -> Array Position Char
update grid = grid // updates
  where updates = [(pos, val) | pos <- range (bounds grid), grid ! pos == '.',
                                let ns = neighborhood grid pos, let cs = map fst $ filter snd ns,
                                let val = if (length cs == 2) then trace (cs !! 0) (cs !! 1)
                                          else if (length ns == 2) then trace (fst $ (ns !! 0)) (fst $ (ns !! 1))
                                          else 'X',
                                val /= 'X']
                                
fill ::  Array Position Char -> Array Position Char
fill grid = let rec = update grid in if rec == grid then grid else fill rec

check :: Array Position Char -> Bool
check grid = [] == [ pos |
    pos <- range (bounds grid), grid ! pos == '.',
    let ns = neighborhood grid pos, let cs = map fst $ filter snd ns,
    (length cs >= 3) || (length ns <= 1)
  ]
  
noLoop :: Array Position Char -> Bool
noLoop grid = 
  let comps = filter (\c -> length c > 1) $ components grid
  in if null (posWhere (== '.') grid) && length comps == 1 then True
    else all (\e -> length e == 2) [ends | comp <- comps, 
                                           let ends = [pos | pos <- comp, let ns = neighborhood grid pos, 
                                                             let free = filter (\n -> (not $ snd n) && (elem (fst n) (connects $ grid ! pos))) ns, 
                                                             length free == 1]
                               ]

components :: Array Position Char -> [[Position]]
components grid = runST $ do
    world <- newListArray (1, n) [1..n]
    unionFind mappedEdges world
    groups <- allRegions world
    return $ map (\g -> map (\i -> elemMap Map.! i) g) groups
  where elements = [pos | pos <- range (bounds grid), not $ elem (grid ! pos) ".#"]
        edges = [(pos, move pos dir) | pos <- elements, dir <- map fst $ filter snd $ neighborhood grid pos, elem dir (connects $ grid ! pos)]
        n = length elements
        indexMap = Map.fromList (zip elements [1..])
        elemMap = Map.fromList (zip [1..] elements)
        mappedEdges = map (\(a, b) -> (indexMap Map.! a, indexMap Map.! b)) edges

complete :: Array Position Char -> Maybe (Array Position Char)
complete grid = 
  if free == [] then (if check grid then Just grid else Nothing)
  else firstJust [complete updated | option <- options, let updated = fill (grid // [option]), check updated, noLoop updated]
  where free = posWhere (== '.') grid
        (checkPos, checkDir) = head $ [(pos, c) | pos <- free, let ns = neighborhood grid pos, let cs = map fst $ filter snd ns, 
                                                  length cs == 1, c <- cs]
        options = [(checkPos, val) | let ns = neighborhood grid checkPos, val <- "7FJL-|", 
                                elem checkDir (connects val), all (\d -> elem d (map fst ns)) (connects val)]

run :: String -> (String, String)
run s =
    let grid = parseGrid $ lines s
        filled = fill grid
        Just solved = complete filled
    in (show $ gridCost filled, show $ gridCost solved)
