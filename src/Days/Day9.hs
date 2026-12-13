module Days.Day9 where

import Utils
import Grid

import Data.Array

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

run :: String -> (String, String)
run s =
    let grid = parseGrid $ lines s
        filled = fill grid
    in (show $ gridCost filled, show $ elems filled)
