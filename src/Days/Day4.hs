module Days.Day4 where 

import Utils

import Data.List
import Data.List.Split

possible :: Int -> String -> Bool
possible i s = 
  let groups = transpose $ chunksOf i s
      conflicts = map (nub . filter (/= '?')) groups
  in null $ filter (\c -> (length c) >= 2) conflicts
  
minCost :: String -> Int
minCost s = head [i | i <- [1..(length s)], possible i s]

run :: String -> (String, String)
run s = 
    let codes = lines s
        cost = sum $ map minCost codes
        bigCost = minCost (filter (/= '\n') s)
    in both show (cost, bigCost)