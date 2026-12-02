module Days.Day1 where 

import Utils

import Data.Composition
import Data.Function
import Data.List

run :: String -> (String, String)
run s = 
    let nums = map read $ lines s 
        counts = map (\l -> (head l, length l)) . group $ sort nums
        sortedCounts = sortBy (compare `on` snd) counts
    in both (show . product . map fst . take 3) (reverse sortedCounts, sortedCounts)