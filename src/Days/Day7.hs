module Days.Day7 where

import Utils
import Grid

import Data.List.Split
import Data.Map (Map)
import qualified Data.Map as Map

data Info = At String Position | From String (Int, Int) String | Between String String String deriving (Eq, Show)
about :: Info -> String
about (At s _) = s; about (From s _ _) = s; about (Between s _ _) = s
isBetween :: Info -> Bool
isBetween (Between _ _ _) = True; isBetween _ = False

between :: Position -> Position -> Position
between (p1, p2) (q1, q2) = (p1 + ((q1 - p1) `div` 2), p2 + ((q2 - p2) `div` 2))

scaleDiv :: Int -> (Int, Int) -> (Int, Int)
scaleDiv d (v1, v2) = (v1 `div` d, v2 `div` d)

parse :: String -> Info
parse s = 
  let ws = words s 
  in case (length ws) of
    4 -> At (ws !! 0) (parseTuple $ ws !! 3)
    5 -> From (ws !! 0) (parseTuple $ ws !! 2) (ws !! 4)
    6 -> Between (ws !! 0) (ws !! 3) (ws !! 5)
  where parseTuple s = let [i1, i2] = splitOn "," (filter ((/=) '+') s) in both read (i1, i2)

run :: String -> (String, String)
run s =
    let infos = map parse $ lines s
        positions = hull Map.empty infos
    in (show $ positions Map.! "SHOVEL", show $ length $ Map.keys positions)

refine :: Map String Position -> [Info] -> Map String Position
refine current infos = foldl update current infos
  where update :: Map String Position -> Info -> Map String Position
        update m i = case i of
                       At s p -> Map.insert s p m
                       From s v t -> if Map.member t m then Map.insert s (gridAdd v $ m Map.! t) m else m
                       Between s t r -> if (Map.member t m) && (Map.member r m) then Map.insert s (between (m Map.! t) (m Map.! r)) m else m

hull :: Map String Position -> [Info] -> Map String Position
hull current infos = 
  let rec = refine current infos
  in if (length rec) == (length current) then current else hull rec infos