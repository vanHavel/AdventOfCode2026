module Days.Day11 where

import Utils

import Data.List
import Data.Set (Set)
import qualified Data.Set as Set

data Instruction = Instruction Command (Maybe Condition) deriving (Eq, Show)
data Command = Add Integer | SubFrom Integer deriving (Eq, Show)
data Condition = Greater Integer| Less Integer deriving (Eq, Show)
type Range = (Integer, Integer)

size :: Range -> Integer
size (l, r) = r - l + 1

parse :: String -> Instruction
parse s = let ws = words s 
              cmd = case (ws !! 2) of 
                      "acc" -> Add (read $ ws !! 4)
                      num   -> SubFrom (read $ ws !! 2)
              cond = if length ws == 5 then Nothing
                     else case (ws !! 7) of
                       ">" -> Just $ Greater (read $ ws !! 8)
                       "<" -> Just $ Less (read $ ws !! 8)
          in Instruction cmd cond

step :: Instruction -> Integer -> Integer
step (Instruction cmd cond) acc = 
  let value = case cmd of 
        Add x -> acc + x
        SubFrom x -> x - acc
      execute = case cond of
        Nothing -> True
        Just (Greater x) -> acc > x
        Just (Less x) -> acc < x
  in if execute then value else acc
  
backStep :: Instruction -> Range -> Set Range
backStep (Instruction cmd cond) (l, r) = 
  case cond of 
    Nothing -> case cmd of
      Add x -> Set.singleton (l - x, r - x)
      SubFrom x -> Set.singleton (x - r, x - l)
    Just (Greater c) -> 
      let baseline = if l <= c then Set.singleton (l, min c r) else Set.empty 
      in case cmd of
        Add x -> if (r - x <= c) then baseline
                 else Set.union (Set.singleton (max (c + 1) (l - x), r - x)) baseline
        SubFrom x -> if (x - l <= c) then baseline
                     else Set.union (Set.singleton (max (c + 1) (x - r), x - l)) baseline
    Just (Less c) -> 
      let baseline = if r >= c then Set.singleton (max l c, r) else Set.empty
      in case cmd of
        Add x -> if (l - x >= c) then baseline
                 else Set.union (Set.singleton (l - x, min (c - 1) (r - x))) baseline
        SubFrom x -> if (x - r >= c) then baseline
                     else Set.union (Set.singleton (x - r, min (c - 1) (x - l))) baseline
                   
     
backSteps :: Instruction -> Set Range -> Set Range
backSteps i s = Set.fromList $ joinRanges $ sort $ Set.toList $ Set.foldr' Set.union Set.empty $ Set.map (backStep i) s

joinRanges :: [Range] -> [Range]
joinRanges [] = []
joinRanges [x] = [x]
joinRanges ((l1, r1):(l2, r2):xs) =
  if (r1 + 1) >= l2
    then joinRanges $ (l1, max r1 r2):xs
    else (l1, r1):(joinRanges $ (l2, r2):xs)

run :: String -> (String, String)
run s =
    let program = map parse $ lines s
        ans = foldl (flip step) 2026 program
        ans2 = sum $ map size $ Set.toList $ foldr backSteps (Set.singleton (2026, 2026)) program
    in (show ans, show ans2)
