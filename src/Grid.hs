module Grid where 

import Data.Array
import Data.Function

type Position = (Int, Int)
data Direction = R | U | L | D deriving (Eq, Ord, Show, Read, Enum, Bounded)

allDirs :: [Direction]
allDirs = [minBound..maxBound]

move :: Position -> Direction -> Position 
move (py, px) U = (py - 1, px)
move (py, px) D = (py + 1, px)
move (py, px) L = (py, px - 1)
move (py, px) R = (py, px + 1)

gridAdd :: Position -> (Int, Int) -> Position
gridAdd (p1, p2) (v1, v2) = (p1 + v1, p2 + v2)

gridSub :: Position -> (Int, Int) -> Position
gridSub pos (v1, v2) = gridAdd pos (-v1, -v2)

turnLeft :: Direction -> Direction 
turnLeft U = L; turnLeft L = D; turnLeft D = R; turnLeft R = U 
turnRight :: Direction -> Direction 
turnRight = turnLeft . turnLeft . turnLeft
inverse :: Direction -> Direction
inverse = turnLeft . turnLeft

inBounds :: ((Int, Int), (Int, Int)) -> (Int, Int) -> Bool 
inBounds ((ly, lx), (uy, ux)) (y, x) = lx <= x && x <= ux && ly <= y && y <= uy

posWhere :: (Ix i) => (e -> Bool) -> Array i e -> [i]
posWhere f = map fst . filter (f . snd) . assocs

manhattan :: Position -> Position -> Int 
manhattan (y1, x1) (y2, x2) = abs (y1 - y2) + abs (x1 - x2)

parseGrid :: [[a]] -> Array Position a
parseGrid xs = 
  let n = length xs
      m = length (head xs)
  in listArray ((0, 0), (n-1, m-1)) (concat xs)

neighbors :: Position -> [Position]
neighbors p = [move p dir | dir <- allDirs]

width :: Array Position a -> Int
width grid = 
  let ((miny, minx), (maxy, maxx)) = bounds grid in (maxx - minx + 1)
