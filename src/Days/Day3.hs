module Days.Day3 where 

import Utils
import Grid

import Data.Array
import Data.List.Split

run :: String -> (String, String)
run s = 
    let arr = parseGrid $ splitOn "\n" s
        res1 = length [ 1 | (py, px) <- indices arr, arr ! (py, px) == '#', -- point p
                            (qy, qx) <- indices arr, arr ! (qy, qx) == '#', -- point q
                            py < qy, px < qx, py - qy == px - qx, -- it is a square
                            arr ! (py, qx) == '#', arr ! (qy, px) == '#'] -- other corners are #
        res2 = length [ 1 | (py, px) <- indices arr, arr ! (py, px) == '#', -- point p
                            (qy, qx) <- indices arr, arr ! (qy, qx) == '#', -- point q
                            py < qy, px < qx, let dy = qy - py, let dx = qx - px,-- q is bottom right of p
                            let (ry, rx) = (qy+dx, qx-dy), let (sy, sx) = (py+dx, px-dy), -- r, s are other corners
                            inBounds (bounds arr) (ry, rx), inBounds (bounds arr) (sy, sx), -- bounds check
                            arr ! (ry, rx) == '#', arr ! (sy, sx) == '#'] -- other corners are #
    in both show (res1, res1 + res2)