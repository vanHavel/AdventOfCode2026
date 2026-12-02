module Days.Day2 where 

import Utils

dist :: Char -> String -> Int
dist c (x:xs) = succ $ dist' c xs
dist' c (x:xs) | c == x = 0
               | otherwise = succ $ dist' c xs
              
process :: [Char] -> String -> Int
process [] _ = 0
process (c:cs) path = d + process cs (drop d path)
  where d = dist c path

run :: String -> (String, String)
run s = 
    let path = cycle "roygbv"
        res1 = process s path
        l = length s
        res2 = 6 * l - 5
    in both show (res1, res2)