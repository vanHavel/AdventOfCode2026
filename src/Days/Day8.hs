module Days.Day8 where

import Utils

import qualified Data.Text as T

step :: Int -> T.Text -> T.Text
step i t = t <> (T.reverse $ T.take i $ T.drop (i - 1) t)

steps :: Int -> T.Text -> T.Text
steps n s = foldl (flip step) s [1..n]

indices :: String -> Int -> (Int, Int)
indices seed iter = let m = (length seed) + (((iter + 1) * iter) `div` 2) in (m - iter + 1, m)

run :: String -> (String, String)
run s =
    let ls = lines s
        seed = (words (ls !! 0)) !! 1
        start = read $ (words (ls !! 1)) !! 2
        len = read $ (words (ls !! 2)) !! 2
        longer = steps 8000 $ T.pack seed
        pw1 = T.take len $ T.drop (start - 1) longer
        bigStart = start + 100000000000000
        (iteration, first, lst) = head $ [(i, f, l) | i <- [1..], let (f, l) = indices seed i, l >= bigStart]
        segment = T.reverse $ T.take iteration $ T.drop (iteration - 1) longer
        offset = bigStart - first
        pw2 = T.take len $ T.drop offset segment
    in both show (pw1, pw2)

