module Switcher(runDay) where
  
import Days.Day1 (run)
import Days.Day2 (run)
import Days.Day3 (run)
import Days.Day4 (run)
import Days.Day5 (run)
import Days.Day6 (run)
import Days.Day7 (run)
import Days.Day8 (run)
import Days.Day9 (run)
import Days.Day10 (run)
import Days.Day11 (run)
import Days.Day12 (run)

runDay :: Int -> String -> (String, String)
runDay 1 s = Days.Day1.run s
runDay 2 s = Days.Day2.run s
runDay 3 s = Days.Day3.run s
runDay 4 s = Days.Day4.run s
runDay 5 s = Days.Day5.run s
runDay 6 s = Days.Day6.run s
runDay 7 s = Days.Day7.run s
runDay 8 s = Days.Day8.run s
runDay 9 s = Days.Day9.run s
runDay 10 s = Days.Day10.run s
runDay 11 s = Days.Day11.run s
runDay 12 s = Days.Day12.run s
runDay d _ = error $ "Day " ++ show d ++ " not implemented yet"
