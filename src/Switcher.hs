module Switcher(runDay) where
  
import Days.Day1 (run)
import Days.Day2 (run)
import Days.Day3 (run)

runDay :: Int -> String -> (String, String)
runDay 1 s = Days.Day1.run s
runDay 2 s = Days.Day2.run s
runDay 3 s = Days.Day3.run s
runDay d _ = error $ "Day " ++ show d ++ " not implemented yet"
