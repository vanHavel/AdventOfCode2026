module Switcher(runDay) where
  
import Days.Day1 (run)

runDay :: Int -> String -> (String, String)
runDay 1 s = Days.Day1.run s
runDay d _ = error $ "Day " ++ show d ++ " not implemented yet"
