module Days.Day5 where 

import Utils
import Numeric
import qualified Data.Set as Set

data Instruction = Append Char | Mul Int | Div Int | Replace Char Char | Oct | Backspace

instructions :: [Instruction] = [Mul 9, Oct, Replace '1' '9', Backspace, Div 2, Append '9', Replace '0' '6', Append '4', Mul 5]

exec :: Instruction -> Int -> Int
exec op a = case op of
  Append c -> read $ (show a) ++ [c]
  Mul i -> a * i 
  Div i -> a `div` i
  Replace c d -> read $ map (\e -> if e == c then d else e) $ show a
  Oct -> read $ showOct a ""
  Backspace -> if a < 10 then 0 else read $ init $ show a
  
exec' :: Instruction -> Int -> Int
exec' op a = 
  let t = exec op a 
  in if t >= 10000 then a else t
  
expand :: Set.Set Int -> Set.Set Int
expand vals = Set.fromList [exec' op a | op <- instructions, a <- Set.toList vals]

hull :: Set.Set Int -> Set.Set Int
hull vals = 
  let t = expand vals
  in if (length t) > (length vals) then hull t else vals

run :: String -> (String, String)
run s = 
    let vals = [exec op1 . exec op2 . exec op3 $ 0 | op1 <- instructions, op2 <- instructions, op3 <- instructions]
        hullVals = hull $ Set.fromList [0]
    in both show (sum $ uniq vals, sum $ hullVals)