module Utils where 

isBackSpace :: Char -> Bool
isBackSpace = (== '\DEL') 

dropLast :: [a] -> [a]
dropLast a = take (length a - 1) a

