init' :: [a] -> [a]
init' [x] = []
init' (x:xs) = x : init' xs

init'' :: [a] -> [a]
init'' = reverse . tail . reverse

init''' :: [a] -> [a]
init''' xs = take (length xs - 1) xs
