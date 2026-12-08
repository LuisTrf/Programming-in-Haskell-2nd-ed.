last' :: [a] -> a
last' [] = error"`last` must be applied to non-empty list."
last' [x] = x
last' (_:xs) = last' xs

last'' :: [a] -> a
last'' xs = xs !! (length xs - 1)

last''' :: [a] -> a
last''' xs = head (reverse xs)

last'''' :: [a] -> a
last'''' xs = head (drop (length xs - 1) xs)