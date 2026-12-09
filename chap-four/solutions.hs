halve :: [a] -> ([a],[a])
halve xs
    | length xs `mod` 2 == 0 = (take half xs, drop half xs)
    | otherwise = error"`halve` works on even-lengthed lists."
    where
        half = (length xs `div` 2)

third :: [a] -> a
third = head . tail . tail

third' :: [a] -> a
third' xs = xs !! 2

third'' :: [a] -> a
third'' (_:_:x:_) = x

safetail :: [a] -> [a]
safetail xs = if null xs then [] else tail xs

safetail' :: [a] -> [a]
safetail' xs
    | null xs = []
    | otherwise = tail xs

safetail'' :: [a] -> [a]
safetail'' [] = []
safetail'' (_:xs) = xs

(||*) :: Bool -> Bool -> Bool
True ||* True = True
True ||* False = True
False ||* True = True
False ||* False = False

(||**) :: Bool -> Bool -> Bool
False ||** False = False
_ ||** _ = True

(||***) :: Bool -> Bool -> Bool
False ||*** b = b
True ||*** _ = True

(||****) :: Bool -> Bool -> Bool
b ||**** c
    | b == c = b
    | otherwise = True

(&&*) :: Bool -> Bool -> Bool
b &&* c = if b then (if c then True else False) else False

(&&**) :: Bool -> Bool -> Bool
b &&** c = if b then c else False

mult :: Int -> (Int -> (Int -> Int))
mult = (\x -> (\y -> (\z -> x*y*z)))

luhnDouble :: Int -> Int
luhnDouble x 
    | (double x) > 9 = (double x) - 9
    | otherwise = double x
    where
        double = (\x -> x*2)

luhn :: Int -> Int -> Int -> Int -> Bool
luhn a b c d
    | ((luhnDouble a) + b + (luhnDouble c) + d ) `mod` 10 == 0 = True
    | otherwise = False