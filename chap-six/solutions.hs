fac :: Int -> Int
fac 0 = 1
fac n
    | n > 0 = n * fac (n-1)
    | otherwise = error"`fac` requires nonnegative arguments."

sumdown :: Int -> Int
sumdown 0 = 0
sumdown n = n + sumdown (n-1)

(^*) :: Int -> Int -> Int
n ^* 0 = 1
n ^* m = n * (n ^* (m-1))

euclid :: Int -> Int -> Int
euclid n m
    | n == m = n
    | n < m = euclid n (m-n)
    | n > m = euclid (n-m) m

and' :: [Bool] -> Bool
and' [] = True
and' (b:bs) = b && and' bs

concat' :: [[a]] -> [a]
concat' [] = []
concat' (xs:xss) = xs ++ concat' xss

replicate' :: Int -> a -> [a]
replicate' 0 _ = []
replicate' n x = x : replicate' (n-1) x

(!!*) :: [a] -> Int -> a
[] !!* _ = error"Index out of bounds."
(x:xs) !!* 0 = x
(_:xs) !!* n = xs !!* (n-1)

elem' :: Eq a => a -> [a] -> Bool
elem' _ [] = False
elem' x (x':xs)
    | x==x' = True
    | otherwise = elem' x xs

merge :: Ord a => [a] -> [a] -> [a]
merge [] [] = []
merge [] ys = ys
merge xs [] = xs
merge [x] [y]
    | x > y = [y,x]
    | otherwise = [x,y]
merge [x] (y:ys)
    | x > y = y : merge [x] ys
    | otherwise = x : y : ys
merge (x:xs) [y] = merge [y] (x:xs)
merge (x:xs) ys = merge [x] (merge xs ys)

halve :: [a] -> ([a],[a])
halve [] = ([],[])
halve [x] = ([],[x])
halve xs = (take (len `div` 2) xs, drop (len `div` 2) xs)
    where
        len = length xs

msort :: Ord a => [a] -> [a]
msort [] = []
msort [x] = [x]
msort xs = merge (msort ys) (msort zs)
    where
        (ys, zs) = halve xs

sum' :: Num a => [a] -> a
sum' = foldl (+) 0

take' :: Int -> [a] -> [a]
take' 0 xs = xs
take' _ [] = []
take' n (x:xs) = x : take (n-1) xs

last' :: [a] -> a
last' [] = error"`last'` requires nonempty list."
last' (x:[]) = x
last' (_:xs) = last' xs