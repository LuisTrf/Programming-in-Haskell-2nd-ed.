import Data.List (find)
import Data.Char (ord, chr, isLower, isUpper)

sum100squares :: Int
sum100squares = sum [x^2 | x <- [1..100]]

grid :: Int -> Int -> [(Int,Int)]
grid m n = [(x, y) | x <- [0..m], y <- [0..n]]

square :: Int -> [(Int,Int)]
square n = [(x,y) | (x,y) <- grid n n, x /= y]

replicate' :: Int -> a -> [a]
replicate' n x = [x | _ <- [1..n]]

pyths :: Int -> [(Int,Int,Int)]
pyths n = [(x,y,z) | x <- [1..n], y <- [1..n], z <- [1..n], x^2 + y^2 == z^2]

{-
Ultimate element in factors n is n itself; init $ factors n returns factors 
of n excluding n.
-}
perfect :: Int -> [Int]
perfect n = [x | x <- [1..n], (sum $ init $ factors x) == x]
    where
        factors :: Int -> [Int]
        factors n = [x | x <- [1..n], n `mod` x == 0]

oneGenCompr = concat [[(x,y) | y <- [3,4]] | x <- [1,2]]

positions :: Eq a => a -> [a] -> [Int]
positions x xs = [i | (x',i) <- zip xs [0..], x == x']

positions' :: Eq a => a -> [a] -> [Int]
positions' x xs = go (zip [0..] xs)
    where
        go ys = case find ((==x).snd) ys of
            Nothing -> []
            Just (i, _) -> i : go (dropWhile ((/=x).snd) (tail ys))

scalarproduct :: [Int] -> [Int] -> Int
scalarproduct xs ys
    | length xs == length ys = sum [x*y | (x,y) <- zip xs ys]
    | otherwise = error"`scalarproduct` requires equal-lengthed lists."

{-
'a'-'z' encoded via 0-25
'A'-'Z' encoded via 26-51
-}
let2int :: Char -> Int
let2int c 
    | isLower c = ord c - ord 'a'
    | isUpper c = ord c - ord 'A' + upoffset
    | otherwise = error"`let2int` works on lowercases/uppercases."
    where
        upoffset = (ord 'z' - ord 'a' + 1)

int2llet :: Int -> Char
int2llet n = chr (ord 'a' + n)

int2ulet :: Int -> Char
int2ulet n = chr (ord 'A' + n - upoffset)
    where 
        upoffset = (ord 'z' - ord 'a' + 1)

shift :: Int -> Char -> Char
shift n c 
    | isLower c = int2llet ((let2int c + n) `mod` 26)
    | isUpper c = int2ulet (((let2int c + n) `mod` 26) + upoffset)
    | otherwise = c
    where
        upoffset = (ord 'z' - ord 'a' + 1)

encode :: Int -> String -> String
encode n xs = [shift n x | x <- xs]