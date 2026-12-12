import Data.Char (chr, ord)
type Bit = Int

lscompr :: (a -> b) -> (a -> Bool) -> [a] -> [b]
lscompr f p xs = [f x | x <- xs, p x]

lscompr' :: (a -> b) -> (a -> Bool) -> [a] -> [b]
lscompr' f p = map f . filter p

all' :: (a -> Bool) -> [a] -> Bool
all' p = and . map p

any' :: (a -> Bool) -> [a] -> Bool
any' p = or . map p

takeWhile' :: (a -> Bool) -> [a] -> [a]
takeWhile' _ [] = []
takeWhile' p (x:xs)
    | p x = x : takeWhile' p xs
    | otherwise = []

dropWhile' :: (a -> Bool) -> [a] -> [a]
dropWhile' _ [] = []
dropWhile' p (x:xs)
    | p x = dropWhile p xs
    | otherwise = x:xs

map' :: (a -> b) -> [a] -> [b]
map' f = foldr ((:) . f) []

filter' :: (a -> Bool) -> [a] -> [a]
filter' p = foldr (\x xs -> if p x then x:xs else xs) []

dec2int :: [Int] -> Int
dec2int = foldl ((+).(*10)) 0

curry' :: ((a, b) -> c) -> a -> b -> c
curry' f = (\x -> (\y -> f (x,y)))

uncurry' :: (a -> b -> c) -> ((a, b) -> c)
uncurry' f = (\(x,y) -> f x y)

unfold :: (t -> Bool) -> (t -> a) -> (t -> t) -> t -> [a]
unfold p h t x 
    | p x = []
    | otherwise = h x : unfold p h t (t x)

chop8' :: [Bit] -> [[Bit]]
chop8' = unfold (null) (take 8) (drop 8)

map'' :: (a -> b) -> [a] -> [b]
map'' f = unfold (null) (f . head) (tail)

iterate'' :: (a -> a) -> a -> [a]
iterate'' f = unfold (\_ -> False) (id) (f)



bin2int :: [Bit] -> Int
bin2int bits = sum [w*b | (w,b) <- zip weights bits]
    where weights = iterate (*2) 1

int2bin :: Int -> [Bit]
int2bin 0 = []
int2bin n = n `mod` 2 : int2bin (n `div` 2)

make8 :: [Bit] -> [Bit]
make8 bits = take 8 (bits ++ repeat 0)

encode :: String -> [Bit]
encode = concat . map (make8 . int2bin . ord)

chop8 :: [Bit] -> [[Bit]]
chop8 [] = []
chop8 bits = take 8 bits : chop8 (drop 8 bits)

decode :: [Bit] -> String
decode = map (chr . bin2int) . chop8

transmit :: String -> String
transmit = decode . channel . encode

channel :: [Bit] -> [Bit]
channel = id


make8WParity :: [Bit] -> [Bit]
make8WParity bits = bits' ++ [p]
    where 
        bits' = take 8 (bits ++ repeat 0)
        p = if sum bits' `mod` 2 == 1 then 1 else 0

encodeWParity :: String -> [Bit]
encodeWParity = concat . map (make8WParity . int2bin . ord)

chop8WParity :: [Bit] -> [[Bit]]
chop8WParity [] = []
chop8WParity bits 
    | (sum bs `mod` 2) == p = bs : chop8WParity (drop 9 bits)
    | otherwise = error"`chop8WParity` parity error."
    where
        bits' = take 9 bits
        bs = init bits'
        p = last bits'

decodeWParity :: [Bit] -> String
decodeWParity = map (chr . bin2int) . chop8WParity

transmitWParity :: String -> String
transmitWParity = decodeWParity . channel' . encodeWParity

channel' :: [Bit] -> [Bit]
channel' = tail



altMap :: (a -> b) -> (a -> b) -> [a] -> [b]
altMap f g = map (\(i,x) -> if i `mod` 2 == 0 then f x else g x) . zip [0..]


luhnDouble :: Int -> Int
luhnDouble x 
    | (double x) > 9 = (double x) - 9
    | otherwise = double x
    where
        double = (\x -> x*2)

luhn :: [Int] -> Bool
luhn xs = (sum $ altMap (luhnDouble) (id) xs) `mod` 10 == 0


