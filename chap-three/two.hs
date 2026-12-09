bools :: [Bool]
bools = [True, False]

nums :: [[Int]]
nums = [[1,5,8], [2,7]]

add :: Int -> Int -> Int -> Int
add x y z = x+y+z

copy :: a -> (a,a)
copy x = (x,x)

apply :: (a -> b) -> a -> b
apply f a = f a