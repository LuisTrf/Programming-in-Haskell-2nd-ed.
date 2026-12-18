import Control.Monad (sequence, sequence_)
import Data.Char (digitToInt)

putStr' :: String -> IO ()
putStr' [] = return ()
putStr' (x:xs) = do
    putChar x
    putStr' xs

putStr'' :: String -> IO ()
putStr'' xs = sequence_ [putChar x | x <- xs]

{-
Skip some...
-}

getCharLn :: IO Char
getCharLn = do
    x <- getChar
    putChar '\n'
    return x

addGetCharLns :: Int -> IO Int
addGetCharLns cnt = addGetCharLnsAux cnt []
    where
        addGetCharLnsAux :: Int -> [Int] -> IO Int
        addGetCharLnsAux 0 xs = return (sum xs)
        addGetCharLnsAux cnt' xs = do
            x <- getCharLn 
            addGetCharLnsAux (cnt'-1) ((digitToInt x):xs)

adder :: IO ()
adder = do 
    putStr "How many numbers? "
    cnt <- getCharLn
    sm <- addGetCharLns (digitToInt cnt)
    putStrLn ("The total is " ++ show sm)
    return ()

adderAux :: Int -> IO Int
adderAux cnt = do
    cs <- sequence [getCharLn | _ <- [1..cnt]]
    return (sum $ map digitToInt cs)

adder' :: IO ()
adder' = do
    putStr "How many numbers? "
    cnt <- getCharLn
    i <- adderAux (digitToInt cnt)
    putStrLn ("The total is " ++ show i)
    return ()

getLine' :: IO String
getLine' = do 
    x <- getChar
    if x == '\n' then
        return []
    else
        do 
            xs <- getLine'
            return (x:xs)


{-
This just visually works.
-}
readLine :: IO String
readLine = do
    x <- getChar
    if x == '\n' then
        return []
    else
        do
            xs <- readLine
            if x == '\DEL' then
                return ('\b':' ':'\b':xs)
            else
                return (x:xs)

readLine' :: IO ()
readLine' = do
    s <- readLine
    putStrLn s