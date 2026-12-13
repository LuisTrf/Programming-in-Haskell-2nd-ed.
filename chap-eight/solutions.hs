data Nat = Zero | Succ Nat
data Tree a = Leaf a | Node (Tree a) a (Tree a)

add :: Nat -> Nat -> Nat
add Zero n = n
add (Succ m) n = Succ (add m n)

mult :: Nat -> Nat -> Nat
mult Zero n = Zero
mult (Succ m) n = add (mult m n) n

occurs :: Ord a => a -> Tree a -> Bool
occurs x (Leaf y) = x == y
occurs x (Node l y r) = case compare x y of
                            LT -> occurs x l
                            EQ -> True
                            GT -> occurs x r


data Tree' a = Leaf' a | Node' (Tree' a) (Tree' a)

leaves :: Tree' a -> Int
leaves (Leaf' _) = 1
leaves (Node' l r) = leaves l + leaves r

balanced :: Tree' a -> Bool
balanced (Leaf' _) = True
balanced (Node' l r) = abs (leaves l - leaves r) <= 1
                       && balanced l && balanced r

halve :: [a] -> ([a],[a])
halve [] = ([],[])
halve [x] = ([],[x])
halve xs = (take (len `div` 2) xs, drop (len `div` 2) xs)
    where
        len = length xs

balance :: [a] -> Tree' a
balance [x] = Leaf' x
balance xs = Node' (balance l) (balance r)
    where
        (l, r) = halve xs

data Expr = Val Int | Add Expr Expr
    deriving (Show, Read)

folde :: (Int -> a) -> (a -> a -> a) -> Expr -> a
folde f _ (Val i) = f i
folde f g (Add ea eb) = g (folde f g ea) (folde f g eb)

eval :: Expr -> Int
eval = folde id (+)

size :: Expr -> Int
size = folde (\_ -> 1) (+)

data Maybe' a = Nothing' | Just' a

instance Eq a => Eq (Maybe' a) where
    (==) :: Eq a => Maybe' a -> Maybe' a -> Bool
    (==) (Just' a) (Just' b) = a == b
    (==) _ _ = False

{-
instance Eq a => Eq [a] where
    (==) :: Eq a => [a] -> [a] -> Bool
    (==) [] [] = True
    (==) (x:xs) (y:ys) = x == y && (xs == ys)
    (==) _ _ = False
-}



data Prop = Const Bool
          | Var Char
          | Not Prop
          | And Prop Prop
          | Or Prop Prop
          | Imply Prop Prop
          | Eqv Prop Prop

type Assoc k v = [(k,v)]
type Subst = Assoc Char Bool

find :: Eq k => k -> Assoc k v -> v
find k t = head [v | (k',v) <- t, k'==k]

eval' :: Subst -> Prop -> Bool
eval' _ (Const b) = b
eval' s (Var x) = find x s
eval' s (Not p) = not (eval' s p)
eval' s (And p q) = eval' s p && eval' s q
eval' s (Or p q) = eval' s p || eval' s q
eval' s (Imply p q) = eval' s p <= eval' s q
eval' s (Eqv p q) = eval' s p == eval' s q

vars :: Prop -> [Char]
vars (Const _) = []
vars (Var x) = [x]
vars (Not p) = vars p
vars (And p q) = vars p ++ vars q
vars (Or p q) = vars p ++ vars q
vars (Imply p q) = vars p ++ vars q
vars (Eqv p q) = vars p ++ vars q



data Expr' = Val' Int | Add' Expr' Expr' | Mul Expr' Expr'
    deriving (Show, Read)

data Op = EVALADD Expr' | EVALMUL Expr' | ADD Int | MUL Int
type Cont = [Op]

eval'' :: Expr' -> Cont -> Int
eval'' (Val' n) c = exec c n 
eval'' (Add' x y) c = eval'' x (EVALADD y : c)
eval'' (Mul x y) c = eval'' x (EVALMUL y : c)

exec :: Cont -> Int -> Int
exec [] n = n
exec (EVALADD y : c) n = eval'' y (ADD n : c)
exec (EVALMUL y : c) n = eval'' y (MUL n : c)
exec (ADD n : c) m = exec c (n+m)
exec (MUL n : c) m = exec c (n*m)

value :: Expr' -> Int
value e = eval'' e []