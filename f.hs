{-# OPTIONS_GHC -Wno-unrecognised-pragmas #-}
{-# HLINT ignore "Use foldr" #-}

collatz :: Integer -> Maybe Integer
collatz n
    | n <= 0    = Nothing
    | otherwise = collatzHelper n 0
    where
        collatzHelper n acc
            | n == 1    = Just acc
            | even n    = collatzHelper (n `div` 2) (acc+1)
            | otherwise = collatzHelper (3*n + 1) (acc+1)

sumMultiplesN :: (Integral a) => [a] -> a -> a
sumMultiplesN [] _ = 0
sumMultiplesN xs 0 = 0
sumMultiplesN xs n = sum (filter (\i -> any (\x -> i `mod` x == 0) xs) [1..n-1])

fibs = 0 : 1 : zipWith (+) fibs (tail fibs)

toDigits :: Integer -> [Integer]
toDigits n
    | n <= 0    = []
    | otherwise = toDigits d ++ [r]
    where
        d = n `div` 10
        r = n `mod` 10

doubleEveryOther :: [Integer] -> [Integer]
doubleEveryOther = reverse . doubleEveryOtherLeft . reverse
    where
        doubleEveryOtherLeft [] = []
        doubleEveryOtherLeft [x] = [x]
        doubleEveryOtherLeft (x:y:xs) = x : (2 * y) : doubleEveryOtherLeft xs

sumDigits :: [Integer] -> Integer
sumDigits xs = aux xs 0
    where
        aux [] acc     = acc
        aux (x:xs) acc = aux xs (sum (toDigits x) + acc)

validate :: Integer -> Bool
validate = (==0) . (`mod` 10) . sumDigits . doubleEveryOther . toDigits

last' :: [a] -> a
last' [x] = x
last' (_:xs) = last' xs

secondLast :: [a] -> a
secondLast (x:[_]) = x
secondLast (_:xs) = secondLast xs

elementAt :: [a] -> Integer -> a
elementAt [] _ = error "index does not exist"
elementAt (x:_) 0 = x
elementAt (_:xs) i = elementAt xs (i-1)

length' :: [a] -> Integer
length' [] = 0
length' (_:xs) = 1 + length' xs

length'' :: [a] -> Integer
length'' xs = aux xs 0
    where
        aux [] acc = acc
        aux (_:xs) acc = aux xs (acc+1)

length''' :: [a] -> Integer
length''' = foldr (\_ n -> n+1) 0

reverse' :: [a] -> [a]
reverse' [] = []
reverse' (x:xs) = reverse' xs ++ [x]

reverse'' :: [a] -> [a]
reverse'' xs = aux xs []
    where
        aux [] ys = ys
        aux (x:xs) ys = aux xs (x : ys)

reverse''' :: [a] -> [a]
reverse''' = foldr (\x xs -> xs ++ [x]) []

isPalindrome :: (Eq a) => [a] -> Bool
isPalindrome xs = xs == reverse'' xs

flatten' :: [[a]] -> [a]
flatten' [] = []
flatten' (x:xs) = x ++ flatten' xs

compress :: (Eq a) => [a] -> [a]
compress xs = aux xs []
    where
        aux (x:xs) ys
            | null xs     = ys
            | x `elem` ys = aux xs ys
            | otherwise   = aux xs (ys ++ [x])

compressCons :: (Eq a) => [a] -> [a]
compressCons xs = aux xs []
    where
        aux (x:y:xs) ys
            | null xs   = ys
            | x == y    = aux xs ys
            | otherwise = aux xs (ys ++ [x])

countWords :: String -> Int
countWords = length . words

and' :: [Bool] -> Bool
and' [] = True
and' (x:xs)
    | x         = and' xs
    | otherwise = False

or' :: [Bool] -> Bool
or' [] = False
or' (True:_) = True
or' (_:xs) = or' xs


replicate' :: Int -> a -> [a]
replicate' 0 _ = []
replicate' n x = x : replicate' (n-1) x

insert' :: Int -> [Int] -> [Int]
insert' y [] = [y]
insert' y (x:xs)
    | y > x     = x : insert' y xs
    | otherwise = y : x : xs

isort :: [Int] -> [Int]
isort [] = []
isort (x:xs) = insert' x (isort xs)

merge' :: [Int] -> [Int] -> [Int]
merge' xs [] = xs
merge' [] ys = ys
merge' (x:xs) (y:ys)
    | x <= y    = x : merge' xs (y:ys)
    | otherwise = y : merge' (x:xs) ys

halves :: [Int] -> ([Int],[Int])
halves xs = (ys, zs)
    where
        ys = take l xs
        zs = drop l xs
        l = length xs `div` 2

msort :: [Int] -> [Int]
msort [] = []
msort [x] = [x]
msort xs = merge' (msort ys) (msort zs)
    where
        (ys, zs) = halves xs

sum' :: [Int] -> Int
sum' []     = 0
sum' (x:xs) = x + sum' xs

drop' :: Int -> [a] -> [a]
drop' 0 xs     = xs
drop' _ []     = []
drop' n (_:xs) = drop' (n-1) xs

init' :: [a] -> [a]
init' []     = error "empty list"
init' [_]    = []
init' (x:xs) = x : init' xs

type Pos = (Int,Int)
type Trans = Pos -> Pos

origin :: Pos
origin = (0,0)

left :: Pos -> Pos
left (x,y) = (x-1,y)

type Pair a = (a,a)
mult :: Pair Int -> Int
mult (m,n) = m*n

copy :: a -> Pair a
copy x = (x,x)

data Answer = Yes | No | Unknown
answers :: [Answer]
answers = [Yes,No,Unknown]

flip :: Answer -> Answer
flip Yes     = No
flip No      = Yes
flip Unknown = Unknown

data Shape = Circle Float
            | Rect Float Float

area :: Shape -> Float
area (Circle r) = pi * r^2
area (Rect x y) = x*y

data Maybe' a = Nothing' | Just' a

safediv :: Int -> Int -> Maybe' Int
safediv _ 0 = Nothing'
safediv m n = Just' (m `div` n)

safehead :: [a] -> Maybe' a
safehead [] = Nothing'
safehead xs = Just' (head xs)

data Nat = Zero | Succ Nat
nat2int :: Nat -> Int
nat2int Zero     = 0
nat2int (Succ n) = 1 + nat2int n

int2nat :: Int -> Nat
int2nat 0 = Zero
int2nat n = Succ (int2nat (n-1))