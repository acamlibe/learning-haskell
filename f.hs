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

reverse' :: [a] -> [a]
reverse' [] = []
reverse' (x:xs) = reverse' xs ++ [x]

reverse'' :: [a] -> [a]
reverse'' xs = aux xs []
    where
        aux [] ys = ys
        aux (x:xs) ys = aux xs (x : ys)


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