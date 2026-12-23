module Part1.Tasks where

-- import Util(notImplementedYet)

import Data.Fixed (mod')

myFact :: Integer -> Integer
myFact n | n == 0 = 1
         | n > 0 = n * myFact (n - 1)
         | otherwise = error "n must be >= 0"

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = let 
    x' = x `mod'` (2 * pi)
    helper acc 0 = x' + acc
    helper acc n = helper (acc + term) (n -1)
        where
            sign = (-1) ^ n
            k = 2 * n + 1
            num = x' ^ k
            den = fromIntegral (myFact k)
            term = sign * (num / den)
    in helper 0 15

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = let 
    x' = x `mod'` (2 * pi)
    helper acc 0 = 1 + acc
    helper acc n = helper (acc + term) (n -1)
        where
            sign = (-1) ^ n
            k = 2 * n
            num = x' ^ k
            den = fromIntegral (myFact k)
            term = sign * (num / den)
    in helper 0 15

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD 0 b = abs b
myGCD a b 
    | remainder  == 0 = abs b
    | otherwise = myGCD b remainder 
    where remainder  = abs a `mod` abs b


-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect d m y 
    | d < 1 || m < 1 || m > 12 || y < 0 = False
    | otherwise = d <= daysInMonth m y
    where
        isLeap :: Integer -> Bool
        isLeap y = (y `mod` 400 == 0) || ((y `mod` 4) == 0) && ((y `mod` 100) /= 0)

        daysInMonth :: Integer -> Integer -> Integer
        daysInMonth 2 y = if isLeap y then 29 else 28
        daysInMonth m _ 
            | m `elem` [4, 6, 9, 11] = 30
            | otherwise = 31


-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow _ 0 = 1
myPow a b
    | b < 0     = error "b must be >= 0"
    | even b    = myPow (a * a) (b `div` 2)
    | otherwise = a * myPow a (b - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n 
    | n <= 1    = False
    | n <= 3    = True
    | otherwise = not (isDivided 2)
    where
        isDivided :: Integer -> Bool
        isDivided divider
            | n < divider ^ 2   = False
            | n `mod` divider == 0 = True
            | otherwise = isDivided (divider + 1)
        


type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0.0 
shapeArea [_] = 0.0 
shapeArea [_,_] = 0.0 
shapeArea points@(p:ps) = 0.5 * abs (sum crossed)
    where 
        shifted =  ps ++ [p]

        cross :: Point2D -> Point2D -> Double
        cross (x1, y1) (x2, y2) = x1*y2 - y1*x2

        zipped = zip points shifted
        crossed = [ cross p1 p2 | (p1, p2) <- zipped ]

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c 
    | a <= 0 || b <= 0 || c <= 0 = (-1)
    | a >= b && a > c = triangleKind c b a
    | b >= a && b > c = triangleKind a c b
    | a + b <= c = (-1)
    | c2 > a2 + b2 = 0
    | c2 < a2 + b2 = 1 
    | otherwise = 2
    where 
        c2 = c ^ 2
        b2 = b ^ 2
        a2 = a ^ 2