module Part1.Tasks where

import Util(notImplementedYet)
import Data.List (sort)

-- ayfi: Интересно, почему он не built-in
factorial :: Integer -> Integer
factorial 0 = 1
factorial n = n * factorial (n - 1)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin x = go 0 0 where 
    go n result
        | abs step < 1e-12 = result + step -- MagicNumber: accuracy threshold 
        | otherwise        = go (n+1) (result+step)
        where step = (-1)^n * x'^(2*n + 1) / fromIntegral (factorial (2*n + 1)) 
              x'   = x - 2 * pi * fromIntegral (round (x / (2*pi) ) )

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos x = go 0 0 where 
    go n result
        | abs step < 1e-12 = result + step -- MagicNumber: accuracy threshold 
        | otherwise        = go (n+1) (result+step)
        where step = (-1)^n * x'^(2*n) / fromIntegral (factorial (2*n)) 
              x'   = x - 2 * pi * fromIntegral (round (x / (2*pi) ) )

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b (mod a b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year = validDay where
    leapYear = year `mod` 400 == 0 || (year `mod` 4 == 0 && year `mod` 100 /= 0) 
    validDay 
        | month == 2 = if leapYear then elem day [1..29] else elem day [1..28]
        | elem month [4,6,9,11]        = elem day [1..30]
        | elem month [1,3,5,7,8,10,12] = elem day [1..31]
        | otherwise = False

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow x power = go 1 power where
    go result 0 = result -- Termination
    go result iteration = go (result*x) (iteration-1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime x = x >= 2 && go 2 where
    go candidate
        | candidate == x       = True 
        | mod x candidate == 0 = False
        | otherwise            = go (candidate + 1)

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea points = go 0 (points ++ [head points]) where
    go result [_] = abs result / 2
    go result (a:b:rest) = go (result + x1*y2 - x2*y1) (b:rest) where
        (x1, y1) = a
        (x2, y2) = b

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind x y z
    | a + b <= c      = -1
    | a^2 + b^2 < c^2 = 0
    | a^2 + b^2 > c^2 = 1
    | otherwise       = 2
    where [a,b,c] = sort [x,y,z]
