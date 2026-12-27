module Part1.Tasks where

import Control.Monad (guard)
import Data.Fixed (mod')
import Data.List (sort)
import Data.Maybe (fromMaybe)

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin = taylor 1

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos = taylor 0

taylor :: Integer -> Double -> Double
taylor offset x =
    let angle = x `mod'` (2 * pi)
        factorial n = product [1..n]
        term n = angle ^ n / fromInteger (factorial n)
    in sum [(-1) ^ k * term (2 * k + offset) | k <- [0..15]]

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD x 0 = abs x
myGCD x y = myGCD y (x `mod` y)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect day month year =
    let isLeapYear = year `mod` 4 == 0 && year `mod` 100 /= 0 || year `mod` 400 == 0
        daysInMonth 2 = if isLeapYear then 29 else 28
        daysInMonth m | elem m [4, 6, 9, 11] = 30
        daysInMonth _ = 31
    in month >= 1 && month <= 12 && day >= 1 && day <= daysInMonth month

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow _ 0 = 1
myPow x n = x * myPow x (n - 1)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n | n < 2 = False
isPrime n =
    let possibleDivisors = takeWhile (\d -> d * d <= n) [2..]
        divisors = filter (\d -> n `mod` d == 0) possibleDivisors
    in null divisors

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = 0
shapeArea points@(first : rest) =
    let term (x, y) (x', y') = x * y' - x' * y
        terms = zipWith term points (rest ++ [first])
    in 1 / 2 * abs (sum terms)

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c = fromMaybe (-1) $ do
    [a', b', c'] <- pure (sort [a, b, c])
    guard (a' > 0 && a' + b' > c')
    let cos = (a' * a' + b' * b' - c' * c') / (2 * a' * b')
    return $ if cos > 0 then
        1
    else if cos < 0 then
        0
    else
        2
