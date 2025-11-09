{-# LANGUAGE TupleSections #-}
module Part1.Tasks where

import Data.Fixed (mod')

nTerms :: Int
nTerms = 16 :: Int

nextTerm :: Double -> (Int, Double) -> (Int, Double)
nextTerm x2 (i, t) = (i+2, negate $ t * x2 / fromIntegral (i * (i + 1)))

myTrig :: (Double -> (Int, Double)) -> Double -> Double
myTrig mkFirst x = let x' = mod' x (2*pi) in sum $ take nTerms $ snd <$> iterate (nextTerm $ x' * x') (mkFirst x')

-- синус числа (формула Тейлора)
mySin :: Double -> Double
mySin = myTrig (2,)

-- косинус числа (формула Тейлора)
myCos :: Double -> Double
myCos = myTrig $ const (1, 1)

-- наибольший общий делитель двух чисел
myGCD :: Integer -> Integer -> Integer
myGCD a 0 = abs a
myGCD a b = myGCD b (a `mod` b)

-- является ли дата корректной с учётом количества дней в месяце и
-- вискокосных годов?
isDateCorrect :: Integer -> Integer -> Integer -> Bool
isDateCorrect 29 2 y = y `mod` 400 == 0 || y `mod` 4 == 0 && y `mod` 100 /= 0
isDateCorrect d 1 _ = 1 <= d && d <= 31
isDateCorrect d 2 _ = 1 <= d && d <= 28
isDateCorrect d 3 _ = 1 <= d && d <= 31
isDateCorrect d 4 _ = 1 <= d && d <= 30
isDateCorrect d 5 _ = 1 <= d && d <= 31
isDateCorrect d 6 _ = 1 <= d && d <= 30
isDateCorrect d 7 _ = 1 <= d && d <= 31
isDateCorrect d 8 _ = 1 <= d && d <= 31
isDateCorrect d 9 _ = 1 <= d && d <= 30
isDateCorrect d 10 _ = 1 <= d && d <= 31
isDateCorrect d 11 _ = 1 <= d && d <= 30
isDateCorrect d 12 _ = 1 <= d && d <= 31
isDateCorrect _ _ _ = False

-- возведение числа в степень, duh
-- готовые функции и плавающую арифметику использовать нельзя
myPow :: Integer -> Integer -> Integer
myPow _ 0 = 1
myPow a 1 = a
myPow a 2 = a * a
myPow a n = (a `myPow` (n `div` 2)) `myPow` 2 * a `myPow` (n `mod` 2)

-- является ли данное число простым?
isPrime :: Integer -> Bool
isPrime n
    | n < 2     = False
    | otherwise = notElem 0 $ (n `mod`) <$> [2 .. floor $ sqrt $ fromIntegral n]

type Point2D = (Double, Double)

-- рассчитайте площадь многоугольника по формуле Гаусса
-- многоугольник задан списком координат
shapeArea :: [Point2D] -> Double
shapeArea [] = undefined
shapeArea [_] = undefined
shapeArea [_,_] = undefined
shapeArea (p1:p2:t) = (/2) $ abs $ sum $ zipWith3 term (p1:p2:t) ((p2:t) ++ [p1]) (t ++ [p1, p2])
    where
        term (_, yPrev) (x, _) (_, yNext) = x * (yNext - yPrev)

sortTwo :: Ord a => a -> a -> (a, a)
sortTwo a b = (a `min` b, a `max` b)

sortThree :: Ord a => a -> a -> a -> (a, a, a)
sortThree a b c =
    let
        (x1, x2) = sortTwo a b
        (x1', x3) = sortTwo x1 c
        (x2', x3') = sortTwo x2 x3
    in (x1', x2', x3')

-- треугольник задан длиной трёх своих сторон.
-- функция должна вернуть
--  0, если он тупоугольный
--  1, если он остроугольный
--  2, если он прямоугольный
--  -1, если это не треугольник
triangleKind :: Double -> Double -> Double -> Integer
triangleKind a b c =
    let (x, y, z) = sortThree a b c in
        case (x*x + y*y) `compare` (z*z) of
            EQ -> 2
            GT -> 1
            LT -> if x + y > z then 0 else (-1)
