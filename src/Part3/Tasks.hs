module Part3.Tasks where

import Data.List (maximumBy)
import Data.Function (on)

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : finc f (n+1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f init = init : ff f (f init)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq = fst . maximumBy (compare `on` (length . snd)) . grokBy id . (>>= digits)
    where
        digits n = if n < 10 then [n] else n `mod` 10 : digits (n `div` 10)

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq = map fst . grokBy id

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy f = foldr addTo []
    where
        addTo elem [] = [(f elem, [elem])]
        addTo elem ((k, bucket) : other) =
            if f elem == k
                then (k, elem : bucket) : other
                else (k, bucket) : addTo elem other
