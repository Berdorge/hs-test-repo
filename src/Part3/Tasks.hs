module Part3.Tasks where

import Data.Char (digitToInt, isDigit)
import Data.List (maximumBy, partition)
import Data.Ord (comparing)
import Data.Function ((&))

-- Функция finc принимает на вход функцию f и число n и возвращает список чисел [f(n), f(n + 1), ...]
finc :: (Int -> a) -> Int -> [a]
finc f n = f n : finc f (n + 1)

-- Функция ff принимает на вход функцию f и элемент x и возвращает список [x, f(x), f(f(x)), f(f(f(x))) ...]
ff :: (a -> a) -> a -> [a]
ff f x = x : ff f (f x)

-- Дан список чисел. Вернуть самую часто встречающуюся *цифру* в этих числах (если таковых несколько -- вернуть любую)
mostFreq :: [Int] -> Int
mostFreq xs =
    let allDigits = concatMap show xs & filter isDigit
        countedDigits = grokBy id allDigits
        maxDigit = maximumBy (comparing (length . snd)) countedDigits
    in digitToInt $ fst $ maxDigit

-- Дан список lst. Вернуть список элементов из lst без повторений, порядок может быть произвольным.
uniq :: (Eq a) => [a] -> [a]
uniq = map fst . grokBy id

-- Функция grokBy принимает на вход список Lst и функцию F и каждому возможному
-- значению результата применения F к элементам Lst ставит в соответствие список элементов Lst,
-- приводящих к этому результату. Результат следует представить в виде списка пар.
grokBy :: (Eq k) => (a -> k) -> [a] -> [(k, [a])]
grokBy _ [] = []
grokBy f (x : xs) =
    let k = f x
        (same, rest) = partition (\y -> f y == k) xs
    in (k, x : same) : grokBy f rest
