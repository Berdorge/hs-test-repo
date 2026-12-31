{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.List ((!?))
import Data.Map ( Map, findWithDefault, fromList )
import Data.Maybe (fromMaybe)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    width :: mx -> Int
    height :: mx -> Int
    get :: mx -> Int -> Int -> Int
    build :: Int -> Int -> (Int -> Int -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    width = const 1
    height = const 1

    get x i j = if i == 0 && j == 0 then
        x
    else
        0

    build _ _ f = f 0 0

instance Matrix [[Int]] where
    width mx = maximum (0 : fmap length mx)
    height mx = length mx
    get mx i j = fromMaybe 0 $ mx !? i >>= (!? j)
    build w h f = [[f i j | j <- [0..w - 1]] | i <- [0..h - 1]]

instance Matrix (SparseMatrix Int) where
    width (SparseMatrix w _ _) = w
    height (SparseMatrix _ h _) = h
    get (SparseMatrix _ _ mx) i j = findWithDefault 0 (i, j) mx
    build w h f =
        let entries = [((i, j), x) | i <- [0..h - 1], j <- [0..w - 1], let x = f i j, x /= 0]
        in SparseMatrix w h (fromList entries)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = build w w (\i j -> if i == j then 1 else 0)

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = build w h (\_ _ -> 0)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix left right = build (width right) (height left) $ \i j -> 
    let n = min (width left) (height right)
    in sum [get left i k * get right k j | k <- [0..n - 1]]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant matrix =
    let det _ [] = 1
        det i columns = foldr (-) 0
            [ get matrix i j * det (i + 1) (filter (/= j) columns)
            | j <- columns
            ]
    in if width matrix /= height matrix then
        0
    else
        det 0 [0..width matrix - 1]
