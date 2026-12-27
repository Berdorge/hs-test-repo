{-# LANGUAGE FlexibleInstances #-}

module Part6.Tasks where

import Data.List (transpose)
import Data.Map ( Map, findWithDefault, fromList )

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
    getRows :: mx -> [[Int]]
    fromRows :: [[Int]] -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    getRows x = [[x]]
    fromRows ((x : rest1) : rest2) = x

instance Matrix [[Int]] where
    getRows = id
    fromRows = id

instance Matrix (SparseMatrix Int) where
    getRows (SparseMatrix w h entries) =
        [[findWithDefault 0 (i, j) entries | j <- [0..w - 1]] | i <- [0..h - 1]]

    fromRows rows =
        let entries = fromList [((i, j), x) | (i, row) <- zip [0..] rows, (j, x) <- zip [0..] row, x /= 0]
            rowWidth = maximum (0 : fmap length rows)
        in SparseMatrix rowWidth (length rows) entries

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = fromRows [[if i == j then 1 else 0 | j <- [1..w]] | i <- [1..w]]

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = fromRows (replicate h (replicate w 0))

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix left right =
    let rows = getRows left
        columns = transpose (getRows right)
    in fromRows [[sum (zipWith (*) row col) | col <- columns] | row <- rows]

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant matrix =
    let det [] = 1
        det (row : rows) = sum
            [ (-1) ^ j * x * det (fmap (\col -> take j col ++ drop (j + 1) col) rows)
            | (j, x) <- zip [0..] row
            ]
    in det (getRows matrix)
