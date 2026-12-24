{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Data.Map (Map, fromList, lookup)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map (Int, Int) a
                         } deriving (Show, Eq)

-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix matrix where
    width  :: matrix -> Int
    height :: matrix -> Int
    get    :: matrix -> Int -> Int -> Int
    -- Задаём размер, после чего высчитываем значение в ячейке по её координатам
    build  :: Int -> Int -> (Int -> Int -> Int) -> matrix

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
    width _     = 1
    height _    = 1
    get m 0 0   = m
    build 1 1 f = f 0 0

instance Matrix [[Int]] where
    width []             = 0
    width (row:_)        = length row
    height m             = length m
    get m x y            = m !! y !! x
    build width height f = [[f w h | w <- [0..width-1]] | h <- [0..height-1]]

instance Matrix (SparseMatrix Int) where
    width m              = sparseMatrixWidth m
    height m             = sparseMatrixHeight m
    get m x y            = case Data.Map.lookup (x,y) (sparseMatrixElements m) of
                                Nothing -> 0
                                Just v  -> v
    build width height f = SparseMatrix width height (fromList entries) where
        entries = [((x,y), v) | x <- [0..width-1], y <- [0..height-1], let v = f x y, v /= 0]

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = build w w (\x y -> if x == y then 1 else 0)

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = build w h (\_ _ -> 0)

multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix a b 
    | width a /= height b = error "invariant: widht a == height b"
    | otherwise = build (width b) (height a) cell where
        cell x y = sum [get a k y * get b x k | k <- [0..width a - 1]]

determinant :: Matrix m => m -> Int
determinant m 
    | width m /= height m = error "invariant: width m == height m"
    | otherwise = det 0 [0..width m - 1] where
        det _ [] = 1
        det y columns = sum [sign * value * det (y+1) (filter (/= x) columns)
            | (sign, x) <- zip (cycle [1, -1]) columns, let value = get m x y, value /= 0
                            ]

