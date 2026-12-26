{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Util (notImplementedYet)
import Data.Map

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
       getElem :: mx -> (Int, Int) -> Int
       fromFunc :: Int -> Int -> ((Int, Int) -> Int) -> mx

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
       width _        = 1
       height _       = 1
       getElem n _    = n
       fromFunc _ _ f = f (0, 0)

instance Matrix [[Int]] where
       width []              = 0
       width (r:_)           = length r
       height mx             = length mx
       getElem mx (row, col) = (mx !! row) !! col
       fromFunc w h f        = [ [f (row, col) | col <- [0.. w - 1] ] | row <- [0.. h - 1] ]

instance Matrix (SparseMatrix Int) where
       width                = sparseMatrixWidth
       height               = sparseMatrixHeight
       getElem mx pos       = Data.Map.findWithDefault 0 pos (sparseMatrixElements mx)
       fromFunc w h f       = SparseMatrix w h (Data.Map.fromList [ ((row, col), val) |    col <- [0.. w - 1], 
                                                                                           row <- [0.. h - 1], 
                                                                                           let val = f (row, col), 
                                                                                           val /= 0
                                                                                    ])

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = fromFunc w w (\(row, col) -> if row == col then 1 else 0)

-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = fromFunc w h (\_ -> 0)

-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix m1 m2 
       | width m1 /= height m2 = error "Multiplication is impossible width m1 /= height m2"
       | otherwise = fromFunc (width m2) (height m1) ( \(row, col) -> 
                     sum [(getElem m1 (row, k)) * (getElem m2 (k, col)) | k <- [0.. (width m1) - 1]]
              )

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m | width m /= height m = error "Matrix is not square"
determinant m | width m == 1         = getElem m (0,0)
determinant m = sum [ curElem * (sign k) * determinant (minor k) | k <- [0.. size-1], let curElem = getElem m (0, k)] where
       size = width m
       sign k = (-1) ^ k
       minor :: Int -> [[Int]]
       minor k = fromFunc (size-1) (size-1) (\(row, col) -> getElem m (row+1, if col < k then col else col + 1))
