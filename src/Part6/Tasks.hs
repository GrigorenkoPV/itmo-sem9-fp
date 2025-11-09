{-# LANGUAGE FlexibleInstances #-}
module Part6.Tasks where

import Data.Map
import GHC.Base (assert)
import Data.Maybe (fromMaybe)

type Dim = (Int, Int)
type Coord = (Int, Int)

-- Разреженное представление матрицы. Все элементы, которых нет в sparseMatrixElements, считаются нулями
data SparseMatrix a = SparseMatrix {
                                sparseMatrixWidth :: Int,
                                sparseMatrixHeight :: Int,
                                sparseMatrixElements :: Map Coord a
                         } deriving (Show, Eq)


-- Определите класс типов "Матрица" с необходимыми (как вам кажется) операциями,
-- которые нужны, чтобы реализовать функции, представленные ниже
class Matrix mx where
       mkMatrix :: Dim -> (Coord -> Int) -> mx
       mxElem :: mx -> Coord -> Int
       mxDim :: mx -> Dim

-- Определите экземпляры данного класса для:
--  * числа (считается матрицей 1x1)
--  * списка списков чисел
--  * типа SparseMatrix, представленного выше
instance Matrix Int where
  mkMatrix dim f = assert (dim == (1,1)) $ f (0,0)
  mxElem i coord = assert (coord == (1,1)) i
  mxDim _ = (1, 1)
instance Matrix [[Int]] where
  mkMatrix (w, h) f = [[ f (r, c) | c <- [0..(w-1)] ] | r <- [0..(h-1)] ]
  mxElem m (r, c) = m !! r !! c
  mxDim m = (length $ head m, length m)
instance Matrix (SparseMatrix Int) where
  mkMatrix (w, h) f = SparseMatrix w h $ Data.Map.fromList [
       (coord, elem) |
              r <- [0..(h-1)],
              c <- [0..(w-1)],
              let coord = (r, c),
              let elem = f coord,
              elem /= 0
              ]
  mxElem m c = fromMaybe 0 $ Data.Map.lookup c $ sparseMatrixElements m
  mxDim m = (sparseMatrixWidth m, sparseMatrixHeight m)

-- Реализуйте следующие функции
-- Единичная матрица
eye :: Matrix m => Int -> m
eye w = mkMatrix (w, w) (fromEnum . uncurry (==))
-- Матрица, заполненная нулями
zero :: Matrix m => Int -> Int -> m
zero w h = mkMatrix (w, h) (const 0)
-- Перемножение матриц
multiplyMatrix :: Matrix m => m -> m -> m
multiplyMatrix m1 m2 = let
    (w1, h1) = mxDim m1
    (w2, h2) = mxDim m2
    in assert (w1 == h2) $
    mkMatrix (w2, h1) $ \(r, c) -> sum [mxElem m1 (r, i) * mxElem m2 (i, c) | i <- [0..(w1-1)]]

sigma :: Coord -> (Int -> Int)
sigma (x, y) = if odd x == odd y then id else negate

puncture a b = if b < a then b else b + 1

minor :: Matrix m => m -> Coord -> m
minor m (r', c') =
  let (w, h) = mxDim m in
    mkMatrix (w-1, h-1) $
    \(r, c) -> mxElem m (puncture r' r, puncture c' c)

-- Определитель матрицы
determinant :: Matrix m => m -> Int
determinant m =
  let (w, h) = mxDim m in
    assert (w == h) $
    if w == 1 then mxElem m (0, 0) else
    sum [ sigma coord (mxElem m coord * determinant (minor m coord)) | let r = 0, c <- [0..(w-1)], let coord = (r, c) ]
