module Part6.Tests where

import qualified Data.Map

import Test.Tasty.HUnit
import Test.Tasty.QuickCheck
import Part6.Tasks

unit_eye = do
    eye 1 @?= one
    eye 1 @?= [[one]]
    eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
    eye 2 @?= [[one, 0], [0, one]]
    eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])

    where one :: Int; one = 1

unit_zero = do
    zero 1 1 @?= zz
    zero 2 1 @?= [[zz, zz]]
    zero 2 2 @?= [[zz, zz], [zz, zz]]
    zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([]::[((Int, Int), Int)]))
    where zz :: Int; zz = 0

unit_dim_elem = do
    let w = 7
    let h = 5
    let dim = (w, h)
    let f (r, c) = 10 * r + c
    let m = mkMatrix dim f :: [[Int]]
    length m @?= h
    mxDim m @?= dim
    m @?= [[f (r, c) | c <- [0..(w-1)] ] | r <- [0..(h-1)] ]
    let coord = (1, 3)
    mxElem m coord @?= f coord
    let ms = mkMatrix dim f :: SparseMatrix Int
    mxDim ms @?= dim
    mxElem ms coord @?= f coord

unit_det = do
    let m = [[3, 7, 9], [6,5,1], [8,2,4]] :: [[Int]]
    determinant m @?= -310

unit_mul = do
    let i = eye 3 :: [[Int]]
    multiplyMatrix i i @?= i
    let lhs = [[1, 2, 3], [4, 5, 6]] :: [[Int]]
    let rhs = [[7, 8, 9, 10], [11, 12, 13, 14], [15, 16, 17, 18]] :: [[Int]]
    let expected = [[74, 80, 86, 92], [173, 188, 203, 218]] :: [[Int]]
    multiplyMatrix lhs rhs @?= expected

