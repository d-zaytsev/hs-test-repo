module Part6.Tests where

import qualified Data.Map
import Part6.Tasks
import Test.Tasty.HUnit
import Test.Tasty.QuickCheck

unit_eye = do
  eye 1 @?= one
  eye 1 @?= [[one]]
  eye 1 @?= SparseMatrix 1 1 (Data.Map.fromList [((0, 0), one)])
  eye 2 @?= [[one, 0], [0, one]]
  eye 2 @?= SparseMatrix 2 2 (Data.Map.fromList [((0, 0), one), ((1, 1), one)])
  where
    one :: Int; one = 1

unit_zero = do
  zero 1 1 @?= zz
  zero 2 1 @?= [[zz, zz]]
  zero 2 2 @?= [[zz, zz], [zz, zz]]
  zero 5 5 @?= SparseMatrix 5 5 (Data.Map.fromList ([] :: [((Int, Int), Int)]))
  where
    zz :: Int; zz = 0

unit_multiply_int = do
  multiplyMatrix 3 4 @?= (12 :: Int)
  multiplyMatrix (-3) 4 @?= (-12 :: Int)
  multiplyMatrix 7 0 @?= (0 :: Int)

unit_multiply_lists = do
  multiplyMatrix
    [[1, 2, 3], [4, 5, 6]]
    [[7, 8], [9, 10], [11, 12]]
    @?= ([[58, 64], [139, 154]] :: [[Int]])
  multiplyMatrix
    [[2, -3]]
    [[3], [2]]
    @?= ([[0]] :: [[Int]])
  multiplyMatrix
    [[3], [2]]
    [[2, -3]]
    @?= ([[6, -9], [4, -6]] :: [[Int]])

unit_multiply_sparse = do
  multiplyMatrix
    (sparse 2 1 [((1, 0), 3)])
    (sparse 3 2 [((0, 0), 7), ((2, 1), -2)])
    @?= sparse 3 1 [((2, 0), -6)]
  multiplyMatrix
    (sparse 2 1 [((0, 0), 2), ((1, 0), 3)])
    (sparse 1 2 [((0, 0), 4), ((0, 1), 5)])
    @?= sparse 1 1 [((0, 0), 23)]
  multiplyMatrix
    (sparse 2 1 [((0, 0), 2), ((1, 0), -3)])
    (sparse 1 2 [((0, 0), 3), ((0, 1), 2)])
    @?= sparse 1 1 []
  where
    sparse :: Int -> Int -> [((Int, Int), Int)] -> SparseMatrix Int
    sparse w h entries = SparseMatrix w h (Data.Map.fromList entries)

unit_det_lists = do
  determinant [[1 :: Int, 2], [2, 1]] @?= (-3 :: Int)
  determinant [[1 :: Int, 2, 3], [4, 5, 6], [7, 8, 9]] @?= (0 :: Int)
  determinant [[2 :: Int, 1, 1], [1, 2, 1], [1, 1, 2]] @?= (4 :: Int)
  determinant [[4 :: Int, 1, 1, 2, 1], [1, 2, -1, 1, 1], [3, 1, 1, 1, 1], [2, 1, 1, 4, 1], [2, -1, 1, 1, 5]] @?= (64 :: Int)

unit_det_sparse = do
  determinant
    (sparse 3 3 [((0, 0), 2), ((1, 1), 2), ((2, 2), 2)])
    @?= (8 :: Int)
  determinant
    (sparse 3 3 [((0, 0), 1), ((1, 1), 2), ((2, 2), 3), ((0, 2), 4), ((2, 0), 4)])
    @?= (-26 :: Int)
  determinant
    ( sparse
        5
        5
        [ ((0, 0), 4),
          ((1, 0), 1),
          ((2, 0), 1),
          ((3, 0), 2),
          ((4, 0), 1),
          ((0, 1), 1),
          ((1, 1), 2),
          ((2, 1), -1),
          ((3, 1), 1),
          ((4, 1), 1),
          ((0, 2), 3),
          ((1, 2), 1),
          ((2, 2), 1),
          ((3, 2), 1),
          ((4, 2), 1),
          ((0, 3), 2),
          ((1, 3), 1),
          ((2, 3), 1),
          ((3, 3), 4),
          ((4, 3), 1),
          ((0, 4), 2),
          ((1, 4), -1),
          ((2, 4), 1),
          ((3, 4), 1),
          ((4, 4), 5)
        ]
    )
    @?= (64 :: Int)
  where
    sparse :: Int -> Int -> [((Int, Int), Int)] -> SparseMatrix Int
    sparse w h entries = SparseMatrix w h (Data.Map.fromList entries)