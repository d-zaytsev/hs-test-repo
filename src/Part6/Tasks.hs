{-# LANGUAGE FlexibleInstances #-}
{-# LANGUAGE InstanceSigs #-}

module Part6.Tasks where

import Data.Map hiding (map)
import Util (NotImplementedYet (NotImplementedYet), notImplementedYet)

data SparseMatrix a = SparseMatrix
  { sparseMatrixWidth :: Int,
    sparseMatrixHeight :: Int,
    sparseMatrixElements :: Map (Int, Int) a
  }
  deriving (Show, Eq)

class Matrix mx where
  createEmpty :: Int -> Int -> mx
  fillSingle :: Int -> mx -> mx
  createDiag :: Int -> Int -> mx
  mult :: mx -> mx -> mx
  det :: mx -> Int

-- Матрица 1x1
instance Matrix Int where
  createEmpty :: Int -> Int -> Int
  createEmpty _ _ = 0

  fillSingle :: Int -> Int -> Int
  fillSingle v _ = v

  createDiag :: Int -> Int -> Int
  createDiag _ v = v

  mult x y = x * y
  det mx = mx

-- Список рядов матрицы
instance Matrix [[Int]] where
  createEmpty :: Int -> Int -> [[Int]]
  createEmpty w h = replicate h $ replicate w 0

  fillSingle :: Int -> [[Int]] -> [[Int]]
  fillSingle v = map . map $ const v

  createDiag :: Int -> Int -> [[Int]]
  createDiag w v = [[if i == j then v else 0 | j <- [0 .. w - 1]] | i <- [0 .. w - 1]]

  mult :: [[Int]] -> [[Int]] -> [[Int]]
  mult a b = [[sum [a !! i !! t * b !! t !! j | t <- [0 .. n - 1]] | j <- [0 .. k - 1]] | i <- [0 .. m - 1]]
    where
      m = length a -- число строк A и B
      n = length $ a !! 0 -- число столбцов A
      k = length $ b !! 0 -- число столбцов B

  -- [[1, 2, 3],
  --  [4, 5, 6],
  --  [7, 8, 9]]

  det :: [[Int]] -> Int
  det [] = 1
  det [[a, b], [c, d]] = a * d - b * c
  det [[a, b, c], [d, e, f], [g, h, i]] = a * (e * i - f * h) - b * (d * i - f * g) + c * (d * h - e * g)
  -- разложение по 0-й строке
  det mx = sum $ map (\i -> mx !! 0 !! i * compl i mx) [0 .. n]
    where
      -- кол-во строк
      n = (length mx) - 1

      -- удалить k-й элемент из списка
      del k lst =
        let before = Prelude.take k lst
            rest = Prelude.drop (k + 1) lst
         in before ++ rest

      -- удалить k-й ряд из матрицы
      delrow = del
      -- удалить k-ю колонку из матрицы
      delcol = map . del

      -- минор матрицы
      minor :: Int -> [[Int]] -> Int
      minor k = det . delrow 0 . delcol k

      -- чередование знака
      sgn n = if n `mod` 2 == 0 then 1 else -1

      -- алгебраическое дополнение
      compl i mx = sgn i * minor i mx

-- SparseMatrix
instance Matrix (SparseMatrix Int) where
  createEmpty :: Int -> Int -> SparseMatrix Int
  createEmpty w h = SparseMatrix w h empty

  fillSingle :: Int -> SparseMatrix Int -> SparseMatrix Int
  fillSingle 0 (SparseMatrix w h _) = createEmpty w h
  fillSingle v (SparseMatrix w h _) = SparseMatrix w h $ fromList [((i, j), v) | i <- [0 .. w - 1], j <- [0 .. h - 1]]

  createDiag w v = SparseMatrix w w $ fromList [((i, i), v) | i <- [0 .. w - 1]]

  mult :: SparseMatrix Int -> SparseMatrix Int -> SparseMatrix Int
  mult (SparseMatrix n m a) (SparseMatrix k _ b) = SparseMatrix k m $ fromList (Prelude.filter (\((_, _), x) -> x /= 0) res)
    where
      res :: [((Int, Int), Int)]
      res = [((i, j), sum [lookup (t, j) a * lookup (i, t) b | t <- [0 .. n - 1]]) | j <- [0 .. m - 1], i <- [0 .. k - 1]]

      lookup :: (Int, Int) -> Map (Int, Int) Int -> Int
      lookup (i, j) = sparse2Num . Data.Map.lookup (i, j)

      sparse2Num :: Maybe Int -> Int
      sparse2Num (Just x) = x
      sparse2Num Nothing = 0

  det :: SparseMatrix Int -> Int
  det = det . conv
    where
      conv :: SparseMatrix Int -> [[Int]]
      conv (SparseMatrix w h v) = [[lookup (j, i) v | j <- [0 .. w - 1]] | i <- [0 .. h - 1]]

      lookup :: (Int, Int) -> Map (Int, Int) Int -> Int
      lookup (i, j) v = case (Data.Map.lookup (i, j) v) of
        (Just x) -> x
        (Nothing) -> 0

-- Единичная матрица
eye :: (Matrix m) => Int -> m
eye w = createDiag w 1

-- Матрица, заполненная нулями
zero :: (Matrix m) => Int -> Int -> m
zero = createEmpty

-- Перемножение матриц
multiplyMatrix :: (Matrix m) => m -> m -> m
multiplyMatrix = mult

-- Определитель матрицы
determinant :: (Matrix m) => m -> Int
determinant = det
