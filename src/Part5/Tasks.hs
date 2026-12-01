module Part5.Tasks where

import Util (notImplementedYet)

-- Реализуйте левую свёртку
myFoldl :: (b -> a -> b) -> b -> [a] -> b
myFoldl _ acc [] = acc
myFoldl op acc (hd : tl) = myFoldl op (op acc hd) tl

-- Реализуйте правую свёртку
myFoldr :: (a -> b -> b) -> b -> [a] -> b
myFoldr _ acc [] = acc
myFoldr op acc (hd : []) = op hd acc
myFoldr op acc (hd : tl) = op hd (myFoldr op acc tl)

-- Используя реализации свёрток выше, реализуйте все остальные функции в данном файле

myMap :: (a -> b) -> [a] -> [b]
myMap f = myFoldr ((:) . f) []

myConcat :: [[a]] -> [a]
myConcat = myFoldl (flip $ myFoldr (:)) []

myConcatMap :: (a -> [b]) -> [a] -> [b]
myConcatMap f = myConcat . myMap f

myReverse :: [a] -> [a]
myReverse = myFoldl (flip (:)) []

myFilter :: (a -> Bool) -> [a] -> [a]
myFilter p = myFoldr (\el acc -> if p el then el : acc else acc) []

myPartition :: (a -> Bool) -> [a] -> ([a], [a])
myPartition p lst = (myFilter p lst, myFilter (not . p) lst)
