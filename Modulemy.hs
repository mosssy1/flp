module Modulemy where

import Data.List (sortBy, groupBy)
import Data.Function (on)
import qualified Data.Map as Map
import System.IO
--1. Функция делит исходный список на несколько подсписков, каждый из которых содержит указанное количество элементов.
--Последний подсписок  состоит из оставшихся элементов и может содержать меньшее количество элементов, чем указано в параметре.#5
ex1 :: Int -> [a] -> [[a]]
ex1 n xs
    | n <= 0    = error "Число должно быть больше нуля"
    | null xs   = []
    | otherwise = divideList n xs

divideList :: Int -> [a] -> [[a]]
divideList count lst =
    let baseLen = length lst `div` count  -- находим базовую длину
        extra = length lst `mod` count    
    in split lst baseLen extra            

split :: [a] -> Int -> Int -> [[a]]
split [] _ _ = [] 
split list baseLen extra
    | extra > 0 = take (baseLen + 1) list : split (drop (baseLen + 1) list) baseLen (extra - 1)
    -- если остались "лишние" элементы, создаем подсписок на 1 элемент длиннее и уменьшаем extra
    | otherwise = take baseLen list : split (drop baseLen list) baseLen extra
    -- если extra закончились, создаем подсписки с базовой длиной

--2.Пифагорова тройка это такие три натуральные числа a < b < c, что a^2 + b^2 = c^2 Например, 3^2 + 4^2 = 9 + 16 = 25 = 5^2. 
--Найдите пифагоровы тройки, которые состоят только из четных чисел в диапазоне от 1 до 200, имеющие одинаковую сумму. #5
ex2 :: [[(Int, Int, Int, Int)]]
ex2 = filter (\grp -> length grp > 1) $ groupAndSort findTriples

isEvenTriple :: (Int, Int, Int) -> Bool -- отбираем четные 
isEvenTriple (a, b, c) =
    a^2 + b^2 == c^2 && even a && even b && even c

findTriples :: [(Int, Int, Int, Int)] -- находим в диапазоне от 1 до 200
findTriples = 
    [(a, b, c, a + b + c) | 
        a <- [2, 4 .. 200],        
        b <- [a+2, a+4 .. 200],
        c <- [b+2, b+4 .. 200],
        isEvenTriple (a, b, c)]

groupAndSort :: [(Int, Int, Int, Int)] -> [[(Int, Int, Int, Int)]]
groupAndSort triples =
    groupBy (\(_, _, _, s1) (_, _, _, s2) -> s1 == s2) $
    sortBy (\(_, _, _, s1) (_, _, _, s2) -> compare s1 s2) triples

--3.Напишите функцию, которая принимает два списка и возвращает новый список, содержащий номера индексов, в которых соответствующие элементы двух
--  списков равны. Если одинаковых элементов  на соответствующих позициях нет- возвращаем пустой список. #5
ex3 :: Eq a => [a] -> [a] -> [Int]
ex3 xs ys = findInd (zip3 [0..] xs ys)
  where
    findInd :: Eq a => [(Int, a, a)] -> [Int]
    findInd [] = []
    findInd ((i, x, y):rest)
      | x == y    = i : findInd rest  
      | otherwise = findInd rest      

--4.Напишите функцию, которая читает входной текстовый файл и выводит в выходной файл только неуникальные строки входного файла #10
ex4 :: FilePath -> FilePath -> IO ()
ex4 inputFile outputFile = do
    content <- readFile inputFile
    let repeats = findRepeats (lines content)
    writeFile outputFile (unlines repeats)

findRepeats :: Ord a => [a] -> [a]
findRepeats xs = Map.keys $ Map.filter (> 1) (count xs)

count :: Ord a => [a] -> Map.Map a Int
count = foldr (\x acc -> Map.insertWith (+) x 1 acc) Map.empty

main = do
    print (ex2)