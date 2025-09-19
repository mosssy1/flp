import qualified Data.List as List
import qualified Data.Map.Strict as Map
import System.IO
import Data.Char (isAlpha, toLower)
import Data.List (sortOn)

-- Задание 1
partitionN :: [a] -> Int -> [[a]]
partitionN xs n
    | n <= 0    = error "Число подсписков должно быть положительным"
    | null xs   = []
    | otherwise = divideList xs n

-- Функция divideList делит список на n подсписков
divideList :: [a] -> Int -> [[a]]
divideList lst count =
    let baseLen = length lst `div` count  -- Вычисляем базовую длину каждого подсписка
        extra = length lst `mod` count    -- Остаток от деления для определения длины первых подсписков
    in split lst baseLen extra            -- Вызываем split для деления

-- Функция split делит список на подсписки с учетом базовой длины и остатка
split :: [a] -> Int -> Int -> [[a]]
split [] _ _ = [] 
split list baseLen extra
    | extra > 0 = take (baseLen + 1) list : split (drop (baseLen + 1) list) baseLen (extra - 1)
    -- Если остались "лишние" элементы, создаем подсписок на 1 элемент длиннее и уменьшаем extra
    | otherwise = take baseLen list : split (drop baseLen list) baseLen extra
    -- Если extra закончились, создаем подсписки с базовой длиной

-- Задание 2
elemIndices :: Eq a => a -> [a] -> [Int]
elemIndices x xs = findIndices x xs 0
  where
    -- Вспомогательная функция с параметром `index` для отслеживания текущего индекса
    findIndices _ [] _ = [] 
    findIndices y (z:zs) index
        | y == z    = index : findIndices y zs (index + 1) -- Если элемент совпадает, добавляем текущий индекс
        | otherwise = findIndices y zs (index + 1)         -- Иначе продолжаем поиск, увеличивая индекс

-- Задание 3
powersList :: Int -> Int -> [[Int]]
powersList elems maxNum = [take elems (powers n) | n <- [1..maxNum]]
  where
    powers :: Int -> [Int]
    powers n = [n^p | p <- [1..]]

-- Задание 4
wordFrequency :: FilePath -> FilePath -> IO ()
wordFrequency inputFile outputFile = do
    -- Чтение содержимого входного файла
    content <- readFile inputFile
    -- Обработка текста: подсчитываем количество вхождений каждого уникального слова
    let wordCounts = Map.fromListWith (+) [(map toLower (filter isAlpha word), 1) | word <- words content, not (null word)]
        -- Сортируем слова по убыванию частоты их вхождения
        sortedCounts = sortOn (negate . snd) (Map.toList wordCounts)
    -- Записываем результат в выходной файл, форматируя как "слово: количество"
    writeFile outputFile (unlines [w ++ ": " ++ show n | (w, n) <- sortedCounts])
    -- Сообщение об успешном завершении работы
    putStrLn "Слова и их частоты успешно записаны в файл."

main = do
    print ("task 1")
    print $ partitionN [1,2,3,4,5,6,7] 3
    print $ partitionN [1,2,3,4,5,6,7] 4
    print $ partitionN [1,2,3,4,5,6,7] 5
    print $ partitionN [1,2,3,4,5,6,7] 6
    print $ partitionN [1,2,3,4,5,6,7] 8
    print $ partitionN [1,2,3,4,5,6,7] 7

    print ("task 2")
    print $ elemIndices 3 [1,2,3,4,3,5,3]    -- Результат: [2, 4, 6]
    print $ elemIndices 'a' "banana"         -- Результат: [1, 3, 5]
    print $ elemIndices 0 [1,2,3,4]          -- Результат: []

    print ("task 3")
    print $ powersList 2 4                   -- Результат: [[1,1],[2,4],[3,9 ],[4,16]]

    print ("task 4")
    wordFrequency "input.txt" "output.txt"
 