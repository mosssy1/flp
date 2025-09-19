--1.Она берет численный аргумент n  и возвращает список всех чисел от n до 1, включительно. #2
listnums :: Int -> [Int]
listnums n
  | n <= 0    = []  
  | otherwise = n : listnums (n - 1)

--2. Эта функция берет список  списков и возвращает последние элементы каждого, объединенные  в список. #2
secondlastlist :: [[a]] -> [a]
secondlastlist [] = []
secondlastlist (x:xs)
  | null x    = secondlastlist xs  
  | otherwise = last x : secondlastlist xs

--3. Функция, которая находит объединение двух  списков. Объединением двух списков будет список содержащий элементы,  
--которые есть по крайней мере в одном из списков. #2

removeDuplicates :: Eq a => [a] -> [a]
removeDuplicates [] = []
removeDuplicates (z:zs)
  | z `elem` zs = removeDuplicates zs
  | otherwise   = z : removeDuplicates zs

myunion :: Eq a => [a] -> [a] -> [a]
myunion [] ys = removeDuplicates ys  
myunion xs [] = removeDuplicates xs  
myunion (x:xs) ys
  | x `elem` ys = myunion xs ys      -- Пропускаем, если элемент уже есть во втором списке
  | x `elem` xs = myunion xs ys      -- Пропускаем, если элемент дублируется в первом списке
  | otherwise   = x : myunion xs ys  -- Добавляем элемент и продолжаем рекурсию

--4. Функция, которая получив два списка, она возвращает их разность. Разность двух списков называется список, состоящий из элементов  первого списка, 
--которые не принадлежат второму списку. #2

mysubst :: Eq a => [a] -> [a] -> [a]
mysubst xs ys = subst (removeDuplicates xs) ys
  where
    subst [] _ = []
    subst (x:xs) ys
      | x `elem` ys = subst xs ys
      | otherwise   = x : subst xs ys


-- 5. Функция nposlist,которая берет список списков и возвращает список из N -х элементов подсписков с помощью функций map и (!!)  #2
nposlist :: Int -> [[a]] -> [a]
nposlist n = map (\xs -> if length xs > n then xs !! n else error "Index out of bounds")
