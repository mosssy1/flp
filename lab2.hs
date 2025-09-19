-- 0 
do_my_list :: Int -> [Int]
do_my_list n = [n..(n + n - 1)]


-- 1. oddEven(L) -  функция перестановки местами соседних элементов списка L  
--(Например, список [2,5,7,9,1,8]  после преобразования будет иметь вид [5,2,9,7,8,1])
oddEven :: [l] -> [l]
oddEven [] = []
oddEven [l] = [l]

oddEven (a:b:y) = b : a : oddEven y

-- 2. insert (L,A,n) -  функция включения в список L заданного атома А на определенную позицию n
insert :: [a] -> a -> Int -> [a]
insert [] a n = [a]
insert l a n = let (left, right) = splitAt (n - 1) l
                in left ++ [a] ++ right

-- 3. listSumm(L1,L2) -  функция сложения элементов двух списков. 
-- Возвращает список , составленный из сумм элементов списков - параметров L1, L2. Учесть, что переданные списки могут быть разной длины

listSumm :: Num a => [a] -> [a] -> [a]
listSumm [] [] = []
listSumm xs [] = xs
listSumm [] ys = ys
listSumm (x:xs) (y:ys) = (x + y) : listSumm xs ys

--4. position (L,A)- возвращает номер первого вхождения заданного атома  А в список L.

position :: [Int] -> Int -> Int
position list element | null matching = -1
                      | otherwise = head matching
                      where matching = [x | (x,y) <- zip [0..] list, y == element]


-- 5. Найти сумму F(n)=∑i=1n (i) 

sumFunction :: Int -> Int
sumFunction n = sum [1..n]

-- 6.Найти  сумму F(n)=∑i=1n(n−i)

sumFunctionPro1 :: Int -> Int
sumFunctionPro1 n = sum [n - i | i <- [1..n]]

sumFunctionPro2 :: Int -> Int
sumFunctionPro2 n = n * (n - 1) `div` 2

main = do
    print(oddEven [2,5,7,9,1,8])
    
    print(insert [2, 3, 4] 1 1)

    print(listSumm [5, 1] [1, 1, 3])
    
    print(position [] 1)
    print(position [1, 3, 4, 3] 3)
    
    print(sumFunction 4)
    
    print(sumFunctionPro1 5)

    print(sumFunctionPro2 5)