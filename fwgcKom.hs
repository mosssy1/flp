module Boat where
import Data.List
import Data.Array

-- перевозимые объекты
data Item = Wolf | Goat | Cabbage | Farmer
 deriving (Show, Eq, Ord, Ix) -- могут быть выведены в строку, сравниваемы, упорядоченными, индексами массивов
-- положение
data Location = L | R
 deriving (Show, Eq, Ord)
-- обратное положение
from L = R
from R = L
-- позиция: где кто
type Position = Array Item Location -- массив по индексу item(объектов), в котором хранятся положения

-- начальная и целевая позиция
startPosition = listArray (Wolf, Farmer) [L, L, L, L] -- для описания используем listArray- создает массив из списка,куда передаем границы индексов и их значения
goalPosition = listArray (Wolf, Farmer) [R, R, R, R]

-- неправильная позиция: без контроля человека остаются
-- волк с козлом или козел с капустой
wrongPosition :: Position -> Bool -- на вход объект типа Position, на выходе параметр типа Bool
wrongPosition p = -- если каждый элемент списка будет не равен положению фермера - true.
 all (/= p!Farmer) [p!Wolf, p!Goat] || all (/= p!Farmer) [p!Cabbage, p!Goat] 

-- шаг переправы с берега на берег с кем-нибудь: какие варианты можно получить
step :: Position -> [Position]
step p =
 [p // [(who, from wher)] // [(Farmer, from wher)] | (who,wher) <- whom] where
 whom = filter ((== p!Farmer) . snd) $ assocs p

 --assocs возвращает список всех элементов массива p в виде пар (ключ, значение).
 --filter ((== p!Farmer) . snd).Фильтрует элементы, оставляя только те, которые находятся на том же берегу, что и фермер (p!Farmer).
 -- . snd извлекает второй элемент кортежа - значение 
 -- $ для передачи аргумента в функцию.
 -- p // [(who, from wher)] Обновляет позицию объекта who, перемещая его на противоположный берег
 -- p // [(Farmer, from wher)] Обновляет позицию фермера, перемещая его на противоположный берег 

--  Функция step создаёт список всех возможных новых позиций, которые можно получить, если фермер переместится на другой берег.
--  Она сначала определяет, какие объекты находятся на том же берегу, что и фермер (whom), фильтруя их из массива позиций с помощью filter. 
--  Затем для каждого объекта из этого списка генерирует новую позицию, обновляя местоположение как самого объекта, так и фермера. 

-- решение: последовательность позиций (самая последняя - в начале списка)
type Solution = [Position]
-- построение нового списка возможных решений из старого
stepSolution :: [Solution] -> [Solution]
stepSolution sols = [(newpos:sol) | sol <- sols, newpos <- step (head sol), not $ wrongPosition newpos]

-- Для каждого решения sol из списка sols:
-- Вычисляются все новые позиции newpos с помощью step - принимает текущую позицию (head sol)
-- Оставляются только те позиции, которые безопасны (not $ wrongPosition newpos).
-- Расширяются решения, добавляя каждую безопасную новую позицию в начало sol.

-- итеративный процесс построения возможных решений,
-- для поиска среди них того, которое является ответом
search :: [[Solution]]
search = iterate stepSolution [[startPosition]]
-- итеративно-пошагово применяем функцию stepSolution к [[startPosition]]

-- нахождение первого решения, которое является ответом
solution :: [Position]
solution = head $ filter ((==goalPosition).head) $ concat $ search
-- search генерирует все возможные решения.
-- concat $ search объединяет их в один список.
-- filter ((==goalPosition).head) выбирает только те решения, где первая позиция (head) совпадает с целевой (goalPosition).
-- head возвращает первое подходящее решение.

-- вывод решения на экран
showSolution = sequence $ map (putStrLn.show.assocs) solution
-- выводит пошаговое решение задачи на экран. 
-- Она преобразует каждую позицию из solution в список пар (Item, Location) с помощью 
-- assocs, затем превращает его в строку (show) и выводит с помощью putStrLn. sequence выполняет все действия вывода по порядку, 
-- чтобы каждое состояние отображалось на отдельной строке.

-- Решения:
-- а) фермер перевозит волка, козла и капусту на другой берег.
-- [(Wolf,R),(Goat,R),(Cabbage,R),(Farmer,R)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,L)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,R)]
-- [(Wolf,R),(Goat,L),(Cabbage,L),(Farmer,L)]
-- [(Wolf,R),(Goat,R),(Cabbage,L),(Farmer,R)]
-- [(Wolf,L),(Goat,R),(Cabbage,L),(Farmer,L)]
-- [(Wolf,L),(Goat,R),(Cabbage,L),(Farmer,R)]
-- [(Wolf,L),(Goat,L),(Cabbage,L),(Farmer,L)]

-- b) фермер перевозит волка, козла и капусту на другой берег, а сам возвращается.
-- Нет решения

-- c) фермер перевозит на другой берег волка и козла, а капуста уже находится на том берегу.
-- [(Wolf,R),(Goat,R),(Cabbage,R),(Farmer,R)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,L)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,R)]
-- [(Wolf,L),(Goat,L),(Cabbage,R),(Farmer,L)]

-- d) фермер перевозит на другой берег волка и козла, а капусту оставляет.
-- [(Wolf,R),(Goat,R),(Cabbage,L),(Farmer,R)]
-- [(Wolf,L),(Goat,R),(Cabbage,L),(Farmer,L)]
-- [(Wolf,L),(Goat,R),(Cabbage,L),(Farmer,R)]
-- [(Wolf,L),(Goat,L),(Cabbage,L),(Farmer,L)]

-- e) фермер перевозит на другой берег волка и капусту, а козёл  уже ждет на том берегу.
-- [(Wolf,R),(Goat,R),(Cabbage,R),(Farmer,R)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,L)]
-- [(Wolf,R),(Goat,L),(Cabbage,R),(Farmer,R)]
-- [(Wolf,R),(Goat,L),(Cabbage,L),(Farmer,L)]
-- [(Wolf,R),(Goat,R),(Cabbage,L),(Farmer,R)]
-- [(Wolf,L),(Goat,R),(Cabbage,L),(Farmer,L)]
