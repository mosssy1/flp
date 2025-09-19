import Data.List (nub)

data Side = L | R deriving (Eq, Show, Read, Ord)

-- (фермер, волк, коза, капуста)
type State = (Side, Side, Side, Side)

-- Проверка на валидность состояния
isValidState :: State -> Bool
isValidState (farmer, wolf, goat, cabbage) =
    farmer == goat || (goat /= wolf && goat /= cabbage)

-- Генерация возможных переходов
getPossibleMoves :: State -> [State]
getPossibleMoves (farmer, wolf, goat, cabbage) =
    filter isValidState
        [ (move farmer, wolf, goat, cabbage)       -- Фермер перемещается один
        , (move farmer, move wolf, goat, cabbage) -- Фермер и волк
        , (move farmer, wolf, move goat, cabbage) -- Фермер и коза
        , (move farmer, wolf, goat, move cabbage) -- Фермер и капуста
        ]
  where
    move L = R
    move R = L

-- Алгоритм поиска в ширину (BFS) без вспомогательных библиотек
bfs :: [State] -> State -> [[State]] -> [[State]]
bfs _ _ [] = []
bfs visited goalState (path:paths)
    | current == goalState = [path] -- Решение найдено
    | otherwise = bfs newVisited goalState (paths ++ newPaths)
  where
    current = head path
    nextStates = filter (`notElem` visited) $ getPossibleMoves current
    newPaths = [next:path | next <- nextStates]
    newVisited = nub (visited ++ nextStates)

-- Поиск первого решения
findSolution :: State -> State -> Maybe [State]
findSolution startState goalState =
    case bfs [] goalState [[startState]] of
        [] -> Nothing
        (solution:_) -> Just (reverse solution)

-- Визуализация состояния
visualizeState :: State -> String
visualizeState (farmer, wolf, goat, cabbage) =
    let leftBank = [if farmer == L then "F" else " ", if wolf == L then "W" else " ", if goat == L then "G" else " ", if cabbage == L then "C" else " "]
        rightBank = [if farmer == R then "F" else " ", if wolf == R then "W" else " ", if goat == R then "G" else " ", if cabbage == R then "C" else " "]
    in unwords leftBank ++ " |~~~~| " ++ unwords rightBank

-- Задачи
-- а) фермер перевозит волка, козла и капусту на другой берег.
taskA :: Maybe [State]
taskA = findSolution (L, L, L, L) (R, R, R, R)
-- b) фермер перевозит волка, козла и капусту на другой берег, а сам возвращается.
taskB :: Maybe [State]
taskB = findSolution (L, L, L, L) (R, R, R, L)
-- c) фермер перевозит на другой берег волка и козла, а капуста уже находится на том берегу.
taskC :: Maybe [State]
taskC = findSolution (L, L, L, R) (R, R, R, R)
-- d) фермер перевозит на другой берег волка и козла, а капусту оставляет.
taskD :: Maybe [State]
taskD = findSolution (L, L, L, L) (R, R, L, R)
-- e) фермер перевозит на другой берег волка и капусту, а козёл  уже ждет на том берегу.
taskE :: Maybe [State]
taskE = findSolution (L, R, L, L) (R, R, R, R)

-- Главная функция
main :: IO ()
main = do
    putStrLn "Solution for task (a):"
    case taskA of
        Nothing -> putStrLn "No solution."
        Just steps -> do
            mapM_ (putStrLn . visualizeState) steps
            putStrLn $ "Total moves: " ++ show (length steps - 1)

    putStrLn "\nSolution for task (b):"
    case taskB of
        Nothing -> putStrLn "No solution."
        Just steps -> do
            mapM_ (putStrLn . visualizeState) steps
            putStrLn $ "Total moves: " ++ show (length steps - 1)

    putStrLn "\nSolution for task (c):"
    case taskC of
        Nothing -> putStrLn "No solution."
        Just steps -> do
            mapM_ (putStrLn . visualizeState) steps
            putStrLn $ "Total moves: " ++ show (length steps - 1)

    putStrLn "\nSolution for task (d):"
    case taskD of
        Nothing -> putStrLn "No solution."
        Just steps -> do
            mapM_ (putStrLn . visualizeState) steps
            putStrLn $ "Total moves: " ++ show (length steps - 1)

    putStrLn "\nSolution for task (e):"
    case taskE of
        Nothing -> putStrLn "No solution."
        Just steps -> do
            mapM_ (putStrLn . visualizeState) steps
            putStrLn $ "Total moves: " ++ show (length steps - 1)
