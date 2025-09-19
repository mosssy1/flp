import System.Directory (doesFileExist)
import System.IO
import Data.List (isInfixOf)

-- Функция отображения меню для выбора действия
showMenu :: IO ()
showMenu = do
    putStrLn "Выберите действие:"
    putStrLn "1) Просмотр содержимого"
    putStrLn "2) Добавление новой строки"
    putStrLn "3) Удаление строки"
    putStrLn "4) Копирование файла с фильтрацией"

-- Функция для получения корректного пути к файлу
requestFilePath :: String -> IO String
requestFilePath prompt = do
    putStr prompt
    filePath <- getLine
    exists <- doesFileExist filePath
    if exists
        then return filePath
        else do
            putStrLn "Файл не найден, попробуйте снова."
            requestFilePath prompt

-- Функция для получения корректного числа
readPositiveNumber :: IO Int
readPositiveNumber = do
    input <- getLine
    let parsed = reads input :: [(Int, String)]
    case parsed of
        [(num, "")] -> 
            if num > 0 
                then return num
                else do
                    putStrLn "Введите положительное целое число."
                    readPositiveNumber
        _ -> do
            putStrLn "Введите корректное целое число."
            readPositiveNumber

-- Функция для вывода содержимого файла
displayFileContent :: IO ()
displayFileContent = do
    filePath <- requestFilePath "Введите путь к файлу: "
    handle <- openFile filePath ReadMode
    content <- hGetContents handle
    putStrLn content
    hClose handle

-- Функция для добавления новой строки в файл
appendToFile :: IO ()
appendToFile = do
    filePath <- requestFilePath "Введите путь к файлу: "
    handle <- openFile filePath AppendMode
    putStrLn "Введите новую строку для добавления:"
    newLine <- getLine
    hPutStrLn handle ("\n" ++ newLine)
    hClose handle

-- Функция для удаления строки из файла по номеру
removeLineFromFile :: IO ()
removeLineFromFile = do
    filePath <- requestFilePath "Введите путь к файлу: "
    content <- readFile filePath
    let fileLines = lines content
    putStr "Введите номер строки для удаления: "
    lineIndex <- readPositiveNumber
    if lineIndex > length fileLines || lineIndex < 1 
        then putStrLn "Недопустимый номер строки!"
        else do
            let updatedContent = unlines [fileLines !! (n - 1) | n <- [1..length fileLines], n /= lineIndex]
            writeFile filePath updatedContent
            putStrLn "Строка успешно удалена."

-- Функция для фильтрации строк файла
lineMatchesFilter :: String -> Int -> String -> Bool
lineMatchesFilter keyword maxLength line = length line <= maxLength && keyword `isInfixOf` line

-- Функция для копирования файла с фильтрацией строк
copyFileWithFilter :: IO ()
copyFileWithFilter = do
    sourcePath <- requestFilePath "Введите путь к исходному файлу: "
    destinationPath <- requestFilePath "Введите путь к целевому файлу: "
    putStr "Введите ключевое слово для фильтрации: "
    keyword <- getLine
    putStr "Введите максимальную длину строки: "
    maxLength <- readPositiveNumber
    content <- readFile sourcePath
    let filteredLines = filter (lineMatchesFilter keyword maxLength) (lines content)
    writeFile destinationPath (unlines filteredLines)
    putStrLn "Файл успешно скопирован с применением фильтров."

-- Сопоставление команд с функциями
commandActions :: [(Int, IO ())]
commandActions = [
    (1, displayFileContent),
    (2, appendToFile),
    (3, removeLineFromFile),
    (4, copyFileWithFilter)
    ]

-- Главная функция
main :: IO ()
main = do
    showMenu
    commandInput <- getLine
    let parsedCommand = reads commandInput :: [(Int, String)]
    case parsedCommand of
        [(cmd, _)] -> 
            case lookup cmd commandActions of
                Just action -> action
                Nothing -> putStrLn "Неправильный выбор, повторите ввод."
        _ -> putStrLn "Введите число для выбора действия."
