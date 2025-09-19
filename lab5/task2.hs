import System.Environment (getArgs)
import System.IO
import System.Directory (doesFileExist)
import Data.Char (isPunctuation)

-- Функция для замены знаков пунктуации заданным символом
replacePunctuation :: Char -> String -> String
replacePunctuation sym = map (\c -> if isPunctuation c then sym else c)

main :: IO ()
main = do
    -- Получаем аргументы командной строки
    args <- getArgs
    if length args /= 2
        then putStrLn "Ошибка: укажите два аргумента - имя исходного и целевого файла."
        else do
            let [inputFile, outputFile] = args
            -- Проверяем существование входного файла
            fileExists <- doesFileExist inputFile
            if not fileExists
                then putStrLn "Ошибка: исходный файл не существует."
                else do
                    -- Считываем заменяющий символ с клавиатуры
                    putStrLn "Введите символ для замены знаков пунктуации:"
                    sym <- getChar
                    -- Читаем содержимое исходного файла
                    input <- readFile inputFile
                    -- Заменяем знаки пунктуации
                    let output = replacePunctuation sym input
                    -- Записываем результат в целевой файл
                    writeFile outputFile output
                    putStrLn "Файл успешно обработан."
