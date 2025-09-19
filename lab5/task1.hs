import System.IO

main :: IO ()
main = do
    putStrLn "Введите начальное значение:"
    start <- readLn
    putStrLn "Введите количество элементов:"
    count <- readLn
    putStrLn "Введите кратность:"
    multiple <- readLn
    let result = take count [start, start + multiple ..]
    print result
