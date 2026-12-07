import System.Environment
import System.Directory
import Haskell.Scanner
import Haskell.Parser

main :: IO ()
main = do
    args <- getArgs
    case args of
        [filepath] -> do
            exists <- doesFileExist filepath
            if exists
                then do
                    contents <- readFile filepath
                    let intCode = (parse . tokenize) contents
                    print intCode
                else error (filepath ++ ": does not exist")
        _ -> putStrLn "Enter file path"