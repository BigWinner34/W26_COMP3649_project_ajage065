import System.Environment
import System.Directory
import Part2.Scanner
import Part2.Parser
import Part2.Liveness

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
                    let liveness = scanIntCode intCode
                    let graph = createGraph liveness
                    putStrLn "Interference:"
                    print graph
                else error (filepath ++ ": does not exist")
        _ -> putStrLn "Enter file path"