import System.Environment
import System.Directory
import Haskell.Scanner
import Haskell.Parser
import Haskell.Liveness
import Haskell.ColorGraph
import Haskell.Assembler

main :: IO ()
main = do
    args <- getArgs
    case args of
        [filepath, inputRegisters] -> do
            let numRegisters = read inputRegisters :: Int
            if numRegisters < 1
                then putStrLn "Enter a number of available registers >= 1"
                else do
                    exists <- doesFileExist filepath
                    if exists
                        then do
                            contents <- readFile filepath
                            let intCode = (parse . tokenize) contents
                            let liveness = scanIntCode intCode
                            let graph = createGraph liveness
                            let states = color (newColorGraph graph numRegisters)
                            case states of
                                []                  -> putStrLn "Not enough registers available."
                                (regAssignment : _) -> do
                                    let targetCode = translateCode intCode regAssignment
                                    putStrLn "Interference:"
                                    print graph
                                    putStrLn "Register Assignment:"
                                    print regAssignment
                                    writeFile "targetcode_hs.txt" (show targetCode)
                        else error (filepath ++ ": does not exist")
        _ -> putStrLn "Enter file path and number of registers"