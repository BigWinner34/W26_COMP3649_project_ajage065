module Haskell.Parser(
    parse
)
where

import Prelude hiding (null)
import Data.Set hiding (drop, take)
import Haskell.Scanner
import Haskell.IntCode
import Haskell.Operation

{-
    Produces intermediate code by parsing the list of tokens representing it.

    Produces an error if no "live" token is found to mark the beginning of the intermediate code's
    list of live variables on exit, or if a variable is listed live that does not occur in the
    code.
-}
parse :: [Token] -> IntCode
parse tokens = let (instrTokens, liveVarTokens) = span (\t -> not (t `isType` LIVE)) tokens
               in case liveVarTokens of
                  [] -> error "Error: End of File encountered without a terminating 'live:' line"
                  _ -> let instructions = readInstructions instrTokens
                           vars = getInstructionVarSet instructions
                           liveVars = readLiveVars (tail liveVarTokens) VAR
                           diff = liveVars \\ vars
                       in if null diff
                             then Data.Set.foldr insertLiveVar (Prelude.foldr insertInstruction emptyIntCode instructions) liveVars
                             else error ("Error: Variables are listed live that do not occur in code: " ++ show (toList diff))

{-
    Parses a list of tokens representing a sequence of three-address instructions to produce an
    equivalent list. 

    Instructions are separated by newline tokens.
-}
readInstructions :: [Token] -> [Instruction]
readInstructions []     = []
readInstructions tokens = let (currLine, rest) = span (\t -> not (t `isType` NEWLINE)) tokens
                          in case readInstruction currLine of
                             Just instr -> instr : readInstructions (tail rest)
                             Nothing -> readInstructions (tail rest)

{-
    Creates an equivalent three-address instruction from the list tokens representing it, provided
    that the instruction is valid.
-}
readInstruction :: [Token] -> Maybe Instruction
readInstruction [] = Nothing
readInstruction line | validateInstruction line = let dest = getAlias (head line)
                                                      srcs = [ getAlias token | token <- tail line,
                                                                                isSource token ]
                                                      op = case searchForType line OP of
                                                            Nothing -> Nothing
                                                            Just (op:_) -> charToOp op
                                                  in case srcs of
                                                      [s1] -> Just (newInstruction dest s1 Nothing op)
                                                      [s1, s2] -> Just (newInstruction dest s1 (Just s2) op)
                     | otherwise = error ("Error: Invalid Syntax (" ++ show line ++ ")")

{-
    Evaluates to True if the given list of tokens represent a valid three-address instruction.
    
    An instruction is valid if it follows the Context-Free Grammar:
        3AS ->  3A [3AS]
        3A  ->  D '=' S OP S
            ->  D '=' '-' S
            ->  D '=' S
        OP  ->  '+', '-', '*', '/' 
-}
validateInstruction :: [Token] -> Bool
validateInstruction line =
    if length line > 5
    then error ("Error: Line exceeds max number of tokens: " ++ unwords (Prelude.map getAlias line))
    else let [dest, eq] = take 2 line
             rhs = drop 2 line
         in if dest `isType` VAR && eq `isType` EQUAL
               then case rhs of
                  [src]        -> isSource src
                  [op, src]    -> if op `isType` OP
                                     then case getAlias op of
                                       "-" -> isSource src
                                       _ -> error ("Error: Use of invalid operator '" ++ getAlias op ++ "' in unary operation")
                                     else False
                  [s1, op, s2] -> isSource s1 && op `isType` OP && isSource s2
                  _            -> False
               else False

{-
    Parses a list of tokens representing the "live" line of a sequence of intermediate code to produce
    the set of variables that are live on exit following the execution of the sequence. 

    Tokens in the given list are expected to alternate between variable and comma tokens.
-}
readLiveVars :: [Token] -> TokenType -> VarSet
readLiveVars [] _ = empty
readLiveVars (t:ts) expected | t `isType` NEWLINE = empty
                             | not (t `isType` expected) =
                                let msgRest = if expected == VAR then "variable" else "comma"
                                in error ("Error: Unexpected token at 'live' line: '" ++ getAlias t ++ "', expected a " ++ msgRest)
                             | t `isType` VAR = getAlias t `insert` readLiveVars ts COMMA
                             | otherwise = readLiveVars ts VAR