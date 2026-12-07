module Haskell.Operation(
    Operation (..),
    operators,
    isOperator,
    opToChar,
    opToStr,
    charToOp
) 
where

data Operation = Add | Sub | Mul | Div | Eq
    deriving (Eq)

operators :: [String]
isOperator :: String -> Bool
opToChar :: Operation -> Char
opToStr :: Operation -> String
charToOp :: Char -> Maybe Operation

operators = ["+", "-", "*", "/"]
isOperator = (`elem` operators)

opToChar Add = '+'
opToChar Sub = '-'
opToChar Mul = '*'
opToChar Div = '/'
opToChar Eq  = '='

opToStr Add = "ADD"
opToStr Sub = "SUB"
opToStr Mul = "MUL"
opToStr Div = "DIV"
opToStr Eq  = "MOV"

charToOp '+' = Just Add
charToOp '-' = Just Sub
charToOp '*' = Just Mul
charToOp '/' = Just Div
charToOp '=' = Just Eq
charToOp _   = Nothing 
