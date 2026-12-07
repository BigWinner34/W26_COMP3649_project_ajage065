module Haskell.Scanner(
    TokenType (..),
    Token,
    tokenize,
    getAlias,
    isType,
    isSource,
    searchForType
) where

import Data.Char
import Haskell.Operation

tokenize :: String -> [Token]
getAlias :: Token -> String
isType :: Token -> TokenType -> Bool
isSource :: Token -> Bool
searchForType :: [Token] -> TokenType -> Maybe String

data TokenType
    = NEWLINE
    | COMMA
    | EQUAL
    | LIVE
    | LIT
    | VAR
    | OP
    deriving (Eq)

instance Show TokenType where
    show :: TokenType -> String
    show NEWLINE = "NEWLINE"
    show COMMA   = "COMMA"
    show EQUAL   = "EQUAL"
    show LIVE    = "LIVE"
    show LIT     = "LIT"
    show VAR     = "VAR"
    show OP      = "OP"

{-
    String: String representation of the token
    TokenType: Type of the token
-}
data Token = Token String TokenType
    deriving (Eq)

instance Show Token where
    show :: Token -> String
    show (Token alias tType) = alias ++ "(type=" ++ show tType ++ ")"

{-
    Processes a larger string (presumably the contents of a file retuned by readFile) into a list of 
    tokens.

    Tokens are separated by whitespace and special characters. Special characters are separated into
    their own tokens.
-}
tokenize "" = []
tokenize (c:cs) | c `elem` special = newToken [c] : tokenize cs
                | isSpace c = tokenize cs
                | otherwise = let (token, rest) = span (\c -> not (isSpace c || c `elem` special)) (c:cs)
                              in newToken token : tokenize rest
    where special = ['\n', ',', '=', '+', '-', '*', '/']

getAlias (Token alias _) = alias
isType (Token _ tType) comparison = tType == comparison

{-
    Evaluates to True is the given token can represent a source operand.
-}
isSource t = t `isType` LIT || t `isType` VAR

{-
    Returns the first of a token in a given list of tokens that matches the given token type.
-}
searchForType tokens tType = case span (\t -> not (t `isType` tType)) tokens of
                                (_, []) -> Nothing
                                (_, t:_) -> Just (getAlias t)

{-
    Creates a new token object based on the given string.
-}
newToken :: String -> Token
newToken s =
    case s of
        "\n" -> Token s NEWLINE
        "," -> Token s COMMA
        "=" -> Token s EQUAL
        _ | map toLower s == "live:" -> Token s LIVE
          | all isDigit s -> Token s LIT
          | isVariable s -> Token s VAR
          | otherwise -> case charToOp (head s) of
                            Just op -> Token s OP
                            Nothing -> error ("Error: Invalid Token '" ++ s ++ "'")

{-
    Evaluates to True if the given string can be represented as a Variable token.
    
    "A variable token is a either a single lowercase letter excluding ‘t’ or the letter ‘t’ followed immediately
    (without whitespace) by a sequence of one or more digit characters."
-}
isVariable :: String -> Bool
isVariable s | s == "t" = False
             | length s == 1 && isAlpha (head s) && isLower (head s) = True
             | take 1 s == "t" && all isDigit (drop 1 s) && length s > 1 = True
             | otherwise = False
