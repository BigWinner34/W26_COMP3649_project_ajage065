module Haskell.IntCode (
    Instruction,
    IntCode,
    VarSet,
    newInstruction,
    getInstructionDest,
    getInstructionSrcs,
    getInstructionOp,
    getInstructionVarSet,
    emptyIntCode,
    insertInstruction,
    insertLiveVar,
    getInstructionCount,
    getInstructions,
    getLiveVars,
    getLiveVarSet
)
where

import Data.Set hiding (foldr)
import Data.List (intercalate)
import Haskell.Operation

newInstruction :: String -> String -> Maybe String -> Maybe Operation -> Instruction
getInstructionDest :: Instruction -> String
getInstructionSrcs :: Instruction -> [String]
getInstructionOp :: Instruction -> Maybe Operation
getInstructionVarSet :: [Instruction] -> VarSet

emptyIntCode :: IntCode
insertInstruction :: Instruction -> IntCode -> IntCode
insertLiveVar :: String -> IntCode -> IntCode
getInstructionCount :: IntCode -> Int
getInstructions :: IntCode -> [Instruction]
getLiveVars :: IntCode -> [String]
getLiveVarSet :: IntCode -> VarSet

data Instruction = NoOp String String
                 | Unary String String Operation
                 | Binary String (String, String) Operation

instance Show Instruction where
    show :: Instruction -> String
    show (NoOp dest src)               = dest ++ " = " ++ src ++ "\n"
    show (Unary dest src op)           = dest ++ " = " ++ opToChar op : src ++ "\n"
    show (Binary dest (src1, src2) op) = dest ++ " = " ++ src1 ++ [' ', opToChar op, ' '] ++ src2 ++ "\n"

data IntCode = IntCode [Instruction] VarSet

instance Show IntCode where
    show :: IntCode -> String
    show (IntCode instrs live) = showInstructions instrs ++ showLiveVars live

type VarSet = Set String

newInstruction dest src1 src2 op = case op of
                                    Just op -> case src2 of
                                               Just s2 -> Binary dest (src1, s2) op
                                               Nothing -> Unary dest src1 op
                                    Nothing -> NoOp dest src1

getInstructionDest (NoOp dest _)     = dest
getInstructionDest (Unary dest _ _)  = dest
getInstructionDest (Binary dest _ _) = dest

getInstructionSrcs (NoOp _ src)              = [src]
getInstructionSrcs (Unary _ src _)           = [src]
getInstructionSrcs (Binary _ (src1, src2) _) = [src1, src2]

getInstructionOp (Unary _ _ op)  = Just op
getInstructionOp (Binary _ _ op) = Just op
getInstructionOp _               = Nothing

getInstructionVarSet = foldr (union . getInstructionVars) empty

getInstructionVars :: Instruction -> VarSet
getInstructionVars (NoOp dest src)              = insert dest (insert src empty)
getInstructionVars (Unary dest src _)           = insert dest (insert src empty)
getInstructionVars (Binary dest (src1, src2) _) = insert dest (insert src1 (insert src2 empty))

emptyIntCode = IntCode [] empty
insertInstruction instr (IntCode instrs live) = IntCode (instr : instrs) live 
insertLiveVar var (IntCode instrs live) = IntCode instrs (insert var live)
getInstructionCount (IntCode instrs _) = length instrs
getInstructions (IntCode instrs _) = instrs
getLiveVars (IntCode _ live) = toList live
getLiveVarSet (IntCode _ live) = live

showInstructions :: [Instruction] -> String
showInstructions = concatMap show

showLiveVars :: VarSet -> String
showLiveVars vars = "live: " ++ intercalate "," (toList vars)