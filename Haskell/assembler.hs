module Haskell.Assembler (
    translateCode
)
where

import Data.Maybe
import Text.Read
import Haskell.IntCode
import Haskell.TargetCode
import Haskell.ColorState
import Haskell.Operation
import Haskell.Region

{-
    Produces the assembly code equivalent to the given sequence of intermediate three-address instruction code
    with the state of register assignment choices.

    Additionally creates commands that perform loading live-on-entry variables from and storing live-on-exit
    variables to memory.
-}
translateCode :: IntCode -> ColorState -> TargetCode
translateCode intCode state =
    let entryCmds = [ createCommand intCode regAssignment 0 Eq var var | var <- liveOnEntry ]
        exitCmds = [ createCommand intCode regAssignment (instrCount + 1) Eq var var | var <- liveOnExit ]
        cmds = catMaybes (entryCmds ++ translateInstructions intCode regAssignment ++ exitCmds)
    in foldr insertCommand emptyTargetCode cmds
    where regAssignment = getChoices state
          instrCount = getInstructionCount intCode
          liveOnEntry = [ getRegionVar region | (_, region) <- regAssignment, getRegionStart region <= 0 ]
          liveOnExit = [ getRegionVar region | (_, region) <- regAssignment, getRegionEnd region > instrCount ]

{-
    Evaluates to the register number assigned to the given variable at the specified line number.
    Evaluates to Nothing if the variable is not live at the given line number.

    If the variable is considered live multiple times at the same line number, returns only the first
    register assigned to the variable.
-}
getRegAssignment :: [Choice] -> Int -> String -> Maybe Int
getRegAssignment choices lineNum target =
    listToMaybe [ register | (register, region) <- choices,
                        getRegionVar region == target,
                        getRegionStart region <= lineNum,
                        lineNum <= getRegionEnd region
                ]

{-
    Evaluates to the string that represents the given variable operand in register direct form, provided that
    the variable is live at the specified line number. Returns Nothing otherwise.
-}
toRegDirect :: [Choice] -> String -> Int -> Maybe String
toRegDirect regAssignment operand lineNum =
    fmap (\reg -> 'R' : show reg) (getRegAssignment regAssignment lineNum operand)

{-
    Creates a new assembly language command from the given operator and source and destination operands.

    Operand modes vary based on their string representation and the line number at which the
    original three-address instruction occurs.

    Evaluates to Nothing if either operand fails to be translated.
    Evaluates to Nothing if the resulting command is of the form "MOV <src>,<dest>" where
    <src> == <dest>.
-}
createCommand :: IntCode -> [Choice] -> Int -> Operation -> String -> String -> Maybe Command
createCommand intCode regAssignment lineNum op src dest =
    do source      <- if isInteger src
                         then Just ('#' : src)                              -- use immediate mode.
                         else if lineNum <= 0                               -- if variable is being loaded from memory
                                 then Just src                              -- use absolute mode.
                                 else toRegDirect regAssignment src lineNum
       destination <- if lineNum > getInstructionCount intCode              -- if variable is being stored in memory
                         then Just dest
                         else toRegDirect regAssignment dest lineNum
       if op == Eq && source == destination
          then Nothing
          else return (newCommand op source destination)

{-
    Creates a list of commands equivalent to the given three-address instruction.

    Performs code optimization in case that a source operand is stored in the same register
    as the destination by only creating one command that uses the other operand as the source.
    If both operands share registers with the destination, the first source listed in the
    instruction is used.
-}
translateInstruction :: IntCode -> [Choice] -> Instruction -> Int -> [Maybe Command]
translateInstruction intCode regAssignment instr lineNum =
    let dest = getInstructionDest instr
        srcs = getInstructionSrcs instr
        op = fromMaybe Eq (getInstructionOp instr)
        srcsSameRegAsDest = [ src | src <- srcs, not (isInteger src), getRegister src == getRegister dest ]
        commands = if not (null srcsSameRegAsDest)
                      then case srcs of
                        [src1, src2]
                            | src1 == sameRegSrc -> [createCommand intCode regAssignment lineNum op src2 dest]
                            | src2 == sameRegSrc -> if op == Sub
                                                       then [createCommand intCode regAssignment lineNum Mul "-1" dest,
                                                             createCommand intCode regAssignment lineNum Add src1 dest
                                                            ]
                                                       else [createCommand intCode regAssignment lineNum op src1 dest]
                            where sameRegSrc = head srcsSameRegAsDest
                        _ -> []      
                      else case srcs of
                        [src1, src2] -> [createCommand intCode regAssignment lineNum Eq src1 dest,
                                         createCommand intCode regAssignment lineNum op src2 dest
                                        ]
                        [src1]       -> [createCommand intCode regAssignment lineNum Eq src1 dest]
                        []           -> []
        negate = case srcs of
                 [_] | op == Sub -> [createCommand intCode regAssignment lineNum Mul "-1" dest]
                 _               -> []
    in commands ++ negate
    where getRegister = getRegAssignment regAssignment lineNum

{-
    Produces a list of equivalent assembly commands based on the given sequence of intermediate
    three-address instruction code and list of register assignments.
-}
translateInstructions :: IntCode -> [Choice] -> [Maybe Command]
translateInstructions intCode regAssignment =
    concat [ translateInstruction intCode regAssignment instr lineNum
                | (instr, lineNum) <- zip (getInstructions intCode) [1..]
           ]

isInteger :: String -> Bool
isInteger str = isJust (readMaybe str :: Maybe Int)