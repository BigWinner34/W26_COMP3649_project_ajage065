module Haskell.TargetCode (
    Command,
    TargetCode,
    newCommand,
    emptyTargetCode,
    insertCommand,
    getCommands
)
where

import Haskell.Operation

newCommand :: Operation -> String -> String -> Command

emptyTargetCode :: TargetCode
insertCommand :: Command -> TargetCode -> TargetCode
getCommands :: TargetCode -> [Command]

data Command = Command String String String

instance Show Command where
    show :: Command -> String
    show (Command op src dest) = op ++ " \t " ++ src ++ "," ++ dest ++ "\n"

data TargetCode = TargetCode [Command]

instance Show TargetCode where
    show :: TargetCode -> String
    show (TargetCode cmds) = concatMap show cmds

newCommand op = Command (opToStr op)

emptyTargetCode = TargetCode []
insertCommand cmd (TargetCode cmds) = TargetCode (cmd : cmds)
getCommands (TargetCode cmds) = cmds 
