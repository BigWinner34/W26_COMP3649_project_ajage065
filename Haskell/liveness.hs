module Haskell.Liveness (
    InterferenceGraph,
    Region,
    scanIntCode,
    createGraph,
    getRegions,
    getRegionCount,
    getRegionNum,
    getAdjacent
)
where

import Data.Char
import Prelude hiding (lookup)
import Data.Map hiding (foldr, filter)
import Data.List (elemIndex, sort)
import Haskell.IntCode
import Haskell.Region


scanIntCode :: IntCode -> Liveness
createGraph :: Liveness -> InterferenceGraph
getRegions :: InterferenceGraph -> [Region]
getRegionCount :: InterferenceGraph -> Int
getRegionNum :: InterferenceGraph -> Region -> Maybe Int
getAdjacent :: InterferenceGraph -> Int -> Interference

data InterferenceGraph = Graph [Region] [Interference]

instance Show InterferenceGraph where
    show :: InterferenceGraph -> String
    show (Graph (r:rs) (xs:xss)) = show r ++ ": " ++ show xs ++ "\n" ++ show (Graph rs xss)
    show (Graph _ _) = []

type Liveness     = Map String [(Int, Int)]
type Interference = [Int]

{- 
    Evaluates to a map of variable names to lists of their corresponding liveness ranges, 
    represented as pairs of integers, according to the given intermediate code. The map is
    built in reverse order of that in which the instructions are listed.
-}
scanIntCode intCode = let initial = fromList [ (var, [(0, getInstructionCount intCode + 1)]) | var <- getLiveVars intCode ]
                      in scanInstructions (reverse (getInstructions intCode)) initial

{-
    Evaluates to a new liveness map, equivalent to a previously defined map updated according to
    instructions present in a given list. 
-}
scanInstructions :: [Instruction] -> Liveness -> Liveness
scanInstructions [] prev = prev
scanInstructions (instr:instrs) prev = let analysis = scanInstruction instr (length (instr:instrs)) prev
                                       in scanInstructions instrs analysis

{-
    Evaluates to a new liveness map, equivalent to a previously defined map updated according to
    the given instruction, and the line number at which the instruction occurs.
-}
scanInstruction :: Instruction -> Int -> Liveness -> Liveness
scanInstruction instr line prev =
    let dest = getInstructionDest instr
        srcs = filter (not . all isDigit) (getInstructionSrcs instr)
        srcsAnalysis = updateAnalysis srcs line prev
    in case lookup dest prev of
        Nothing -> srcsAnalysis
        Just xs -> let (_, end) = last xs
                   in if dest `notElem` srcs
                         then insert dest (init xs ++ [(line, end)]) srcsAnalysis
                         else srcsAnalysis

{-
    Evaluates to a new liveness analysis map, equivalent to a given map updated according to the list
    of variables encountered at the given line number.
-}
updateAnalysis :: [String] -> Int -> Liveness -> Liveness
updateAnalysis [] _ analysis = analysis
updateAnalysis (var:vs) line analysis =
    let current = case lookup var analysis of
                    Nothing -> insert var [(0, line)] analysis
                    Just xs -> let (start, _) = last xs
                               in if start /= 0
                                     then insert var (xs ++ [(0, line)]) analysis
                                     else analysis
    in updateAnalysis vs line current

{-
    Creates a new interference graph based on the given liveness analysis map.
    Flattens the given map into a list of variable name, liveness range pairs.
-}
createGraph analysis = let regions = sort [ newRegion var range | (var, ranges) <- toList analysis, range <- ranges ]
                       in Graph regions (graphInterference regions)

{-
    Evaluates to the list of intereference between the regions in the given list.
    Each interference lists the indices of regions that interfere with the region indexed at the
    interference's corresponding index.

    Two regions are said to interfere if their liveness ranges overlap.
-}
graphInterference :: [Region] -> [Interference]
graphInterference regions =
    let regionsIndexed = zip [0..] regions
    in  [ [ j | (j, region2) <- regionsIndexed,
                i /= j,
                region1 `overlaps` region2
          ] | (i, region1) <- regionsIndexed
        ]

getRegions (Graph regions _) = regions
getRegionCount (Graph regions _) = length regions
getRegionNum (Graph regions _) = (`elemIndex` regions)

{- 
    Evaluates to the list of indices of regions that interfere with the region at the given index.
-}
getAdjacent (Graph _ interference) = (interference !!)