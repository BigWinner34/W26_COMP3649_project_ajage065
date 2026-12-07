module Haskell.ColorGraph (
    ColorGraph,
    newColorGraph,
    color
)
where
import Data.Set hiding (take, drop)
import Data.List (sortBy)
import Haskell.Liveness
import Haskell.Region
import Haskell.ColorState

newColorGraph :: InterferenceGraph -> Int -> ColorGraph
color :: ColorGraph -> [ColorState]

data ColorGraph = Color InterferenceGraph Int [Int] Uncolored
type Uncolored  = Set Region

{-
    Creates a color graph based on the given interference graph and number of available colors.
-}
newColorGraph graph numColors = let initial = replicate (getRegionCount graph) (-1)
                                in Color graph numColors initial (fromList (getRegions graph))

{-
    Evaluates to the list of states at which the given color graph is considered solved.

    For each region that remains uncolored, an available color is chosen and the color, region
    choice is applied to both the state and graph. Backtracking occurs when the list of available
    colors for a region is empty.

    If the graph has been successfully colored, returns a singleton list containing a state of
    default color assignments for any regions that remain uncolored.
-}
color graph | isSolved graph = [defaultState uncolored]
            | otherwise      = [ state | region <- uncolored,
                                         choice <- getAvailableColors graph region,
                                         let graph' = applyToGraph (choice, region) graph,
                                         state' <- color graph',
                                         let state = applyToState (choice, region) state'
                               ]
                               where uncolored = toList (getUncolored graph)

getOriginalGraph :: ColorGraph -> InterferenceGraph
getOriginalGraph (Color graph _ _ _) = graph

getNumColors :: ColorGraph -> Int
getNumColors (Color _ numColors _ _) = numColors

{-
    Returns the graph's current color assignments. The color at a given index corresponds to the
    color assigned to the region within the graph at the same index.

    A value of -1 corresponds to no color assigned to the region at that index.
-}
getColorAssignments :: ColorGraph -> [Int]
getColorAssignments (Color _ _ asgmts _) = asgmts

getUncolored :: ColorGraph -> Uncolored
getUncolored (Color _ _ _ uncolored) = uncolored

{-
    Evaluates to the list of available colors for a region in the given color graph.
    Evaluates to an empty list if the region does not exist within the graph.
-}
getAvailableColors :: ColorGraph -> Region -> [Int]
getAvailableColors (Color graph numColors asgmts _) region =
    case getRegionNum graph region of
        Nothing        -> []
        Just regionNum -> let taken = fromList [ asgmts !! i | i <- getAdjacent graph regionNum ]
                          in toList (fromAscList [0..(numColors - 1)] `difference` taken)

{-
    Evaluates to True if no two adjacent regions share the same color.
-}
isSolved :: ColorGraph -> Bool
isSolved (Color graph _ asgmts _) =
    let regionNums = [ getRegionNum graph region | region <- getRegions graph ]
    in and [ currColor >= 0 
             && currColor /= regionColor adj | Just regionNum <- regionNums,
                                               let currColor = regionColor regionNum,
                                               adj <- getAdjacent graph regionNum
           ]
    where regionColor = (asgmts !!)

{-
    Applies a color, region choice to the given color graph by setting the region's 
    corresponding color assignment to the chosen color.
-}
applyToGraph :: Choice -> ColorGraph -> ColorGraph
applyToGraph (color, region) (Color graph numColors asgmts uncolored) =
    let regionNum = case getRegionNum graph region of
            Nothing -> -1
            Just n  -> n
    in Color graph numColors (take regionNum asgmts ++ [color] ++ drop (regionNum + 1) asgmts) (delete region uncolored)