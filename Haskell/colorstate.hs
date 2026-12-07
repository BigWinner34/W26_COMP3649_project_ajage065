module Haskell.ColorState (
    ColorState,
    Choice,
    emptyState,
    defaultState,
    applyToState,
    getChoices
)
where

import Data.List (sortBy)
import Haskell.Region

{-
    [Choice]: List of color, region choices that have been applied successfully thus far.
-}
data ColorState = State [Choice]

instance Show ColorState where
    show :: ColorState -> String
    show (State choices) = showChoices (sortBy (\(_, r1) (_, r2) -> compare r1 r2) choices)

type Choice = (Int, Region)

emptyState :: ColorState
defaultState :: [Region] -> ColorState
applyToState :: Choice -> ColorState -> ColorState
getChoices :: ColorState -> [Choice]

emptyState = State []

-- By default, applies color 0 to regions in the given list. 
-- If the list of regions is empty, returns an empty state.
defaultState regions = State (map (0,) regions)

-- Applies the given choice to an existing choice state.
applyToState choice (State choices) = State (choice : choices)
getChoices (State choices) = choices

showChoices :: [Choice] -> String
showChoices [] = ""
showChoices ((color, region):cs) = show region ++ " <- " ++ show color ++ "\n" ++ show (State cs)