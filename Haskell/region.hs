module Haskell.Region(
    Region,
    newRegion,
    getRegionVar,
    getRegionRange,
    getRegionStart,
    getRegionEnd,
    overlaps
)
where

{-
  String: Variable name
  (Int, Int): Range of line numbers at which the variable is considered live.
              A lower bound of 0 means that the variable is considered live on entry.
              An upper bound greater than the line count means that the variable is considered live on exit.
-}
data Region = Region String (Int, Int)
    deriving (Show, Eq)

instance Ord Region where
  {-
    Orders regions by order in which they appear and remain live in code, then by alphabetical order based
    on variable name. 
  -}
  compare :: Region -> Region -> Ordering
  compare (Region v1 r1) (Region v2 r2) = compare (r1, v1) (r2, v2)

newRegion :: String -> (Int, Int) -> Region
getRegionVar :: Region -> String
getRegionRange :: Region -> (Int, Int)
getRegionStart :: Region -> Int
getRegionEnd :: Region -> Int
overlaps :: Region -> Region -> Bool

newRegion var (start, end) = Region var (start, end)
getRegionVar (Region var _) = var
getRegionRange (Region _ range) = range
getRegionStart (Region _ (start, _)) = start
getRegionEnd (Region _ (_, end)) = end
overlaps (Region _ (r1_start, r1_end)) (Region _ (r2_start, r2_end)) = 
    max r1_start r2_start < min r1_end r2_end