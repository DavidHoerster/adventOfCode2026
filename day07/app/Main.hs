module Main (main) where

import qualified Data.Map as Map
import Data.List.Split
import Text.Read

type Point = (Int, Int)
type PointDiff = (Int, Int)
type LocName = String
data Location = Exact Point
                | From PointDiff LocName
                | Between LocName LocName
type Instructions = Map.Map LocName Location     -- fromList [("A", From B)]


main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Point
part1 input = shovelPoint
    where steps = Map.fromList $ map parse input --[ parse x | x <- input ]
          shovelPoint = resolve steps "SHOVEL"


resolve :: Instructions -> LocName -> Point
resolve instr name = case instr Map.! name of Exact p       -> p
                                              From d n      -> add d $ resolve instr n
                                              Between n1 n2 -> mid (resolve instr n1) (resolve instr n2)

add :: Point -> Point -> Point
add (a,b) (x,y) = (a+x,b+y)

mid :: Point -> Point -> Point
mid (a,b) (x,y) = ((a + x) `div` 2, (b + y) `div` 2)

parse :: String -> (LocName, Location)
parse s = getLocation $ words s                   -- ["Z", "is", "between" , "A" , "and", "B"] or ["Z", "is", "+1,-3", "from", "C"] or ["Z", "is", "at", "345,345"]


getLocation :: [String] -> (LocName, Location)
getLocation s
    | len == 6  = ((s !! 0), Between (s !! 3) (s !! 5))
    | len == 5  = ((s !! 0), From (diff (s !! 2)) (s !! 4))
    | otherwise = ((s !! 0), Exact (diff (s !! 3))) 
    where len = length s
          diff s' = (spartx, sparty)
            where sparts = splitOn "," $ filter (\c -> c /= '+') s'
                  spartx = case (readMaybe (sparts !! 0) :: Maybe Int) of Just x  -> x
                                                                          Nothing -> 0
                  sparty = case (readMaybe (sparts !! 1) :: Maybe Int) of Just y  -> y
                                                                          Nothing -> 0


part2 :: [String] -> Point
part2 input = shovelPoint
    where steps = Map.fromList $ map parse input --[ parse x | x <- input ]
          shovelPoint = resolve steps "SHOVEL"



-- ONLY NEEDED for debugging!

instance Show Location where 
    show (Exact v) = "Exact " ++ (show v)
    show (From v n) = "From " ++ (show v) ++ " " ++ n
    show (Between a b) = "Between " ++ a ++ " and " ++ b