module Main (main) where

import Data.List (sortBy)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

pattern :: String
pattern = cycle "roygbv"

part1 :: [String] -> Int
part1 input = part1' (input !! 0) (drop 1 pattern) 1 0

part1' :: String -> String -> Int -> Int -> Int
part1' [] _ _ tDis = tDis
part1' (p:ps) (r:rs) cDis tDis = case (p==r) of 
    True -> part1' ps rs 1 (cDis + tDis)
    False -> part1' (p:ps) rs (cDis + 1) tDis


part2 :: [String] -> Int
part2 input = 1
