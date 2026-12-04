module Main (main) where

import Data.List (nub)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let input   = lines contents
    let resultA = part1 $ input 
    let resultB = part2 $ input
    print $ length input
    print resultA
    print resultB

part1 :: [String] -> (Int, Int)
part1 input = manageLine input 0 0

manageLine :: [String] -> Int -> Int -> (Int, Int)
manageLine [] t untouched = (t, untouched)
manageLine (x:xs) t untouched
    | length (nub x) == 1 = manageLine xs (t + 1) untouched
    | length (nub x) == 2 && '?' `elem` x = manageLine xs (t + 1) untouched
    | length (nub x) == 2 && length x == 2 = manageLine xs (t + 2) untouched
    | otherwise  = manageLine xs t (untouched + 1)

part2 :: [String] -> Int
part2 input = 1