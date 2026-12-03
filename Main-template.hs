module Main (main) where

import Data.List (sortBy)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Int
part1 input = 0

part2 :: [String] -> Int
part2 input = 1