module Main (main) where

import Data.List (nub)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let input   = lines contents
    let resultA = part1 $ input 
    let resultB = part2 $ input
    print resultA
    print resultB

part1 :: [String] -> Int
part1 input = foldl' (\acc s -> acc + shortest s) 0 input


group :: String -> Int -> Int -> String
group s p r = [ c | (i, c) <- zip [0..] s, i `mod` p == r ]

consistent :: String -> Bool
consistent g = (length $ nub $ filter (/= '?') g) <= 1

works :: String -> Int -> Bool
works s p = all (consistent . group s p) [0 .. p-1]

shortest :: String -> Int
shortest s = val
    where res = [ p | p <- [1 ..], works s p ]
          val = case res of []    -> 0
                            (x:_) -> x


part2 :: [String] -> Int
part2 input = shortest $ concat input