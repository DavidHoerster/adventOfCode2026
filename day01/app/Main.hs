module Main (main) where

import System.IO
import Data.List (sortBy)
import qualified Data.Map as Map

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> String
part1 input = show $ foldl (*) 1 (map (read . fst) sorted)
    where grouped = groupAndCountMap input
          sorted = take 3 $ reverse $ sortBy (\(_,a) (_,b) -> compare a b) grouped

groupAndCountMap :: Ord a => Eq a => [a] -> [(a, Int)]
groupAndCountMap xs = Map.toList (Map.fromListWith (+) (map (\x -> (x, 1)) xs))

part2 :: [String] -> String
part2 input = show $ foldl (*) 1 (map (read . fst) sorted)
    where grouped = groupAndCountMap input
          sorted = take 3 $ sortBy (\(_,a) (_,b) -> compare a b) grouped