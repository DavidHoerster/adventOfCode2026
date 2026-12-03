module Main (main) where

import Data.List (sortBy)
import qualified Data.Map as Map

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

snippet :: String
snippet = "roygbv"

pattern :: String
pattern = cycle snippet

part1 :: [String] -> Int
part1 input = part1' (input !! 0) (drop 1 pattern) 1 0

part1' :: String -> String -> Int -> Int -> Int
part1' [] _ _ tDis = tDis
part1' (p:ps) (r:rs) cDis tDis = case (p==r) of 
    True -> part1' ps rs 1 (cDis + tDis)
    False -> part1' (p:ps) rs (cDis + 1) tDis


part2 :: [String] -> Int
part2 input = (r*6) + ((o*6)-1) + ((y*6)-1) + ((b*6)-1) + ((g*6)-1) + ((v*6)-1)
    where items = groupAndCountMap (input !! 0)
          r = findItem items 'r'
          v = findItem items 'v'
          b = findItem items 'b'
          g = findItem items 'g'
          y = findItem items 'y'
          o = findItem items 'o'


findItem :: Map.Map Char Int -> Char -> Int
findItem items ltr = val
    where val   = case Map.lookup ltr items of Just l  -> l
                                               Nothing -> 0



groupAndCountMap :: Ord a => Eq a => [a] -> Map.Map a Int
groupAndCountMap xs = Map.fromListWith (+) (map (\x -> (x, 1)) xs)

-- groupAndCountMap' :: Ord a => Eq a => [a] -> [(a, Int)]
-- groupAndCountMap' xs = Map.toList (Map.fromListWith (+) (map (\x -> (x, 1)) xs))


-- ['r','o','y','g','b','v']
-- (6 * r)
-- + (6 * v) - 1
-- + (6 * b) - 1
-- + (6 * g) - 1
-- + (6 * y) - 1
-- + (6 * o) - 1
