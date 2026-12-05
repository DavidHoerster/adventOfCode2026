module Main (main) where

import Numeric (showOct)
import Data.List (nub)
import qualified Data.Set as Set

data Button = Append Int
              | Mul Int
              | Div Int
              | Replace Char Char
              | Oct
              | Bksp

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Int
part1 input = sum result
    where combos = createCombos input
          result = runPrograms combos []

runPrograms :: [[Button]] -> [Int] -> [Int]
runPrograms [] t =  t
runPrograms [[]] t =  t
runPrograms (x:xs) t = runPrograms xs $ nub ((runProgram x 0) : t)

runProgram :: [Button] -> Int -> Int
runProgram [] t = t
runProgram btns display = foldl (flip press') display btns

addNum :: Int -> Int -> Int
addNum curr v = (curr * 10) + v

multNum :: Int -> Int -> Int
multNum curr v = curr * v

divNum :: Int -> Int -> Int
divNum curr v = curr `div` v

replaceNum :: Int -> String -> Int
replaceNum curr v = go strV []
    where f = v !! 0
          l = last v
          strV = show curr
          go [] s = read (reverse s) :: Int
          go (x:xs) s = if x == f then go xs (l:s) else go xs (x:s)

toOct :: Int -> Int
toOct curr = read $ showOct curr "" :: Int

backsp :: Int -> Int
backsp curr = curr `div` 10


part2 :: [String] -> Int
part2 input = sum result
    where combos    = createCombos input
          part1Seen = runPrograms combos []
          result    = explore (theButtons input) (Set.fromList part1Seen) part1Seen

explore :: [Button] -> Set.Set Int -> [Int] -> Set.Set Int
explore btns seen [] = seen
explore btns seen frontier = explore btns seen' new
    where results = [ press btn display | btn <- btns, display <- frontier ]
          seen' = Set.union seen $ Set.fromList [ x | Just x <- results ]
          new = [ x | Just x <- results, Set.notMember x seen ]

press :: Button -> Int -> Maybe Int
press btn display = case pval of
    p | pval > 9999 -> Nothing
      | otherwise -> Just pval
    where pval = press' btn display

press' :: Button -> Int -> Int
press' btn display = case btn of
    Bksp -> backsp display
    Oct -> toOct display
    Mul n -> multNum display n
    Div n -> divNum display n
    Replace f l -> replaceNum display [f, '-', '>', l]
    Append n -> addNum display n


theButtons :: [String] -> [Button]
theButtons input = map parseButton $ words $ filter (\x -> x /= '[' && x /= ']') (input !! 0)

createCombos :: [String] -> [[Button]]
createCombos input = allCombos
    where vals = theButtons input
          ones = [ [x] | x <- vals ]
          twos = [ [x,y] | x <- vals, y <- vals ]
          threes = [ [x,y,z] | x <- vals, y <- vals, z <- vals ]
          allCombos = ones ++ twos ++ threes

parseButton :: String -> Button
parseButton "bksp"            = Bksp
parseButton "oct"             = Oct
parseButton ('*' : n)         = Mul (read n)
parseButton ('/' : n)         = Div (read n)
parseButton [ a, '-', '>', b] = Replace a b
parseButton n                 = Append (read n)