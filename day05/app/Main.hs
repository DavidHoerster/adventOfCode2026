module Main (main) where

import Numeric (showOct)
import Control.Monad (replicateM)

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

runPrograms :: [[String]] -> [Int] -> [Int]
runPrograms [] t =  t
runPrograms [[]] t =  t
runPrograms (x:xs) t = runPrograms xs newT
    where result = runProgram x 0
          newT = if (result `elem` t) then t else result : t


runProgram :: [String] -> Int -> Int
runProgram [] t = t
runProgram (x:xs) display = runProgram xs $ go x display
    where go c d
            | c == "bksp" = backsp d
            | c == "oct"  = toOct d
            | c !! 0 == '*' = multNum d (read [(c !! 1)] :: Int)
            | c !! 0 == '/' = divNum d (read [(c !! 1)] :: Int)
            | length c == 1 = addNum d (read c :: Int)
            | otherwise = replaceNum d c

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
part2 input = 1

createCombos :: [String] -> [[String]]
createCombos input = allCombos
    where vals = words $ filter (\x -> x /= '[' && x /= ']') prog
          prog = input !! 0
          ones = [ [x] | x <- vals ]
          twos = [ [x,y] | x <- vals, y <- vals ]
          threes = [ [x,y,z] | x <- vals, y <- vals, z <- vals ]
          allCombos = ones ++ twos ++ threes
