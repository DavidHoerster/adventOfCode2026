module Main (main) where

import Data.List (sortBy)

type Seed = String
type PwdLength = Int
type PwdStart = Int
type Inputs = (Seed, PwdStart, PwdLength)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> String
part1 input = resolve (seed, start, len) 1 seed
    where (seed, start, len) = inputs input

resolve :: Inputs -> Int -> String -> String
resolve (s,start,len) round str 
    | length str >= (start + len) = take len $ drop (start - 1) str
    | otherwise                   = resolve (s,start,len) (round + 1) $ update str round

update :: String -> Int -> String
update str round = str ++ (reverse $ getSlice str round)

getSlice :: String -> Int -> String
getSlice str startLen = take startLen $ drop (startLen - 1) str

part2 :: [String] -> Int
part2 input = 1


inputs :: [String] -> Inputs
inputs input = (seed, pwdStart, pwdLength)
    where seed = (words $ head input) !! 1
          pwdStart = read ((words $ input !! 1) !! 2) :: PwdStart
          pwdLength = read ((words $ input !! 2) !! 2) :: PwdLength

