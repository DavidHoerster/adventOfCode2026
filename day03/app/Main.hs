module Main (main) where

import Data.List (elemIndices)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Int
part1 input = investigate input 0

investigate :: [String] -> Int -> Int
investigate [] t = t
investigate (_:[]) t = t
investigate (r:rs) t = investigate rs $ t + tot
    where idx = elemIndices '#' r
          pairs = [(i,j) | i <- idx, j <- drop 1 idx, i /= j && i < j ]
          tot = getTwoCorners (r:rs) pairs 0

getTwoCorners :: [String] -> [(Int,Int)] -> Int -> Int
getTwoCorners _ [] t = t
-- getTwoCorners grid (_:[]) t = t
getTwoCorners grid (i:rest) t = getTwoCorners grid rest newT
    where p = fst i
          q = snd i
          isSquare = findSquare grid p q (q - p)
          newT = if isSquare then t + 1 else t

findSquare :: [String] -> Int -> Int -> Int -> Bool
findSquare grid c1 c2 sideLen
    | sideLen >= gridHeight = False
    | newRow !! c1 == '#' && newRow !! c2 == '#' = True
    | otherwise = False
    where gridHeight = length grid
          newRow = grid !! sideLen


part2 :: [String] -> Int
part2 input = length squares `div` 4
    where pts = parse input
          squares = [ () | p1 <- pts, p2 <- pts, p1 /= p2, isSquareSide pts p1 p2]

type Point = (Int, Int)

parse :: [String] -> [Point]
parse input =
  [ (r, c) | (r, line) <- zip [0..] input
           , (c, ch)   <- zip [0..] line
           , ch == '#' ]

getVector :: Point -> Point -> Point
getVector (x1, y1) (x2, y2) = (x2 - x1, y2 - y1)

getTurnedVector :: Point -> Point
getTurnedVector (dx, dy) = (-dy, dx)

addPoints :: Point -> Point -> Point
addPoints (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

isSquareSide :: [Point] -> Point -> Point -> Bool
isSquareSide pts p1 p2 = (p3 `elem` pts) && (p4 `elem` pts)
    where step = getVector p1 p2
          turned = getTurnedVector step
          p3 = addPoints p1 turned
          p4 = addPoints p2 turned