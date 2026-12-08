module Main (main) where

import qualified Data.Map as Map
import qualified Data.Set as Set

type Node  = Int
type Graph = Map.Map Node (Set.Set Node)

type Point = (Int, Int)

main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Int
part1 input = peel $ buildGraph $ map parseLine input

peel :: Graph -> Node
peel g
    | Map.size g == 1 = Map.keys g !! 0
    | otherwise       = peel (removeNodes (outerRing g) g)

outerRing :: Graph -> Set.Set Node
outerRing g = Map.keysSet $ Map.filter (\ns -> Set.size ns < 4) g

removeNodes :: Set.Set Node -> Graph -> Graph
removeNodes ring g = clean
    where inner = Map.withoutKeys g ring
          clean = Map.map (\ns -> Set.difference ns ring) inner

-- degreeCounts :: Graph -> (Int, Int, Int)
-- degreeCounts g = (n2, n3, n4)
--     where n2 = Map.size $ Map.filter (\ns -> Set.size ns == 2) g
--           n3 = Map.size $ Map.filter (\ns -> Set.size ns == 3) g
--           n4 = Map.size $ Map.filter (\ns -> Set.size ns == 4) g

buildGraph :: [(Node, [Node])] -> Graph
buildGraph entries = Map.fromListWith Set.union pairs
    where pairs = [ (a, Set.singleton b) | (a, ns) <- entries, b <- ns ] ++ [ (b, Set.singleton a) | (a, ns) <- entries, b <- ns ]

-- nodify :: [String] -> [(Node, [Node])]
-- nodify s = map parseLine s

parseLine :: String -> (Node, [Node])
parseLine s = (n1, n2)
    where raw = break ( == '-' ) s
          n1 = read (fst raw) :: Node
          n2tmp = go $ snd raw
          n2 = map read n2tmp :: [Node]
          go ('-':rest) = words (map (\c -> if c == ',' then ' ' else c) rest)

part2 :: [String] -> Graph
part2 input = getCorners input

getCorners :: [String] -> Graph
getCorners input = corners
    where g = buildGraph $ map parseLine input
          corners = Map.filter (\ns -> Set.size ns == 2) g

bfsFrom :: Graph -> Node -> Map.Map Node Int
bfsFrom g n = undefined

transforms :: [Point -> Point]
transforms = [ \(a,b) -> (-b,a), 
               \(a,b) -> (a,b), 
               \(a,b) -> (-a,-b), 
               \(a,b) -> (b,-a), 
               \(a,b) -> (b,a), 
               \(a,b) -> (-a,b), 
               \(a,b) -> (a,-b), 
               \(a,b) -> (-b, -a) ]

add :: Point -> Point -> Point
add (x1, y1) (x2, y2) = (x1 + x2, y1 + y2)

sub :: Point -> Point -> Point
sub (x1, y1) (x2, y2) = (x1 - x2, y1 - y2)