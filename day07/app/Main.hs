module Main (main) where

import qualified Data.Map as Map
import Data.List.Split
import Text.Read

type Point = (Int, Int)
type PointDiff = (Int, Int)
type LocName = String
data Location = Exact Point
                | From PointDiff LocName
                | Between LocName LocName
type Instructions = Map.Map LocName Location     -- fromList [("A", From B)]


main :: IO ()
main = do
    contents <- readFile "./app/input.txt"
    let resultA = part1 $ lines contents 
    let resultB = part2 $ lines contents
    print resultA
    print resultB

part1 :: [String] -> Point
part1 input = shovelPoint
    where steps = Map.fromList $ map parse input --[ parse x | x <- input ]
          shovelPoint = resolve steps "SHOVEL"


resolve :: Instructions -> LocName -> Point
resolve instr name = case instr Map.! name of Exact p       -> p
                                              From d n      -> add d $ resolve instr n
                                              Between n1 n2 -> mid (resolve instr n1) (resolve instr n2)

add :: Point -> Point -> Point
add (a,b) (x,y) = (a+x,b+y)

mid :: Point -> Point -> Point
mid (a,b) (x,y) = ((a + x) `div` 2, (b + y) `div` 2)

parse :: String -> (LocName, Location)
parse s = getLocation $ words s                   -- ["Z", "is", "between" , "A" , "and", "B"] or ["Z", "is", "+1,-3", "from", "C"] or ["Z", "is", "at", "345,345"]


getLocation :: [String] -> (LocName, Location)
getLocation [n, "is", "at", p] = (n, Exact $ diff p)
getLocation [n, "is", d, "from", m] = (n, From (diff d) m)
getLocation [n, "is", "between", a, "and", b] = (n, Between a b)
getLocation other = error ("Can't parse: " ++ unwords other)

diff :: String -> Point
diff s = (partx,party)
    where sparts = splitOn "," $ filter (\c -> c /= '+') s
          partx = case (readMaybe (sparts !! 0) :: Maybe Int) of Just x  -> x
                                                                 Nothing -> 0
          party = case (readMaybe (sparts !! 1) :: Maybe Int) of Just y  -> y
                                                                 Nothing -> 0

part2 :: [String] -> Int
part2 input = Map.size steps
    where steps = Map.fromList $ map parse input

-- ATTEMPT 3

-- tryResolve :: Map.Map LocName Point -> Location -> Maybe Point
-- tryResolve known loc = case loc of 
--     Exact p       -> Just p
--     From d n      -> add d <$> Map.lookup n known
--     Between n1 n2 -> do p1 <- Map.lookup n1 known
--                         p2 <- Map.lookup n2 known
--                         Just (mid p1 p2)

-- resolveRounds :: Instructions -> Map.Map LocName Point -> Map.Map LocName Point
-- resolveRounds instr known
--     | Map.null new = known
--     | otherwise    = resolveRounds instr (Map.union known new)
--   where
--     pending = Map.difference instr known
--     new     = Map.mapMaybe (tryResolve known) pending

-- allPoints :: Instructions -> [Point]
-- allPoints instr = Map.elems $ resolveRounds instr Map.empty


-- boundingBox :: [Point] -> (Int, Int, Int, Int)
-- boundingBox pts = (minimum xs, maximum xs, minimum ys, maximum ys)
--   where xs = map fst pts
--         ys = map snd pts

-- scalePoint :: Int -> Int -> (Int, Int, Int, Int) -> Point -> (Int, Int)
-- scalePoint w h (minX, maxX, minY, maxY) (x, y) = (col, row)
--   where col = (x - minX) * (w - 1) `div` (maxX - minX)
--         row = (y - minY) * (h - 1) `div` (maxY - minY)

-- draw :: Int -> Int -> Set.Set (Int, Int) -> [String]
-- draw w h cells = [ [ cellChar c r | c <- [0 .. w - 1] ] | r <- [0 .. h - 1] ]
--   where cellChar c r = if Set.member (c, r) cells then '#' else '.'

-- render :: Int -> Int -> [Point] -> [String]
-- render w h pts = draw w h cells
--   where box   = boundingBox pts
--         cells = Set.fromList (map (scalePoint w h box) pts)

-- ATTEMPT 2
-- resolveMaybe :: Instructions -> LocName -> Maybe Point
-- resolveMaybe instr name = do
--     loc <- Map.lookup name instr
--     case loc of Exact p       -> Just p
--                 From d n      -> add d <$> resolveMaybe instr n
--                 Between n1 n2 -> do p1 <- resolveMaybe instr n1
--                                     p2 <- resolveMaybe instr n2
--                                     Just (mid p1 p2)

-- allPoints :: Instructions -> [Point]
-- allPoints instr = catMaybes $ Map.elems $ resolveAll instr --mapMaybe (resolveMaybe instr) $ Map.keys instr

-- resolveAll :: Instructions -> Map.Map LocName (Maybe Point)
-- resolveAll instr = resolved
--     where resolved = Map.map toPoint instr
--           get n = do
--             r <- Map.lookup n resolved
--             r
--           toPoint loc = do
--             case loc of Exact p       -> Just p
--                         From d n      -> add d <$> get n
--                         Between n1 n2 -> do p1 <- get n1
--                                             p2 <- get n2
--                                             Just (mid p1 p2)


-- ONLY NEEDED for debugging!

instance Show Location where 
    show (Exact v) = "Exact " ++ (show v)
    show (From v n) = "From " ++ (show v) ++ " " ++ n
    show (Between a b) = "Between " ++ a ++ " and " ++ b