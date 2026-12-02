module Day2 (solve) where

import Data.List (sort, group)

data Robot = Robot Waypoint Distance
  deriving (Show)

-- Putting R at the end makes part 2 easier :]
data Waypoint = O | Y | G | B | V | R
  deriving (Show, Eq, Ord, Enum, Bounded)

type Distance = Int

solve :: IO ()
solve = do
  input <- readFile "../inputs/2.txt"
  putStrLn $ "part 1: " ++ show (part1 input)
  putStrLn $ "part 2: " ++ show (part2 input)

part1 :: String -> Int
part1 input = dist (foldl move (Robot R 0) (waypoints input))

part2 :: String -> Int
part2 input = dist (foldl move (Robot R 0) (optimize $ waypoints input))

optimize :: [Waypoint] -> [Waypoint]
optimize = concat . reverse . sort . group . sort

dist :: Robot -> Int
dist (Robot _ d) = d

roygbv :: [Waypoint]
roygbv = [minBound .. maxBound]

move :: Robot -> Waypoint -> Robot
move (Robot cw d) nw = Robot nw $ d + (find cw nw)

find :: Waypoint -> Waypoint -> Distance
find from to
  | from == to = 6
  | otherwise = (fromEnum to - fromEnum from) `mod` 6

waypoints :: String -> [Waypoint]
waypoints = map parseWaypoint . concat . lines

parseWaypoint :: Char -> Waypoint
parseWaypoint 'r' = R
parseWaypoint 'o' = O
parseWaypoint 'y' = Y
parseWaypoint 'g' = G
parseWaypoint 'b' = B
parseWaypoint 'v' = V
parseWaypoint c = error ("bad waypoint: " ++ show c)
