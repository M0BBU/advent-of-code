module Day3 (solve) where

import Data.Set (Set)
import qualified Data.Set as Set

type Coord = (Int, Int)

solve :: IO ()
solve = do
  input <- readFile "../inputs/3.txt"
  putStrLn $ "part 1: " ++ show (part1 input)
  putStrLn $ "part 2: " ++ show (part2 input)

part1 :: String -> Int
part1 = length . filter (\(_, dc) -> dc == 0) . squares . parseTrees

part2 :: String -> Int
part2 = length . squares . parseTrees

parseTrees :: String -> Set Coord
parseTrees input =
  Set.fromList
    [ (r, c)
    | (r, row) <- zip [0 ..] (lines input),
      (c, ch) <- zip [0 ..] row,
      ch == '#'
    ]

squares :: Set Coord -> [Coord]
squares trees =
  [ (dr, dc)
  |
    p1@(r1,c1) <- ts,
    p2@(r2,c2) <- ts,
    let (dr, dc) = (r2 - r1, c2 - c1),
    dr > 0,
    dc >= 0,
    Set.member (r1 - dc, c1 + dr) trees,
    Set.member (r2 - dc, c2 + dr) trees
  ]
  where
    ts = Set.toList trees
