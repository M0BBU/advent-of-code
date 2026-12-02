module Day1 (solve) where

import Data.List (sort, group)
import qualified Data.List.NonEmpty as NE

solve :: IO ()
solve = do
  input <- readFile "../inputs/1.txt"
  putStrLn $ "part 1: " ++ show (part1 input)
  putStrLn $ "part 2: " ++ show (part2 input)

part1 :: String -> Int
part1 = product . map (snd) . reverse . take 3 . reverse . sort . counts

part2 :: String -> Int
part2  = product . map (snd) . take 3 . sort . counts

counts :: String -> [(Int, Int)]
counts = map (\g -> (length g, NE.head g)) . NE.group . sort . map read . lines
