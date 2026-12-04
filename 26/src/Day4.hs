module Day4 (solve) where

solve :: IO ()
solve = do
  input <- readFile "../inputs/4.txt"
  putStrLn $ "part 1: " ++ show (part1 input)
  putStrLn $ "part 2: " ++ show (part2 input)

part1 :: String -> Int
part1 = sum . map (minInstr . parseKnown) . lines

part2 :: String -> Int
part2 = minInstr . parseKnown . concat . lines

minInstr :: [(Int, Char)] -> Int
minInstr xs = until (\m -> distinct [(i `mod` m, ch) | (i, ch) <- xs]) (+ 1) 1
  where
    distinct ys = and [c1 == c2 | (r1, c1) <- ys, (r2, c2) <- ys, r1 == r2]

parseKnown :: String -> [(Int, Char)]
parseKnown s = [(i, ch) | (i, ch) <- zip [0 ..] s, ch /= '?']
