module Day5 (solve) where

import Data.Char
import Data.Set (Set)
import qualified Data.Set as Set
import Numeric (showOct)
import Text.ParserCombinators.ReadP

data Button
  = Append Int
  | Multiply Int
  | Divide Int
  | Replace Int Int
  | Octal
  | Backspace
  deriving (Show, Eq, Ord)

solve :: IO ()
solve = do
  input <- readFile "../inputs/5.txt"
  putStrLn $ "part 1: " ++ show (part1 input)
  putStrLn $ "part 2: " ++ show (part2 input)

part1 :: String -> Int
part1 = sum . Set.unions . take 4 . levels . parse buttons

part2 :: String -> Int
part2 = sum . Set.unions . takeWhile (not . Set.null) . levels . parse buttons

levels :: [Button] -> [Set Int]
levels bs = map fst (iterate next (Set.singleton 0, Set.singleton 0))
  where
    next (frontier, seen) = (new, Set.union seen new)
      where
        new = Set.fromList [step v b | v <- Set.toList frontier, b <- bs] `Set.difference` seen

step :: Int -> Button -> Int
step acc button = clamp 0 9999 $ f acc button
  where
    f acc (Append a) = read $ show acc ++ show a
    f acc (Multiply a) = acc * a
    f acc (Divide a) = acc `div` a
    f acc (Replace a b) = read $ map (\c -> if c == intToDigit a then intToDigit b else c) $ show acc
    f acc (Octal) = read $ showOct acc ""
    f acc (Backspace) = acc `div` 10

clamp :: (Ord a) => a -> a -> a -> a
clamp l u x = max l (min u x)

parse :: ReadP a -> String -> a
parse p s = case readP_to_S (p <* skipSpaces <* eof) s of
  [(x, "")] -> x
  r -> error ("parse failed: " ++ show (map snd r))

buttons :: ReadP [Button]
buttons = sepBy button (char ' ')

button :: ReadP Button
button =
  between (char '[') (char ']') $
    choice
      [ Append <$> number,
        Multiply <$> (char '*' *> number),
        Divide <$> (char '/' *> number),
        Replace <$> number <* string "->" <*> number,
        Octal <$ string "oct",
        Backspace <$ string "bksp"
      ]

number :: ReadP Int
number = read <$> munch1 isDigit
