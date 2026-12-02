module Main where

import qualified Day1
import System.Environment (getArgs)

days :: [(Int, IO ())]
days =
  [ (1, Day1.solve)
  ]

main :: IO ()
main = do
  args <- getArgs
  case args of
    [] -> snd (last days)
    [n] | Just solve <- lookup (read n) days -> solve
    _ -> putStrLn "usage: Main [day]"
