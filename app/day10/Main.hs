module Main where

part1 :: String -> Int
part1 = const 0

part2 :: String -> Int
part2 = const 0

main :: IO ()
main = do
    input <- readFile "inputs/day10.txt"
    print (part1 input)
    print (part2 input)
